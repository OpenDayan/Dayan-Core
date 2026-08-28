package rvtng.flexvec

import chisel3._
import chisel3.util._
import xs.utils.mbist.MbistPipeline
import xs.utils.sram._

class SparseMemReq(params: VecParams) extends Bundle {
  val baseAddr = UInt(params.sparsememAddrBits.W)
  val offset = Vec(params.sparseLaneWidth, UInt(params.sparsememAddrBits.W))
  val op = UInt(6.W)
  val mask = UInt(params.sparseLaneWidth.W)
  val inData = Vec(params.sparseLaneWidth, UInt(32.W))
}

class SparseMemResp(params: VecParams) extends Bundle {
  val outData = Vec(params.sparseLaneWidth, UInt(32.W))
}

object SparseMemOp {
  val sm2v   = 0.U(6.W)
  val v2sm   = 1.U(6.W)
  val intAdd = 2.U(6.W)
  val intAnd = 3.U(6.W)
  val intOr  = 4.U(6.W)
  val intXor = 5.U(6.W)

  def isAtomic(op: UInt): Bool =
    op === intAdd || op === intAnd || op === intOr || op === intXor

  def isSupported(op: UInt): Bool =
    op === sm2v || op === v2sm || isAtomic(op)
}

class SparseMemBankReq(params: VecParams) extends Bundle {
  val row = UInt(log2Ceil(params.sparseEntriesPerBank).W)
  val op = UInt(6.W)
  val operand = UInt(32.W)
  val laneMask = UInt(params.sparseLaneWidth.W)
}

class SparseMemBankResp(params: VecParams) extends Bundle {
  val data = UInt(32.W)
  val laneMask = UInt(params.sparseLaneWidth.W)
  val hasData = Bool()
}

/** One independently scheduled single-port SparseMem bank.
  *
  * The input register is deliberately not flow-through: a reduced request is
  * registered for at least one cycle before it can reach the SRAM interface.
  * Read data is written into responseQ, adding another register boundary before
  * the parent module observes it.
  */
class SparseMemBank(params: VecParams) extends Module {
  private val responseDepth = 2
  private val wordBits = params.sparseWordBytes * 8

  require(params.sparseWordBytes == 4, "SparseMem atomics require 32-bit words")
  require(
    params.sparseEntriesPerBank >= 2 && isPow2(params.sparseEntriesPerBank),
    "SparseMem bank depth must be a power of two"
  )

  val io = IO(new Bundle {
    val req = Flipped(Decoupled(new SparseMemBankReq(params)))
    val resp = Decoupled(new SparseMemBankResp(params))
  })

  val sram = Module(new SRAMTemplate(
    gen = UInt(wordBits.W),
    set = params.sparseEntriesPerBank,
    way = 1,
    singlePort = true,
    holdRead = false,
    hasMbist = true,
    useBitmask = false,
    setup = 1,
    latency = 1
  ))

  private val responseQ = Module(new Queue(
    new SparseMemBankResp(params),
    entries = responseDepth,
    pipe = true,
    flow = false
  ))
  io.resp <> responseQ.io.deq

  // A credit is reserved when an SRAM operation issues and is returned only
  // when its registered response leaves the bank.
  private val responseCredits = RegInit(responseDepth.U(log2Ceil(responseDepth + 1).W))

  private val reqValid = RegInit(false.B)
  private val reqReg = Reg(new SparseMemBankReq(params))

  // Metadata for the operation issued on the preceding cycle. For an atomic,
  // this is also the writeback metadata used in the second SRAM-port cycle.
  private val completionValid = RegInit(false.B)
  private val completionReg = Reg(new SparseMemBankReq(params))
  private val completionIsLoad = completionReg.op === SparseMemOp.sm2v
  private val completionIsStore = completionReg.op === SparseMemOp.v2sm
  private val completionIsAtomic = SparseMemOp.isAtomic(completionReg.op)

  private def atomicResult(oldData: UInt, op: UInt, operand: UInt): UInt =
    MuxLookup(op, oldData)(Seq(
      SparseMemOp.intAdd -> (oldData + operand),
      SparseMemOp.intAnd -> (oldData & operand),
      SparseMemOp.intOr  -> (oldData | operand),
      SparseMemOp.intXor -> (oldData ^ operand)
    ))

  private val atomicWriteback = completionValid && completionIsAtomic
  private val responseCreditAvailable = responseCredits.orR || io.resp.fire
  private val requestCanIssue = reqValid && !atomicWriteback && responseCreditAvailable
  private val requestIsLoad = reqReg.op === SparseMemOp.sm2v
  private val requestIsStore = reqReg.op === SparseMemOp.v2sm
  private val requestIsAtomic = SparseMemOp.isAtomic(reqReg.op)
  // Parent scheduling emits a multi-lane atomic only when several binary
  // integer adds to the same word have been merged. In that case operand is
  // the per-lane one-mask; all ordinary atomics remain single-lane requests.
  private val requestMergesAdd =
    reqReg.op === SparseMemOp.intAdd && PopCount(reqReg.laneMask) > 1.U
  private val requestOperand = Mux(
    requestMergesAdd,
    PopCount(reqReg.operand).pad(wordBits),
    reqReg.operand
  )

  sram.io.r.req.valid := requestCanIssue && (requestIsLoad || requestIsAtomic)
  sram.io.r.req.bits.setIdx := reqReg.row

  sram.io.w.req.valid := atomicWriteback && sram.io.r.resp.valid ||
    requestCanIssue && requestIsStore
  sram.io.w.req.bits.setIdx := Mux(atomicWriteback, completionReg.row, reqReg.row)
  sram.io.w.req.bits.data := VecInit(Seq(Mux(
    atomicWriteback,
    atomicResult(sram.io.r.resp.data(0), completionReg.op, completionReg.operand),
    reqReg.operand
  )))

  private val requestReadFire = sram.io.r.req.fire
  private val requestStoreFire = sram.io.w.req.fire && !atomicWriteback
  private val requestIssue = requestReadFire || requestStoreFire

  // Elastic one-entry input register. Replacement on the issue cycle preserves
  // one-request-per-cycle throughput for ordinary reads and stores.
  io.req.ready := !atomicWriteback && (!reqValid || requestIssue)
  when(io.req.fire) {
    reqReg := io.req.bits
  }
  when(io.req.fire =/= requestIssue) {
    reqValid := io.req.fire
  }

  completionValid := requestIssue
  when(requestIssue) {
    completionReg := reqReg
    completionReg.operand := requestOperand
  }

  responseQ.io.enq.valid := completionValid
  responseQ.io.enq.bits.data := Mux(completionIsStore, 0.U, sram.io.r.resp.data(0))
  responseQ.io.enq.bits.laneMask := completionReg.laneMask
  responseQ.io.enq.bits.hasData := !completionIsStore

  when(requestIssue && !io.resp.fire) {
    responseCredits := responseCredits - 1.U
  }.elsewhen(!requestIssue && io.resp.fire) {
    responseCredits := responseCredits + 1.U
  }

  when(io.req.fire) {
    assert(SparseMemOp.isSupported(io.req.bits.op), "unsupported SparseMem bank operation")
    assert(io.req.bits.laneMask.orR, "SparseMem bank request has no destination lane")
  }
  when(completionValid) {
    assert(responseQ.io.enq.ready, "SparseMem bank response reservation was lost")
  }
  when(completionValid && (completionIsLoad || completionIsAtomic)) {
    assert(sram.io.r.resp.valid, "SparseMem SRAM read response did not arrive in one cycle")
  }
  when(atomicWriteback) {
    assert(sram.io.w.req.fire, "SparseMem atomic writeback must occupy the cycle after its read")
    assert(!io.req.fire, "SparseMem bank accepted a request during atomic writeback")
    assert(!requestIssue, "SparseMem bank issued a request during atomic writeback")
  }
  assert(!(sram.io.r.req.fire && sram.io.w.req.fire), "SparseMem single-port bank read and wrote together")
}

object SparseMemState extends ChiselEnum {
  val idle, active, response = Value
}

class SparseMem(params: VecParams) extends Module {
  import SparseMemState._

  private val bankCount = params.sparseBankCount
  private val entriesPerBank = params.sparseEntriesPerBank
  private val laneCount = params.sparseLaneWidth
  private val bankBits = log2Ceil(bankCount)
  private val rowBits = log2Ceil(entriesPerBank)
  private val wordAddrBits = bankBits + rowBits
  private val byteOffsetBits = log2Ceil(params.sparseWordBytes)

  private def lowestOneHot(value: UInt): UInt = {
    val width = value.getWidth
    val lowerOrSelf = Iterator
      .iterate(1)(_ << 1)
      .takeWhile(_ < width)
      .foldLeft(value) { (prefix, shift) =>
        prefix | (prefix << shift)(width - 1, 0)
      }
    lowerOrSelf & ~(lowerOrSelf << 1)(width - 1, 0)
  }

  require(laneCount > 0)
  require(bankCount >= 2 && isPow2(bankCount), "SparseMem bank count must be a power of two")
  require(entriesPerBank >= 2 && isPow2(entriesPerBank), "SparseMem bank depth must be a power of two")
  require(params.sparsememAddrBits >= wordAddrBits + byteOffsetBits,
    "SparseMem byte address is too narrow for its SRAM organization")
  require(params.sparseWordBytes == 4, "SparseMem datapath requires 32-bit SRAM words")

  val req = IO(Flipped(Decoupled(new SparseMemReq(params))))
  val resp = IO(Decoupled(new SparseMemResp(params)))

  val banks = Seq.tabulate(bankCount) { b =>
    val bank = Module(new SparseMemBank(params))
    bank.suggestName(s"bank_$b")
    bank
  }
  MbistPipeline.PlaceMbistPipeline(2, "VecSparseMem", true)

  private val state = RegInit(idle)
  private val reqReg = Reg(new SparseMemReq(params))
  private val bankReg = Reg(Vec(laneCount, UInt(bankBits.W)))
  private val rowReg = Reg(Vec(laneCount, UInt(rowBits.W)))
  private val binaryOperandReg = Reg(Vec(laneCount, Bool()))
  private val oneOperandReg = Reg(Vec(laneCount, Bool()))
  private val toIssue = RegInit(0.U(laneCount.W))
  private val unfinished = RegInit(0.U(laneCount.W))
  private val outReg = Reg(Vec(laneCount, UInt(32.W)))

  private val fullAddr = Wire(Vec(laneCount, UInt(params.sparsememAddrBits.W)))
  private val wordAddr = Wire(Vec(laneCount, UInt(wordAddrBits.W)))
  private val inputBank = Wire(Vec(laneCount, UInt(bankBits.W)))
  private val inputRow = Wire(Vec(laneCount, UInt(rowBits.W)))
  for (lane <- 0 until laneCount) {
    fullAddr(lane) := req.bits.baseAddr + req.bits.offset(lane)
    wordAddr(lane) := fullAddr(lane)(wordAddrBits + byteOffsetBits - 1, byteOffsetBits)
    inputBank(lane) := wordAddr(lane)(bankBits - 1, 0)
    inputRow(lane) := wordAddr(lane)(wordAddrBits - 1, bankBits)
  }

  private val isLoad = reqReg.op === SparseMemOp.sm2v
  private val isBinaryAdd = reqReg.op === SparseMemOp.intAdd
  private val binaryOperand = binaryOperandReg.asUInt
  private val oneOperand = oneOperandReg.asUInt

  private val bankGroupMask = Wire(Vec(bankCount, UInt(laneCount.W)))
  for (b <- 0 until bankCount) {
    val candidates = VecInit.tabulate(laneCount) { lane =>
      toIssue(lane) && bankReg(lane) === b.U
    }.asUInt
    val selectedOH = lowestOneHot(candidates)
    val selectedRow = Mux1H(selectedOH, rowReg)
    val selectedData = Mux1H(selectedOH, reqReg.inData)
    val selectedBinaryOperand = Mux1H(selectedOH, binaryOperand)
    val sameRow = VecInit.tabulate(laneCount) { lane =>
      candidates(lane) && rowReg(lane) === selectedRow
    }.asUInt
    val sameRowBinaryAdd = VecInit.tabulate(laneCount) { lane =>
      sameRow(lane) && binaryOperand(lane)
    }.asUInt
    val mergeBinaryAdd = isBinaryAdd && selectedBinaryOperand &&
      (sameRowBinaryAdd & ~selectedOH).orR
    val groupMask = Mux(isLoad, sameRow, Mux(mergeBinaryAdd, sameRowBinaryAdd, selectedOH))
    val addOneMask = (groupMask & oneOperand).pad(32)

    bankGroupMask(b) := groupMask
    banks(b).io.req.valid := state === active && candidates.orR
    banks(b).io.req.bits.row := selectedRow
    banks(b).io.req.bits.op := reqReg.op
    banks(b).io.req.bits.operand := Mux(
      mergeBinaryAdd,
      addOneMask,
      selectedData
    )
    banks(b).io.req.bits.laneMask := groupMask
    banks(b).io.resp.ready := state === active
  }

  private val issuedMask = VecInit.tabulate(bankCount) { b =>
    Mux(banks(b).io.req.fire, bankGroupMask(b), 0.U(laneCount.W))
  }.reduce(_ | _)
  private val completedMask = VecInit.tabulate(bankCount) { b =>
    Mux(banks(b).io.resp.fire, banks(b).io.resp.bits.laneMask, 0.U(laneCount.W))
  }.reduce(_ | _)

  for (lane <- 0 until laneCount) {
    val laneResponses = banks.map { bank =>
      bank.io.resp.fire && bank.io.resp.bits.hasData && bank.io.resp.bits.laneMask(lane)
    }
    when(VecInit(laneResponses).asUInt.orR) {
      outReg(lane) := Mux1H(laneResponses.zip(banks.map(_.io.resp.bits.data)))
    }
    assert(PopCount(VecInit(laneResponses)) <= 1.U, "multiple SparseMem banks responded to one lane")
  }

  req.ready := state === idle
  resp.valid := state === response
  resp.bits.outData := outReg

  switch(state) {
    is(idle) {
      when(req.fire) {
        assert(SparseMemOp.isSupported(req.bits.op), "unsupported SparseMem operation")
        reqReg := req.bits
        binaryOperandReg := VecInit(req.bits.inData.map(data => data === 0.U || data === 1.U))
        oneOperandReg := VecInit(req.bits.inData.map(_ === 1.U))
        toIssue := req.bits.mask
        unfinished := req.bits.mask
        outReg := req.bits.inData
        bankReg := inputBank
        rowReg := inputRow
        state := Mux(req.bits.mask.orR, active, response)
      }
    }

    is(active) {
      when(issuedMask.orR) {
        toIssue := toIssue & ~issuedMask
      }
      when(completedMask.orR) {
        val nextUnfinished = unfinished & ~completedMask
        unfinished := nextUnfinished
        when(!nextUnfinished.orR) {
          assert(!(toIssue & ~issuedMask).orR, "SparseMem completed before all lanes were issued")
          state := response
        }
      }
    }

    is(response) {
      when(resp.fire) {
        toIssue := 0.U
        unfinished := 0.U
        state := idle
      }
    }
  }
}
