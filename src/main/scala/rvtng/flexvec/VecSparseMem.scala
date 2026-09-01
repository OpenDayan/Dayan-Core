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
  val context = UInt(log2Ceil(params.sparseOutstandingDepth).W)
  val row = UInt(log2Ceil(params.sparseEntriesPerBank).W)
  val op = UInt(6.W)
  val operand = UInt(32.W)
  val laneMask = UInt(params.sparseLaneWidth.W)
}

class SparseMemBankResp(params: VecParams) extends Bundle {
  val context = UInt(log2Ceil(params.sparseOutstandingDepth).W)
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
  responseQ.io.enq.bits.context := completionReg.context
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

class SparseMem(params: VecParams) extends Module {
  private val bankCount = params.sparseBankCount
  private val entriesPerBank = params.sparseEntriesPerBank
  private val laneCount = params.sparseLaneWidth
  private val contextDepth = params.sparseOutstandingDepth
  private val contextBits = log2Ceil(contextDepth)
  private val contextCountBits = log2Ceil(contextDepth + 1)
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
  require(contextDepth > 1 && isPow2(contextDepth),
    "SparseMem outstanding depth must be a power of two greater than one")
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

  private val contextOp = Reg(Vec(contextDepth, UInt(6.W)))
  private val contextBank = Reg(Vec(contextDepth, Vec(laneCount, UInt(bankBits.W))))
  private val contextRow = Reg(Vec(contextDepth, Vec(laneCount, UInt(rowBits.W))))
  private val contextBinaryOperand = Reg(Vec(contextDepth, UInt(laneCount.W)))
  private val contextOneOperand = Reg(Vec(contextDepth, UInt(laneCount.W)))
  private val contextToIssue = RegInit(VecInit(Seq.fill(contextDepth)(0.U(laneCount.W))))
  private val contextUnfinished = RegInit(VecInit(Seq.fill(contextDepth)(0.U(laneCount.W))))
  private val contextData = Reg(Vec(contextDepth, Vec(laneCount, UInt(32.W))))

  private val allocatePtr = RegInit(0.U(contextBits.W))
  private val dispatchPtr = RegInit(0.U(contextBits.W))
  private val collectPtr = RegInit(0.U(contextBits.W))
  private val contextCount = RegInit(0.U(contextCountBits.W))
  private val undispatchedCount = RegInit(0.U(contextCountBits.W))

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

  private val dispatchValid = undispatchedCount =/= 0.U
  private val dispatchOp = contextOp(dispatchPtr)
  private val dispatchBank = contextBank(dispatchPtr)
  private val dispatchRow = contextRow(dispatchPtr)
  private val dispatchData = contextData(dispatchPtr)
  private val dispatchBinaryOperand = contextBinaryOperand(dispatchPtr)
  private val dispatchOneOperand = contextOneOperand(dispatchPtr)
  private val dispatchToIssue = contextToIssue(dispatchPtr)
  private val isLoad = dispatchOp === SparseMemOp.sm2v
  private val isBinaryAdd = dispatchOp === SparseMemOp.intAdd

  private val bankGroupMask = Wire(Vec(bankCount, UInt(laneCount.W)))
  for (b <- 0 until bankCount) {
    val candidates = VecInit.tabulate(laneCount) { lane =>
      dispatchToIssue(lane) && dispatchBank(lane) === b.U
    }.asUInt
    val selectedOH = lowestOneHot(candidates)
    val selectedRow = Mux1H(selectedOH, dispatchRow)
    val selectedData = Mux1H(selectedOH, dispatchData)
    val selectedBinaryOperand = Mux1H(selectedOH, dispatchBinaryOperand)
    val sameRow = VecInit.tabulate(laneCount) { lane =>
      candidates(lane) && dispatchRow(lane) === selectedRow
    }.asUInt
    val sameRowBinaryAdd = VecInit.tabulate(laneCount) { lane =>
      sameRow(lane) && dispatchBinaryOperand(lane)
    }.asUInt
    val mergeBinaryAdd = isBinaryAdd && selectedBinaryOperand &&
      (sameRowBinaryAdd & ~selectedOH).orR
    val groupMask = Mux(isLoad, sameRow, Mux(mergeBinaryAdd, sameRowBinaryAdd, selectedOH))
    val addOneMask = (groupMask & dispatchOneOperand).pad(32)

    bankGroupMask(b) := groupMask
    banks(b).io.req.valid := dispatchValid && candidates.orR
    banks(b).io.req.bits.context := dispatchPtr
    banks(b).io.req.bits.row := selectedRow
    banks(b).io.req.bits.op := dispatchOp
    banks(b).io.req.bits.operand := Mux(
      mergeBinaryAdd,
      addOneMask,
      selectedData
    )
    banks(b).io.req.bits.laneMask := groupMask
  }

  private val issuedMask = VecInit.tabulate(bankCount) { b =>
    Mux(banks(b).io.req.fire, bankGroupMask(b), 0.U(laneCount.W))
  }.reduce(_ | _)
  private val nextDispatchToIssue = dispatchToIssue & ~issuedMask
  private val dispatchFinishes = dispatchValid && !nextDispatchToIssue.orR

  private val headComplete = contextCount =/= 0.U && !contextUnfinished(collectPtr).orR
  resp.valid := headComplete
  resp.bits.outData := contextData(collectPtr)
  private val collectTarget = Mux(resp.fire, collectPtr + 1.U, collectPtr)
  private val collectTargetValid = Mux(resp.fire, contextCount > 1.U, contextCount =/= 0.U)

  for (b <- 0 until bankCount) {
    banks(b).io.resp.ready := collectTargetValid &&
      banks(b).io.resp.bits.context === collectTarget
  }

  private val completedMask = VecInit.tabulate(bankCount) { b =>
    Mux(banks(b).io.resp.fire, banks(b).io.resp.bits.laneMask, 0.U(laneCount.W))
  }.reduceTree(_ | _)

  for (lane <- 0 until laneCount) {
    val laneResponses = banks.map { bank =>
      bank.io.resp.fire && bank.io.resp.bits.hasData && bank.io.resp.bits.laneMask(lane)
    }
    when(VecInit(laneResponses).asUInt.orR) {
      contextData(collectTarget)(lane) :=
        Mux1H(laneResponses.zip(banks.map(_.io.resp.bits.data)))
    }
    assert(PopCount(VecInit(laneResponses)) <= 1.U, "multiple SparseMem banks responded to one lane")
  }

  req.ready := contextCount < contextDepth.U || resp.fire

  when(req.fire) {
    assert(SparseMemOp.isSupported(req.bits.op), "unsupported SparseMem operation")
    contextOp(allocatePtr) := req.bits.op
    contextBank(allocatePtr) := inputBank
    contextRow(allocatePtr) := inputRow
    contextBinaryOperand(allocatePtr) :=
      VecInit(req.bits.inData.map(data => data === 0.U || data === 1.U)).asUInt
    contextOneOperand(allocatePtr) := VecInit(req.bits.inData.map(_ === 1.U)).asUInt
    contextToIssue(allocatePtr) := req.bits.mask
    contextUnfinished(allocatePtr) := req.bits.mask
    contextData(allocatePtr) := req.bits.inData
    allocatePtr := allocatePtr + 1.U
  }

  when(issuedMask.orR) {
    contextToIssue(dispatchPtr) := nextDispatchToIssue
  }
  when(dispatchFinishes) {
    contextToIssue(dispatchPtr) := 0.U
    dispatchPtr := dispatchPtr + 1.U
  }

  when(completedMask.orR) {
    assert((completedMask & ~contextUnfinished(collectTarget)) === 0.U,
      "SparseMem completed a lane outside the collecting context")
    contextUnfinished(collectTarget) :=
      contextUnfinished(collectTarget) & ~completedMask
  }

  when(resp.fire) {
    when(!req.fire || allocatePtr =/= collectPtr) {
      contextUnfinished(collectPtr) := 0.U
    }
    collectPtr := collectPtr + 1.U
  }

  when(req.fire =/= resp.fire) {
    contextCount := Mux(req.fire, contextCount + 1.U, contextCount - 1.U)
  }
  when(req.fire =/= dispatchFinishes) {
    undispatchedCount :=
      Mux(req.fire, undispatchedCount + 1.U, undispatchedCount - 1.U)
  }

  assert(undispatchedCount <= contextCount,
    "SparseMem has more undispatched contexts than allocated contexts")
}
