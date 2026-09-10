package rvtng.uram

import chisel3._
import chisel3.util._
import xs.utils.mbist.MbistPipeline
import xs.utils.sram._

case class SparseMemParms(
  bankCount: Int = 32,
  entriesPerBank: Int = 64,
  wordBytes: Int = 4
) {
  require(bankCount >= 2 && isPow2(bankCount))
  require(entriesPerBank >= 2 && isPow2(entriesPerBank))
  require(wordBytes == 4, "SparseMem currently supports 32-bit words")

  val bankBits: Int = log2Ceil(bankCount)
  val rowBits: Int = log2Ceil(entriesPerBank)
  val wordBits: Int = wordBytes * 8
  val wordAddressBits: Int = bankBits + rowBits
  val byteOffsetBits: Int = log2Ceil(wordBytes)
}

case class SparseMemChannelParms(
  laneCount: Int,
  addressBits: Int,
  idWidth: Int,
  fifoSize: Int = 5
) {
  require(laneCount > 0)
  require(addressBits > 0)
  require(idWidth > 0)
  require(fifoSize >= 2, "SparseMem Channel FIFO depth must be at least two")
}

/** Bank operation category. Every SparseMem Bank supports all three values. */
object SparseMemOp extends ChiselEnum {
  val load, store, atomic = Value
}

/** Atomic function, meaningful only when `SparseMemReq.op` is `atomic`. */
object SparseMemAtomicOp extends ChiselEnum {
  val add, and, or, xor = Value
}

/** One lane's byte offset and store data or atomic operand. */
class SparseMemLaneReq(params: SparseMemChannelParms) extends Bundle {
  val offset = UInt(params.addressBits.W)
  val data = UInt(32.W)
}

/** One ordered vector request.
  *
  * Only valid lanes access Banks. `baseAddress + offset` is byte addressed;
  * low word-offset bits are ignored and high bits wrap to the physical array.
  */
class SparseMemReq(params: SparseMemChannelParms) extends Bundle {
  val id = UInt(params.idWidth.W)
  val baseAddress = UInt(params.addressBits.W)
  val op = SparseMemOp()
  val atomicOp = SparseMemAtomicOp()
  val lanes = Vec(params.laneCount, Valid(new SparseMemLaneReq(params)))
}

/** One ordered vector response.
  *
  * Load and Atomic return the loaded or pre-update word for valid lanes.
  * Store and invalid lanes return their request data. Store responses are also
  * the completion acknowledgement used to preserve channel ordering.
  */
class SparseMemResp(params: SparseMemChannelParms) extends Bundle {
  val id = UInt(params.idWidth.W)
  val data = Vec(params.laneCount, UInt(32.W))
}

/** SparseMem Channel, using the same `a` request / `d` response convention as
  * `URAMIf`.
  */
class SparseMemIf(val params: SparseMemChannelParms) extends Bundle {
  val a = Decoupled(new SparseMemReq(params))
  val d = Flipped(Decoupled(new SparseMemResp(params)))
}

class SparseMemBankReq(
  params: SparseMemParms,
  sourceWidth: Int,
  laneCount: Int
) extends Bundle {
  val source = UInt(sourceWidth.W)
  val row = UInt(params.rowBits.W)
  val op = SparseMemOp()
  val atomicOp = SparseMemAtomicOp()
  val operand = UInt(32.W)
  val laneMask = UInt(laneCount.W)
}

class SparseMemBankResp(
  sourceWidth: Int,
  laneCount: Int
) extends Bundle {
  val source = UInt(sourceWidth.W)
  val data = UInt(32.W)
  val laneMask = UInt(laneCount.W)
  val hasData = Bool()
}

/** One independently scheduled single-port SparseMem bank. */
class SparseMemBank(
  params: SparseMemParms,
  laneCount: Int,
  sourceWidth: Int = 1
) extends Module {
  private val responseDepth = 2

  val io = IO(new Bundle {
    val req = Flipped(Decoupled(new SparseMemBankReq(params, sourceWidth, laneCount)))
    val resp = Decoupled(new SparseMemBankResp(sourceWidth, laneCount))
  })

  val sram = Module(new SRAMTemplate(
    gen = UInt(params.wordBits.W),
    set = params.entriesPerBank,
    way = 1,
    singlePort = true,
    holdRead = false,
    hasMbist = true,
    useBitmask = false,
    setup = 1,
    latency = 1
  ))

  private val responseQ = Module(new Queue(
    new SparseMemBankResp(sourceWidth, laneCount),
    entries = responseDepth,
    pipe = true,
    flow = false
  ))
  io.resp <> responseQ.io.deq

  private val responseCredits =
    RegInit(responseDepth.U(log2Ceil(responseDepth + 1).W))
  private val reqValid = RegInit(false.B)
  private val reqReg = Reg(new SparseMemBankReq(params, sourceWidth, laneCount))
  private val completionValid = RegInit(false.B)
  private val completionReg =
    Reg(new SparseMemBankReq(params, sourceWidth, laneCount))

  private val completionIsLoad = completionReg.op === SparseMemOp.load
  private val completionIsStore = completionReg.op === SparseMemOp.store
  private val completionIsAtomic = completionReg.op === SparseMemOp.atomic

  private def atomicResult(
    oldData: UInt,
    op: SparseMemAtomicOp.Type,
    operand: UInt
  ): UInt =
    MuxLookup(op, oldData)(Seq(
      SparseMemAtomicOp.add -> (oldData + operand),
      SparseMemAtomicOp.and -> (oldData & operand),
      SparseMemAtomicOp.or  -> (oldData | operand),
      SparseMemAtomicOp.xor -> (oldData ^ operand)
    ))

  private val atomicWriteback = completionValid && completionIsAtomic
  private val responseCreditAvailable = responseCredits.orR || io.resp.fire
  private val requestCanIssue =
    reqValid && !atomicWriteback && responseCreditAvailable
  private val requestIsLoad = reqReg.op === SparseMemOp.load
  private val requestIsStore = reqReg.op === SparseMemOp.store
  private val requestIsAtomic = reqReg.op === SparseMemOp.atomic
  private val requestMergesAdd =
    requestIsAtomic && reqReg.atomicOp === SparseMemAtomicOp.add &&
      PopCount(reqReg.laneMask) > 1.U
  private val requestOperand = Mux(
    requestMergesAdd,
    PopCount(reqReg.operand).pad(params.wordBits),
    reqReg.operand
  )

  sram.io.r.req.valid := requestCanIssue && (requestIsLoad || requestIsAtomic)
  sram.io.r.req.bits.setIdx := reqReg.row
  sram.io.w.req.valid := atomicWriteback && sram.io.r.resp.valid ||
    requestCanIssue && requestIsStore
  sram.io.w.req.bits.setIdx :=
    Mux(atomicWriteback, completionReg.row, reqReg.row)
  sram.io.w.req.bits.data := VecInit(Seq(Mux(
    atomicWriteback,
    atomicResult(
      sram.io.r.resp.data(0),
      completionReg.atomicOp,
      completionReg.operand
    ),
    reqReg.operand
  )))

  private val requestReadFire = sram.io.r.req.fire
  private val requestStoreFire = sram.io.w.req.fire && !atomicWriteback
  private val requestIssue = requestReadFire || requestStoreFire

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
  responseQ.io.enq.bits.source := completionReg.source
  responseQ.io.enq.bits.data :=
    Mux(completionIsStore, 0.U, sram.io.r.resp.data(0))
  responseQ.io.enq.bits.laneMask := completionReg.laneMask
  responseQ.io.enq.bits.hasData := !completionIsStore

  when(requestIssue && !io.resp.fire) {
    responseCredits := responseCredits - 1.U
  }.elsewhen(!requestIssue && io.resp.fire) {
    responseCredits := responseCredits + 1.U
  }

  when(io.req.fire) {
    assert(io.req.bits.laneMask.orR,
      "SparseMem bank request has no destination lane")
  }
  when(completionValid) {
    assert(responseQ.io.enq.ready,
      "SparseMem bank response reservation was lost")
  }
  when(completionValid && (completionIsLoad || completionIsAtomic)) {
    assert(sram.io.r.resp.valid,
      "SparseMem SRAM read response did not arrive in one cycle")
  }
  when(atomicWriteback) {
    assert(sram.io.w.req.fire,
      "SparseMem atomic writeback must occupy the cycle after its read")
    assert(!io.req.fire,
      "SparseMem bank accepted a request during atomic writeback")
    assert(!requestIssue,
      "SparseMem bank issued a request during atomic writeback")
  }
  assert(!(sram.io.r.req.fire && sram.io.w.req.fire),
    "SparseMem single-port bank read and wrote together")
}

/** Two front entries keep refill independent of the scheduler's late ready.
  * A full front can drain for one cycle while refill resumes on the next, so
  * neither continuous dequeue nor the one-cycle empty-queue latency is lost.
  */
private[uram] class SparseMemRequestQueue[T <: Data](gen: T, entries: Int)
    extends Module {
  require(entries >= 2)

  val io = IO(new Bundle {
    val enq = Flipped(Decoupled(gen))
    val deq = Decoupled(gen)
  })

  private val front = Module(new Queue(gen, 2, pipe = false, flow = false))
  io.deq <> front.io.deq
  if (entries > 2) {
    // pipe lets a full backing queue refill the front and accept a new entry
    // together. Its ready ends at front's registered occupancy, not io.deq.ready.
    val backing = Module(new Queue(
      gen, entries - 2, pipe = true, flow = true))
    backing.io.enq <> io.enq
    front.io.enq <> backing.io.deq
  } else {
    front.io.enq <> io.enq
  }
}

/** One ordered SparseMem channel following PartialURAM's SyncBar structure. */
private[uram] class SparseMemSyncBar(
  params: SparseMemParms,
  channel: SparseMemChannelParms,
  sourceId: Int,
  sourceWidth: Int,
  backendLaneCount: Int
) extends Module {
  require(channel.addressBits >= params.wordAddressBits + params.byteOffsetBits)
  require(channel.laneCount <= backendLaneCount)

  val io = IO(new Bundle {
    val reqIn = Flipped(Decoupled(new SparseMemReq(channel)))
    val reqOut = Vec(params.bankCount,
      Decoupled(new SparseMemBankReq(params, sourceWidth, backendLaneCount)))
    val respIn = Vec(params.bankCount,
      Flipped(Decoupled(new SparseMemBankResp(sourceWidth, backendLaneCount))))
    val respOut = Decoupled(new SparseMemResp(channel))
  })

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

  class LaneFragment extends Bundle {
    val bank = UInt(params.bankBits.W)
    val row = UInt(params.rowBits.W)
    val op = SparseMemOp()
    val atomicOp = SparseMemAtomicOp()
    val data = UInt(32.W)
    val binaryOperand = Bool()
    val oneOperand = Bool()
  }

  class ResponseInfo extends Bundle {
    val id = UInt(channel.idWidth.W)
    val activeLanes = UInt(channel.laneCount.W)
    val inputData = Vec(channel.laneCount, UInt(32.W))
  }

  class LaneResponse extends Bundle {
    val data = UInt(32.W)
    val hasData = Bool()
  }

  private val creditWidth = log2Ceil(channel.fifoSize + 1)
  private val credits = RegInit(channel.fifoSize.U(creditWidth.W))
  private val creditEmpty = credits === 0.U
  private val stagedReq = Wire(Decoupled(new SparseMemReq(channel)))
  stagedReq.valid := io.reqIn.valid && !creditEmpty
  stagedReq.bits := io.reqIn.bits
  io.reqIn.ready := stagedReq.ready && !creditEmpty
  private val reqInQ = Queue(stagedReq, 2, pipe = false, flow = false)

  private val laneFragQ = Seq.fill(channel.laneCount) {
    Module(new SparseMemRequestQueue(new LaneFragment, channel.fifoSize)).io
  }
  private val bankTokenQ = Seq.fill(params.bankCount) {
    Module(new SparseMemRequestQueue(
      UInt(channel.laneCount.W),
      channel.fifoSize
    )).io
  }
  // Isolate lane grouping from cross-channel arbitration and Bank backpressure.
  private val bankReqQ = Seq.fill(params.bankCount) {
    Module(new Queue(
      new SparseMemBankReq(params, sourceWidth, backendLaneCount),
      entries = 2,
      pipe = false,
      flow = false
    )).io
  }
  private val routeQ = Seq.fill(channel.laneCount) {
    Module(new Queue(
      UInt(params.bankBits.W), channel.fifoSize,
      pipe = false, flow = false
    )).io
  }
  private val dataQ = Seq.fill(channel.laneCount) {
    Module(new Queue(
      new LaneResponse, channel.fifoSize,
      pipe = false, flow = false
    )).io
  }
  private val respInfoQ = Module(new Queue(
    new ResponseInfo, channel.fifoSize,
    pipe = false, flow = false
  )).io

  private val activeLanes = VecInit(reqInQ.bits.lanes.map(_.valid)).asUInt
  private val fullAddress = Wire(Vec(
    channel.laneCount, UInt(channel.addressBits.W)))
  private val wordAddress = Wire(Vec(
    channel.laneCount, UInt(params.wordAddressBits.W)))
  private val inputBank = Wire(Vec(
    channel.laneCount, UInt(params.bankBits.W)))
  private val inputRow = Wire(Vec(
    channel.laneCount, UInt(params.rowBits.W)))
  for (lane <- 0 until channel.laneCount) {
    fullAddress(lane) :=
      reqInQ.bits.baseAddress + reqInQ.bits.lanes(lane).bits.offset
    wordAddress(lane) := fullAddress(lane)(
      params.wordAddressBits + params.byteOffsetBits - 1,
      params.byteOffsetBits
    )
    inputBank(lane) := wordAddress(lane)(params.bankBits - 1, 0)
    inputRow(lane) :=
      wordAddress(lane)(params.wordAddressBits - 1, params.bankBits)
  }

  private val bankLaneMask = Wire(Vec(
    params.bankCount, UInt(channel.laneCount.W)))
  for (bank <- 0 until params.bankCount) {
    bankLaneMask(bank) := VecInit.tabulate(channel.laneCount) { lane =>
      activeLanes(lane) && inputBank(lane) === bank.U
    }.asUInt
  }
  private val neededBanks = VecInit(bankLaneMask.map(_.orR)).asUInt

  private val laneFragReady = VecInit.tabulate(channel.laneCount) { lane =>
    val need = reqInQ.valid && activeLanes(lane)
    !need || laneFragQ(lane).enq.ready && routeQ(lane).enq.ready
  }.asUInt.andR
  private val bankTokenReady = VecInit.tabulate(params.bankCount) { bank =>
    val need = reqInQ.valid && neededBanks(bank)
    !need || bankTokenQ(bank).enq.ready
  }.asUInt.andR

  reqInQ.ready := respInfoQ.enq.ready && laneFragReady && bankTokenReady
  respInfoQ.enq.valid := reqInQ.fire
  respInfoQ.enq.bits.id := reqInQ.bits.id
  respInfoQ.enq.bits.activeLanes := activeLanes
  respInfoQ.enq.bits.inputData :=
    VecInit(reqInQ.bits.lanes.map(_.bits.data))

  for (lane <- 0 until channel.laneCount) {
    val q = laneFragQ(lane)
    val data = reqInQ.bits.lanes(lane).bits.data
    q.enq.valid := reqInQ.fire && activeLanes(lane)
    q.enq.bits.bank := inputBank(lane)
    q.enq.bits.row := inputRow(lane)
    q.enq.bits.op := reqInQ.bits.op
    q.enq.bits.atomicOp := reqInQ.bits.atomicOp
    q.enq.bits.data := data
    q.enq.bits.binaryOperand := data === 0.U || data === 1.U
    q.enq.bits.oneOperand := data === 1.U
    // The physical Bank is already known here. Record the ordered route before
    // scheduling so route capacity and its write enable leave the grouping path.
    routeQ(lane).enq.valid := q.enq.valid
    routeQ(lane).enq.bits := inputBank(lane)
    assert(!(q.enq.valid && !q.enq.ready),
      "SparseMem lane fragment was not accepted atomically")
    assert(!(routeQ(lane).enq.valid && !routeQ(lane).enq.ready),
      "SparseMem lane route was not recorded atomically")
  }

  for (bank <- 0 until params.bankCount) {
    val q = bankTokenQ(bank)
    q.enq.valid := reqInQ.fire && neededBanks(bank)
    q.enq.bits := bankLaneMask(bank)
    assert(!(q.enq.valid && !q.enq.ready),
      "SparseMem bank token was not accepted atomically")
  }
  assert(!(respInfoQ.enq.valid && !respInfoQ.enq.ready),
    "SparseMem response metadata was not accepted atomically")

  private val bankActive =
    RegInit(VecInit(Seq.fill(params.bankCount)(false.B)))
  private val bankRemaining = RegInit(VecInit(
    Seq.fill(params.bankCount)(0.U(channel.laneCount.W))))
  private val bankGroupMask = Wire(Vec(
    params.bankCount, UInt(channel.laneCount.W)))
  private val bankScheduleFire = Wire(Vec(params.bankCount, Bool()))

  // Compare lane heads in parallel with priority selection, once per channel.
  // The Bank's remaining mask restricts these candidates to the same request;
  // allTokenLanesReady prevents a later lane head from being used prematurely.
  private val mergePeers = VecInit.tabulate(channel.laneCount) { lane =>
    val fragment = laneFragQ(lane).deq.bits
    val mergeLoad = fragment.op === SparseMemOp.load
    val mergeAdd = fragment.op === SparseMemOp.atomic &&
      fragment.atomicOp === SparseMemAtomicOp.add && fragment.binaryOperand
    VecInit.tabulate(channel.laneCount) { peer =>
      val other = laneFragQ(peer).deq.bits
      // A lower lane cannot remain when this lane wins lowestOneHot.
      if (peer < lane) false.B
      else if (lane == peer) true.B
      else fragment.row === other.row &&
        (mergeLoad || mergeAdd && other.binaryOperand)
    }.asUInt
  }

  for (bank <- 0 until params.bankCount) {
    val token = bankTokenQ(bank)
    val scheduledReq = bankReqQ(bank).enq
    val remaining = bankRemaining(bank)
    val fragmentMatches = VecInit.tabulate(channel.laneCount) { lane =>
      laneFragQ(lane).deq.valid &&
        laneFragQ(lane).deq.bits.bank === bank.U
    }
    val allTokenLanesReady =
      (remaining & ~fragmentMatches.asUInt) === 0.U
    val selectedOH = lowestOneHot(remaining)
    val selectedRow = Mux1H(selectedOH, laneFragQ.map(_.deq.bits.row))
    val selectedData = Mux1H(selectedOH, laneFragQ.map(_.deq.bits.data))
    val selectedOp = SparseMemOp.safe(
      Mux1H(selectedOH, laneFragQ.map(_.deq.bits.op.asUInt)))._1
    val selectedAtomicOp =
      Mux1H(selectedOH, laneFragQ.map(_.deq.bits.atomicOp))
    val groupMask = remaining & Mux1H(selectedOH, mergePeers)
    // Only binary adds form multi-lane atomic groups. A singleton still carries
    // its literal operand; the Bank counts the one-mask only for merged adds.
    val mergeBinaryAdd = selectedOp === SparseMemOp.atomic &&
      (groupMask & ~selectedOH).orR
    val addOneMask = VecInit.tabulate(channel.laneCount) { lane =>
      groupMask(lane) && laneFragQ(lane).deq.bits.oneOperand
    }.asUInt.pad(32)
    val nextRemaining = remaining & ~groupMask
    val lastGroup = !nextRemaining.orR
    bankGroupMask(bank) := groupMask
    scheduledReq.valid := bankActive(bank) && allTokenLanesReady
    scheduledReq.bits.source := sourceId.U
    scheduledReq.bits.row := selectedRow
    scheduledReq.bits.op := selectedOp
    scheduledReq.bits.atomicOp := selectedAtomicOp
    scheduledReq.bits.operand :=
      Mux(mergeBinaryAdd, addOneMask, selectedData)
    scheduledReq.bits.laneMask := groupMask.pad(backendLaneCount)
    io.reqOut(bank) <> bankReqQ(bank).deq
    bankScheduleFire(bank) := scheduledReq.fire

    token.deq.ready := !bankActive(bank) ||
      scheduledReq.fire && lastGroup
    when(token.deq.fire) {
      bankActive(bank) := true.B
      bankRemaining(bank) := token.deq.bits
    }.elsewhen(scheduledReq.fire) {
      bankActive(bank) := !lastGroup
      bankRemaining(bank) := nextRemaining
    }

    when(scheduledReq.fire) {
      assert(groupMask.orR, "SparseMem bank issued an empty lane group")
      assert(allTokenLanesReady,
        "SparseMem bank issued before its ordered token was ready")
    }
  }

  for (lane <- 0 until channel.laneCount) {
    val bankFires = VecInit.tabulate(params.bankCount) { bank =>
      bankScheduleFire(bank) && bankGroupMask(bank)(lane)
    }
    val consumed = bankFires.asUInt.orR
    laneFragQ(lane).deq.ready := consumed
    assert(PopCount(bankFires) <= 1.U,
      "multiple SparseMem banks consumed one lane")
  }

  private val bankResponseLaneFire = Wire(Vec(
    params.bankCount, Vec(channel.laneCount, Bool())))
  for (bank <- 0 until params.bankCount) {
    val laneReady = VecInit.tabulate(channel.laneCount) { lane =>
      val needed = io.respIn(bank).valid &&
        io.respIn(bank).bits.laneMask(lane)
      !needed || routeQ(lane).deq.valid &&
        routeQ(lane).deq.bits === bank.U && dataQ(lane).enq.ready
    }
    io.respIn(bank).ready := laneReady.asUInt.andR
    for (lane <- 0 until channel.laneCount) {
      bankResponseLaneFire(bank)(lane) :=
        io.respIn(bank).fire && io.respIn(bank).bits.laneMask(lane)
    }
    when(io.respIn(bank).fire) {
      assert(io.respIn(bank).bits.source === sourceId.U)
      if (channel.laneCount < backendLaneCount) {
        assert(!io.respIn(bank).bits
          .laneMask(backendLaneCount - 1, channel.laneCount).orR)
      }
    }
  }

  for (lane <- 0 until channel.laneCount) {
    val responseSources = VecInit.tabulate(params.bankCount) { bank =>
      bankResponseLaneFire(bank)(lane)
    }
    val responseArrived = responseSources.asUInt.orR
    routeQ(lane).deq.ready := responseArrived
    dataQ(lane).enq.valid := responseArrived
    dataQ(lane).enq.bits.data :=
      Mux1H(responseSources, io.respIn.map(_.bits.data))
    dataQ(lane).enq.bits.hasData :=
      Mux1H(responseSources, io.respIn.map(_.bits.hasData))
    assert(PopCount(responseSources) <= 1.U,
      "multiple SparseMem banks responded to one lane")
    assert(!(dataQ(lane).enq.valid && !dataQ(lane).enq.ready),
      "SparseMem lane response queue overflowed")
    when(responseArrived) {
      assert(routeQ(lane).deq.valid,
        "SparseMem response arrived without a lane route")
    }
  }

  private val responseDataReady = VecInit.tabulate(channel.laneCount) { lane =>
    !respInfoQ.deq.bits.activeLanes(lane) || dataQ(lane).deq.valid
  }.asUInt.andR
  io.respOut.valid := respInfoQ.deq.valid && responseDataReady
  io.respOut.bits.id := respInfoQ.deq.bits.id
  for (lane <- 0 until channel.laneCount) {
    val laneInfo = dataQ(lane).deq.bits
    io.respOut.bits.data(lane) := Mux(
      respInfoQ.deq.bits.activeLanes(lane) && laneInfo.hasData,
      laneInfo.data,
      respInfoQ.deq.bits.inputData(lane)
    )
    dataQ(lane).deq.ready :=
      io.respOut.fire && respInfoQ.deq.bits.activeLanes(lane)
  }
  respInfoQ.deq.ready := io.respOut.fire

  private val creditAdd = io.respOut.fire
  private val creditSub = io.reqIn.fire
  when(creditAdd =/= creditSub) {
    credits := Mux(creditAdd, credits + 1.U, credits - 1.U)
  }
  assert(credits <= channel.fifoSize.U,
    "SparseMem credit count exceeded its channel FIFO depth")
}

/** Shared SparseMem bank array with one ordered SyncBar per channel. */
class SparseMem(
  params: SparseMemParms,
  channels: Seq[SparseMemChannelParms]
) extends Module {
  require(channels.nonEmpty, "SparseMem requires at least one channel")
  channels.foreach { channel =>
    require(channel.addressBits >=
      params.wordAddressBits + params.byteOffsetBits)
  }

  private val sourceWidth = math.max(1, log2Ceil(channels.length))
  private val backendLaneCount = channels.map(_.laneCount).max

  val io = IO(new Bundle {
    val ifs = MixedVec(channels.map(channel =>
      Flipped(new SparseMemIf(channel))))
  })

  private val syncBars = channels.zipWithIndex.map { case (channel, source) =>
    val sync = Module(new SparseMemSyncBar(
      params, channel, source, sourceWidth, backendLaneCount
    ))
    sync.io.reqIn <> io.ifs(source).a
    sync.io.respOut <> io.ifs(source).d
    sync
  }

  val banks = Seq.tabulate(params.bankCount) { bank =>
    val memoryBank = Module(new SparseMemBank(
      params, backendLaneCount, sourceWidth
    ))
    memoryBank.suggestName(s"bank_$bank")
    memoryBank
  }

  for (bank <- 0 until params.bankCount) {
    val arb = Module(new RRArbiter(
      new SparseMemBankReq(params, sourceWidth, backendLaneCount),
      channels.length,
      initLastGrant = true
    ))
    for (source <- channels.indices) {
      arb.io.in(source) <> syncBars(source).io.reqOut(bank)
    }
    banks(bank).io.req <> arb.io.out

    for (source <- channels.indices) {
      val response = syncBars(source).io.respIn(bank)
      response.valid := banks(bank).io.resp.valid &&
        banks(bank).io.resp.bits.source === source.U
      response.bits := banks(bank).io.resp.bits
    }
    banks(bank).io.resp.ready := MuxLookup(
      banks(bank).io.resp.bits.source,
      false.B
    )(channels.indices.map { source =>
      source.U -> syncBars(source).io.respIn(bank).ready
    })
    when(banks(bank).io.resp.valid) {
      assert(banks(bank).io.resp.bits.source < channels.length.U,
        "SparseMem bank response has an invalid channel source")
    }
  }

  MbistPipeline.PlaceMbistPipeline(2, "SparseMem", true)
}
