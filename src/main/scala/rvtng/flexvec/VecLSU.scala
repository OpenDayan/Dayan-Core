package rvtng.flexvec

import chisel3._
import chisel3.util._
import rvtng.uram.{
  SparseMemAtomicOp,
  SparseMemOp,
  SparseMemReq,
  SparseMemResp
}
import rvtng.utils.URAMRange

object VecLSUOp extends ChiselEnum {
  val uramLoad = Value
  val uramStore = Value
  val uramScalarLoad = Value
  val uramScalarStore = Value
  val uramBroadcast = Value
  val sparseLinearLoad = Value
  val sparseLinearStore = Value
  val sparseScalarLoad = Value
  val sparseScalarStore = Value
  val sparseBroadcast = Value

  val sparseLoad = Value
  val sparseStore = Value
  val sparseIntAdd = Value
  val sparseIntAnd = Value
  val sparseIntOr = Value
  val sparseIntXor = Value
}

class VecLSUCmd(params: VecParams) extends Bundle {
  private val addrWidth = params.log2MaxThreadCount + params.log2VecRegCount
  val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
  val variableId = UInt(params.vecVariableIdWidth.W)
  val op = VecLSUOp()

  val rfWriteAddr = UInt(addrWidth.W)
  val scalarWriteAddr = UInt(3.W)
  val base = UInt(64.W)
  val scalar = UInt(64.W)
  val uramChannelStride = UInt(20.W)

  val mask = UInt(params.laneWidth.W)
  val uramRange = new URAMRange
}

class VecLSURFData(params: VecParams) extends Bundle {
  val vrs1Data = Vec(params.subRegLaneWidth, UInt(32.W))
  val vrs2Data = Vec(params.subRegLaneWidth, UInt(32.W))
}

class VecLSUInput(params: VecParams) extends Bundle {
  val cmd = new VecLSUCmd(params)
  val rfData = Vec(params.maxVecSubCore, new VecLSURFData(params))
}

class VecLSURfWriteInfo(params: VecParams) extends Bundle {
  val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
  val variableId = UInt(params.vecVariableIdWidth.W)
  val addr = UInt((params.log2MaxThreadCount + params.log2VecRegCount).W)
}

class VecLSUUramReq(params: VecParams) extends Bundle {
  val id = UInt(params.lsuIdWidth.W)
  val isWrite = Bool()
  val address = UInt(params.uramAddrBits.W)
  val channelStride = UInt(20.W)
  val mask = UInt(params.lsuBeatLaneWidth.W)
  val data = Vec(params.lsuBeatLaneWidth, UInt(32.W))
  val uramRange = new URAMRange
}

class VecLSUUramResp(params: VecParams) extends Bundle {
  val id = UInt(params.lsuIdWidth.W)
  val data = Vec(params.lsuBeatLaneWidth, UInt(32.W))
}

class VecLSU(params: VecParams) extends Module {
  private val contextDepth = params.lsuOutstandingDepth
  private val slotWidth = log2Ceil(contextDepth)
  private val countWidth = log2Ceil(contextDepth + 1)

  require(contextDepth > 1 && isPow2(contextDepth),
    "VecLSU outstanding depth must be a power of two greater than one")
  require(params.lsuBeatCount * params.lsuBeatLaneWidth == params.laneWidth)
  require(params.sparseBeatCount * params.sparseLaneWidth == params.laneWidth)

  val io = IO(new Bundle {
    val cmd = Flipped(Valid(new VecLSUInput(params)))
    val cmdCredit = Output(UInt(countWidth.W))
    val rfWriteReq = Vec(params.maxVecSubCore,
      Decoupled(new SubRegfileWriteReq(params)))
    val rfWriteInfo = Valid(new VecLSURfWriteInfo(params))
    val scalarWriteReq = Decoupled(new VecGroupScalarWriteReq(params))
    val issueResp = Valid(new VecGroupIssueResp(params))
    val uramReq = Decoupled(new VecLSUUramReq(params))
    val uramResp = Flipped(Decoupled(new VecLSUUramResp(params)))
    val sparseReq = Decoupled(new SparseMemReq(params.sparseMemChannelParms))
    val sparseResp = Flipped(Decoupled(
      new SparseMemResp(params.sparseMemChannelParms)))
  })

  private def isUram(op: VecLSUOp.Type): Bool =
    op === VecLSUOp.uramLoad || op === VecLSUOp.uramStore ||
      op === VecLSUOp.uramScalarLoad || op === VecLSUOp.uramScalarStore ||
      op === VecLSUOp.uramBroadcast

  private def isSparse(op: VecLSUOp.Type): Bool =
    op === VecLSUOp.sparseLinearLoad || op === VecLSUOp.sparseLinearStore ||
      op === VecLSUOp.sparseScalarLoad || op === VecLSUOp.sparseScalarStore ||
      op === VecLSUOp.sparseBroadcast || op === VecLSUOp.sparseLoad ||
      op === VecLSUOp.sparseStore || op === VecLSUOp.sparseIntAdd ||
      op === VecLSUOp.sparseIntAnd || op === VecLSUOp.sparseIntOr ||
      op === VecLSUOp.sparseIntXor

  private def isSparseAtomic(op: VecLSUOp.Type): Bool =
    op === VecLSUOp.sparseIntAdd || op === VecLSUOp.sparseIntAnd ||
      op === VecLSUOp.sparseIntOr || op === VecLSUOp.sparseIntXor

  private def isSparseStore(op: VecLSUOp.Type): Bool =
    op === VecLSUOp.sparseLinearStore || op === VecLSUOp.sparseScalarStore ||
      op === VecLSUOp.sparseStore || isSparseAtomic(op)

  private def isSingleBeat(op: VecLSUOp.Type): Bool =
    op === VecLSUOp.uramScalarLoad || op === VecLSUOp.uramScalarStore ||
      op === VecLSUOp.uramBroadcast || op === VecLSUOp.sparseScalarLoad ||
      op === VecLSUOp.sparseScalarStore || op === VecLSUOp.sparseBroadcast

  private def writesVector(op: VecLSUOp.Type): Bool =
      op === VecLSUOp.uramLoad || op === VecLSUOp.uramBroadcast ||
      op === VecLSUOp.sparseLinearLoad || op === VecLSUOp.sparseBroadcast ||
      op === VecLSUOp.sparseLoad

  private def writesScalar(op: VecLSUOp.Type): Bool =
    op === VecLSUOp.uramScalarLoad || op === VecLSUOp.sparseScalarLoad

  private def completesAsStore(op: VecLSUOp.Type): Bool =
    op === VecLSUOp.uramStore || op === VecLSUOp.uramScalarStore ||
      isSparseStore(op)

  private def isBroadcast(op: VecLSUOp.Type): Bool =
    op === VecLSUOp.uramBroadcast || op === VecLSUOp.sparseBroadcast

  private def beatMask(mask: UInt, beat: UInt, beatWidth: Int): UInt =
    (mask >> (beat * beatWidth.U))(beatWidth - 1, 0)

  private def beatData(data: Vec[UInt], beat: UInt, beatWidth: Int): Vec[UInt] = {
    val beatBits = beatWidth * 32
    val shifted = data.asUInt >> (beat * beatBits.U)
    shifted(beatBits - 1, 0).asTypeOf(Vec(beatWidth, UInt(32.W)))
  }

  private def flattenRf(input: VecLSUInput, second: Boolean): Vec[UInt] = {
    val data = Wire(Vec(params.laneWidth, UInt(32.W)))
    for (subCore <- 0 until params.maxVecSubCore) {
      for (laneInSubCore <- 0 until params.subRegLaneWidth) {
        val lane = subCore * params.subRegLaneWidth + laneInSubCore
        data(lane) := (if (second) input.rfData(subCore).vrs2Data(laneInSubCore)
          else input.rfData(subCore).vrs1Data(laneInSubCore))
      }
    }
    data
  }

  private def sparseMemOp(op: VecLSUOp.Type): SparseMemOp.Type = {
    val result = WireDefault(SparseMemOp.load)
    when(op === VecLSUOp.sparseLinearStore ||
      op === VecLSUOp.sparseScalarStore || op === VecLSUOp.sparseStore) {
      result := SparseMemOp.store
    }.elsewhen(isSparseAtomic(op)) {
      result := SparseMemOp.atomic
    }
    result
  }

  private def sparseMemAtomicOp(
    op: VecLSUOp.Type
  ): SparseMemAtomicOp.Type = {
    val result = WireDefault(SparseMemAtomicOp.add)
    when(op === VecLSUOp.sparseIntAnd) {
      result := SparseMemAtomicOp.and
    }.elsewhen(op === VecLSUOp.sparseIntOr) {
      result := SparseMemAtomicOp.or
    }.elsewhen(op === VecLSUOp.sparseIntXor) {
      result := SparseMemAtomicOp.xor
    }
    result
  }

  private def sparseBeatId(cmd: VecLSUCmd, beat: UInt): UInt =
    Cat(cmd.threadId, cmd.variableId, beat)

  private val contextInput = Reg(Vec(contextDepth, new VecLSUInput(params)))
  private val contextRespData = Reg(Vec(contextDepth,
    Vec(params.laneWidth, UInt(32.W))))
  private val contextComplete = RegInit(VecInit(Seq.fill(contextDepth)(false.B)))

  private val allocatePtr = RegInit(0.U(slotWidth.W))
  private val sendPtr = RegInit(0.U(slotWidth.W))
  private val responsePtr = RegInit(0.U(slotWidth.W))
  private val retirePtr = RegInit(0.U(slotWidth.W))
  private val contextCount = RegInit(0.U(countWidth.W))
  private val unsentCount = RegInit(0.U(countWidth.W))
  private val pendingResponseCount = RegInit(0.U(countWidth.W))
  private val sendBeat = RegInit(0.U(params.lsuBeatIdWidth.W))
  private val responseBeat = RegInit(0.U(params.lsuBeatIdWidth.W))

  private val hasFreeContext = contextCount < contextDepth.U
  private val cmdAccept = io.cmd.valid && hasFreeContext
  io.cmdCredit := contextDepth.U - contextCount

  when(io.cmd.valid) {
    assert(hasFreeContext, "VecLSU command arrived without an available context credit")
  }
  when(cmdAccept) {
    assert(isUram(io.cmd.bits.cmd.op) || isSparse(io.cmd.bits.cmd.op),
      "unsupported VecLSU operation")
    contextInput(allocatePtr) := io.cmd.bits
    contextComplete(allocatePtr) := false.B
    allocatePtr := allocatePtr + 1.U
  }

  // Request path: one ordered command expands into one or more backend beats.
  private val sendPending = unsentCount =/= 0.U
  private val sendInput = contextInput(sendPtr)
  private val sendVrs1 = flattenRf(sendInput, second = false)
  private val sendVrs2 = flattenRf(sendInput, second = true)
  private val sendUram = isUram(sendInput.cmd.op)
  private val sendSparse = isSparse(sendInput.cmd.op)
  private val sendLastBeat = isSingleBeat(sendInput.cmd.op) || Mux(
    sendUram,
    sendBeat === (params.lsuBeatCount - 1).U,
    sendBeat === (params.sparseBeatCount - 1).U
  )

  io.uramReq.valid := sendPending && sendUram
  io.uramReq.bits.id := 0.U
  io.uramReq.bits.isWrite :=
    sendInput.cmd.op === VecLSUOp.uramStore ||
      sendInput.cmd.op === VecLSUOp.uramScalarStore
  io.uramReq.bits.address := (
    sendInput.cmd.base + sendBeat *
      params.uramChannelsPerGroup.U * sendInput.cmd.uramChannelStride
  )(params.uramAddrBits - 1, 0)
  io.uramReq.bits.channelStride := sendInput.cmd.uramChannelStride
  io.uramReq.bits.mask := Mux(
    sendInput.cmd.op === VecLSUOp.uramScalarLoad ||
      sendInput.cmd.op === VecLSUOp.uramScalarStore,
    3.U(params.lsuBeatLaneWidth.W),
    Mux(sendInput.cmd.op === VecLSUOp.uramBroadcast,
      1.U(params.lsuBeatLaneWidth.W),
      beatMask(sendInput.cmd.mask, sendBeat, params.lsuBeatLaneWidth))
  )
  io.uramReq.bits.data :=
    beatData(sendVrs1, sendBeat, params.lsuBeatLaneWidth)
  when(sendInput.cmd.op === VecLSUOp.uramScalarStore) {
    io.uramReq.bits.data := 0.U.asTypeOf(io.uramReq.bits.data)
    io.uramReq.bits.data(0) := sendInput.cmd.scalar(31, 0)
    io.uramReq.bits.data(1) := sendInput.cmd.scalar(63, 32)
  }
  io.uramReq.bits.uramRange := sendInput.cmd.uramRange

  io.sparseReq.valid := sendPending && sendSparse
  io.sparseReq.bits.id := sparseBeatId(sendInput.cmd, sendBeat)
  io.sparseReq.bits.baseAddress :=
    sendInput.cmd.base(params.sparsememAddrBits - 1, 0)
  io.sparseReq.bits.op := sparseMemOp(sendInput.cmd.op)
  io.sparseReq.bits.atomicOp := sparseMemAtomicOp(sendInput.cmd.op)
  private val sparseMask = Mux(
    sendInput.cmd.op === VecLSUOp.sparseScalarLoad ||
      sendInput.cmd.op === VecLSUOp.sparseScalarStore,
    3.U(params.sparseLaneWidth.W),
    Mux(sendInput.cmd.op === VecLSUOp.sparseBroadcast,
      1.U(params.sparseLaneWidth.W),
      beatMask(sendInput.cmd.mask, sendBeat, params.sparseLaneWidth))
  )
  private val sparseData = WireDefault(
    beatData(sendVrs1, sendBeat, params.sparseLaneWidth))
  when(sendInput.cmd.op === VecLSUOp.sparseScalarStore) {
    sparseData := 0.U.asTypeOf(sparseData)
    sparseData(0) := sendInput.cmd.scalar(31, 0)
    sparseData(1) := sendInput.cmd.scalar(63, 32)
  }

  private val sparseOffsets =
    beatData(sendVrs2, sendBeat, params.sparseLaneWidth)
  for (lane <- 0 until params.sparseLaneWidth) {
    val linearLane = sendBeat * params.sparseLaneWidth.U + lane.U
    val linearOffset = linearLane * params.sparseWordBytes.U
    io.sparseReq.bits.lanes(lane).valid := sparseMask(lane)
    io.sparseReq.bits.lanes(lane).bits.data := sparseData(lane)
    io.sparseReq.bits.lanes(lane).bits.offset := Mux(
      sendInput.cmd.op === VecLSUOp.sparseBroadcast,
      0.U,
      Mux(
        sendInput.cmd.op === VecLSUOp.sparseScalarLoad ||
          sendInput.cmd.op === VecLSUOp.sparseScalarStore ||
          sendInput.cmd.op === VecLSUOp.sparseLinearLoad ||
          sendInput.cmd.op === VecLSUOp.sparseLinearStore,
        linearOffset.pad(params.sparsememAddrBits),
        sparseOffsets(lane)(params.sparsememAddrBits - 1, 0)
      )
    )
  }

  private val backendRequestFire = io.uramReq.fire || io.sparseReq.fire
  private val sendFinishes = sendPending && backendRequestFire && sendLastBeat
  when(backendRequestFire && !sendLastBeat) {
    sendBeat := sendBeat + 1.U
  }
  when(sendFinishes) {
    sendBeat := 0.U
    sendPtr := sendPtr + 1.U
  }

  // Response path: only the backend named by the ordered response head advances.
  private val responsePending = pendingResponseCount =/= 0.U
  private val responseInput = contextInput(responsePtr)
  private val responseUram = isUram(responseInput.cmd.op)
  private val responseSparse = isSparse(responseInput.cmd.op)
  private val responseLastBeat = isSingleBeat(responseInput.cmd.op) || Mux(
    responseUram,
    responseBeat === (params.lsuBeatCount - 1).U,
    responseBeat === (params.sparseBeatCount - 1).U
  )

  io.uramResp.ready := responsePending && responseUram
  io.sparseResp.ready := responsePending && responseSparse
  private val backendResponseFire = io.uramResp.fire || io.sparseResp.fire
  private val responseFinishes = responsePending &&
    backendResponseFire && responseLastBeat

  when(io.uramResp.fire) {
    assert(io.uramResp.bits.id === 0.U, "URAM response ID must remain ordered")
    for (beat <- 0 until params.lsuBeatCount) {
      when(responseBeat === beat.U) {
        for (laneInBeat <- 0 until params.lsuBeatLaneWidth) {
          val lane = beat * params.lsuBeatLaneWidth + laneInBeat
          contextRespData(responsePtr)(lane) := io.uramResp.bits.data(laneInBeat)
        }
      }
    }
  }
  when(io.sparseResp.fire) {
    assert(io.sparseResp.bits.id ===
      sparseBeatId(responseInput.cmd, responseBeat),
      "SparseMem response ID does not match the ordered response head")
    for (beat <- 0 until params.sparseBeatCount) {
      when(responseBeat === beat.U) {
        for (laneInBeat <- 0 until params.sparseLaneWidth) {
          val lane = beat * params.sparseLaneWidth + laneInBeat
          contextRespData(responsePtr)(lane) :=
            io.sparseResp.bits.data(laneInBeat)
        }
      }
    }
  }

  when(backendResponseFire && !responseLastBeat) {
    responseBeat := responseBeat + 1.U
  }
  when(responseFinishes) {
    contextComplete(responsePtr) := true.B
    responseBeat := 0.U
    responsePtr := responsePtr + 1.U
  }

  // Retirement is shared by every backend and remains strictly in command order.
  private val retireValid = contextCount =/= 0.U && contextComplete(retirePtr)
  private val retireInput = contextInput(retirePtr)
  private val retireCmd = retireInput.cmd
  private val retireFallback = flattenRf(retireInput, second = false)
  private val retireWritesVector = writesVector(retireCmd.op)
  private val retireWritesScalar = writesScalar(retireCmd.op)
  private val retireIsBroadcast = isBroadcast(retireCmd.op)
  private val retireScalar =
    Cat(contextRespData(retirePtr)(1), contextRespData(retirePtr)(0))

  private val rfWriteDone = RegInit(
    VecInit(Seq.fill(params.maxVecSubCore)(false.B)))
  io.rfWriteInfo.valid := retireValid && retireWritesVector
  io.rfWriteInfo.bits.threadId := retireCmd.threadId
  io.rfWriteInfo.bits.variableId := retireCmd.variableId
  io.rfWriteInfo.bits.addr := retireCmd.rfWriteAddr

  for (subCore <- 0 until params.maxVecSubCore) {
    io.rfWriteReq(subCore).valid :=
      retireValid && retireWritesVector && !rfWriteDone(subCore)
    io.rfWriteReq(subCore).bits.addr := retireCmd.rfWriteAddr
    for (laneInSubCore <- 0 until params.subRegLaneWidth) {
      val lane = subCore * params.subRegLaneWidth + laneInSubCore
      val memoryData = Mux(
        retireCmd.op === VecLSUOp.uramLoad && !retireCmd.mask(lane),
        retireFallback(lane),
        contextRespData(retirePtr)(lane)
      )
      val broadcastData = Mux(
        retireCmd.mask(lane), retireScalar(31, 0), retireFallback(lane))
      io.rfWriteReq(subCore).bits.data(laneInSubCore) :=
        Mux(retireIsBroadcast, broadcastData, memoryData)
    }
  }

  io.scalarWriteReq.valid := retireValid && retireWritesScalar
  io.scalarWriteReq.bits.threadId := retireCmd.threadId
  io.scalarWriteReq.bits.addr := retireCmd.scalarWriteAddr
  io.scalarWriteReq.bits.data := retireScalar

  private val rfFireMask = VecInit.tabulate(params.maxVecSubCore) { subCore =>
    io.rfWriteReq(subCore).fire
  }.asUInt
  private val nextRfWriteDone = rfWriteDone.asUInt | rfFireMask
  private val writebackFinishes = retireValid && Mux(
    retireWritesScalar,
    io.scalarWriteReq.fire,
    retireWritesVector && nextRfWriteDone.andR
  )
  private val storeFinishes = retireValid && completesAsStore(retireCmd.op)
  private val contextRetires = writebackFinishes || storeFinishes

  when(contextRetires) {
    contextComplete(retirePtr) := false.B
    retirePtr := retirePtr + 1.U
    rfWriteDone := VecInit(Seq.fill(params.maxVecSubCore)(false.B))
  }.elsewhen(retireValid && retireWritesVector) {
    rfWriteDone := VecInit(nextRfWriteDone.asBools)
  }

  private val issueRespValid = RegInit(false.B)
  private val issueRespBits = RegInit(0.U.asTypeOf(new VecGroupIssueResp(params)))
  io.issueResp.valid := issueRespValid
  io.issueResp.bits := issueRespBits
  issueRespValid := false.B
  when(contextRetires) {
    issueRespValid := true.B
    issueRespBits.threadId := retireCmd.threadId
    issueRespBits.variableId := retireCmd.variableId
    issueRespBits.isStore := completesAsStore(retireCmd.op)
  }

  when(cmdAccept =/= contextRetires) {
    contextCount := Mux(cmdAccept, contextCount + 1.U, contextCount - 1.U)
  }
  when(cmdAccept =/= sendFinishes) {
    unsentCount := Mux(cmdAccept, unsentCount + 1.U, unsentCount - 1.U)
  }
  when(cmdAccept =/= responseFinishes) {
    pendingResponseCount := Mux(
      cmdAccept, pendingResponseCount + 1.U, pendingResponseCount - 1.U)
  }

  assert(unsentCount <= contextCount,
    "VecLSU has more unsent commands than allocated contexts")
  assert(pendingResponseCount <= contextCount,
    "VecLSU has more pending responses than allocated contexts")
}
