package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

class MatScaleRegisters(
  params: MatParams,
  log2CountXTile: Int,
  lanes: Int,
  isA: Boolean = true
) extends Module {
  require(lanes > 0)
  require(lanes == (if (isA) params.cM else params.cN),
    "MatScaleRegisters lanes must match the operand row width.")
  require(params.sK <= params.channelWidth,
    "Static scale prefetch expects one K scale window to fit in at most two URAM beats.")
  private val log2ChannelBytes = log2Ceil(params.channelWidth)
  private val log2BusChannel = log2Ceil(params.busChannel)
  private val offsetWidth = math.max(1, log2ChannelBytes)
  private val slotCount = 1 << log2CountXTile
  private val rowCount = if (isA) params.sM * params.cM else params.sN * params.cN
  private val rowStepWidth = math.max(1, log2Ceil(rowCount + params.busChannel + 1))
  private val rowIndexWidth = math.max(1, log2Ceil(rowCount))
  private val scaleCountWidth = math.max(1, log2Ceil(slotCount + 2))
  private val inflightWidth = math.max(1, log2Ceil(rowCount * 2 + 2))
  private val maxRequestCount = rowCount * 2
  private val log2ScaleTransactionCount = math.max(1, log2Ceil(maxRequestCount))
  private val laneOffsetWidth = math.max(1, log2Ceil(lanes))
  private val writeCountWidth = math.max(1, log2Ceil(rowCount * params.sK + params.busChannel * params.sK + 1))
  require((1 << log2ChannelBytes) == params.channelWidth,
    "MatScaleRegisters static prefetch requires power-of-two channelWidth.")
  require((1 << log2BusChannel) == params.busChannel,
    "MatScaleRegisters static prefetch requires power-of-two busChannel.")
  require((1 << laneOffsetWidth) == lanes,
    "MatScaleRegisters static row mapping requires power-of-two lanes.")

  private def byteOffset(addr: UInt): UInt = {
    if (log2ChannelBytes == 0) {
      0.U(offsetWidth.W)
    } else {
      addr(log2ChannelBytes - 1, 0)
    }
  }

  private def alignDown(addr: UInt): UInt = {
    if (log2ChannelBytes == 0) {
      addr
    } else {
      Cat(addr(params.addrWidth - 1, log2ChannelBytes), 0.U(log2ChannelBytes.W))
    }
  }

  private def scaleFromByte(byte: UInt): SInt = {
    Cat(0.U(1.W), byte).asSInt - 127.S(9.W)
  }

  private def lowerRows(mask: UInt): UInt = {
    if (rowCount == mask.getWidth) {
      mask
    } else {
      mask(rowCount - 1, 0)
    }
  }

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new DPALoadCmd(params, log2CountXTile)))
    val busReq = Decoupled(new MatInnerTileReadReq(params, log2CountXTile, log2ScaleTransactionCount))
    val busResp = Input(Vec(params.busChannel,
      new MatInnerTileChannelReadResp(params, log2CountXTile, log2ScaleTransactionCount)))

    val re = Input(Bool())
    val regId = Input(UInt(log2CountXTile.W))
    val data = Output(Vec(lanes, SInt(9.W)))
    val flush = Input(Bool())
    val release = Input(Bool())
    val localAck = Output(Bool())
    val idle = Output(Bool())
  })

  val identityScaleRaw = 127.U(8.W)
  val rawStorage = RegInit(VecInit(Seq.fill(slotCount)(
    VecInit(Seq.fill(lanes)(identityScaleRaw)))))
  val readRaw = RegInit(VecInit(Seq.fill(lanes)(0.U(8.W))))
  when(io.re) {
    readRaw := rawStorage(io.regId)
  }
  io.data := VecInit(readRaw.map(scaleFromByte))

  val windowActive = RegInit(false.B)
  val windowClosed = RegInit(false.B)
  val windowReady = RegInit(false.B)
  val requestsDone = RegInit(false.B)
  val prefetchActive = RegInit(false.B)
  val batchMode = RegInit(false.B)
  val descBaseAddr = RegInit(0.U(params.addrWidth.W))
  val descRowStride = RegInit(0.U(params.addrWidth.W))
  val descDataType = RegInit(NeoMatDataType.bf16)
  val descActiveRows = RegInit(0.U(rowStepWidth.W))
  val descActiveKGroups = RegInit(0.U(math.max(1, log2Ceil(params.sK + 1)).W))
  val descRowValidMask = RegInit(0.U(rowCount.W))

  val reqRow = RegInit(0.U(rowStepWidth.W))
  val reqRowAddr = RegInit(0.U(params.addrWidth.W))
  val reqKBeat = RegInit(false.B)
  val inflight = RegInit(0.U(inflightWidth.W))
  val draining = RegInit(false.B)
  val drainCount = RegInit(0.U(inflightWidth.W))

  val acceptedCount = RegInit(0.U(scaleCountWidth.W))
  val releaseCount = RegInit(0.U(scaleCountWidth.W))
  val pendingAckCount = RegInit(0.U(scaleCountWidth.W))
  val expectedWriteCount = RegInit(0.U(writeCountWidth.W))
  val writtenWriteCount = RegInit(0.U(writeCountWidth.W))

  val cmdStartsWindow = io.cmdIn.bits.scale.enable &&
    io.cmdIn.bits.scale.windowStart &&
    io.cmdIn.bits.scale.rowValidMask.orR &&
    io.cmdIn.bits.scale.activeKGroups =/= 0.U
  val canStartWindow = !windowActive && !draining
  val canAcceptScaleCmd = Mux(cmdStartsWindow, canStartWindow, windowActive || !io.cmdIn.bits.scale.enable)
  io.cmdIn.ready := !io.cmdIn.bits.scale.enable || canAcceptScaleCmd

  val rowStep = Mux(batchMode, params.busChannel.U(rowStepWidth.W), 1.U(rowStepWidth.W))
  val batchRowAddrStep = (descRowStride << log2BusChannel)(params.addrWidth - 1, 0)
  val rowAddrStep = Mux(batchMode, batchRowAddrStep, descRowStride)
  val curRowAddr = reqRowAddr
  val curOffset = byteOffset(curRowAddr)
  val curNeedsSecondBeat = (curOffset +& descActiveKGroups) > params.channelWidth.U
  val stayOnRowForSecondBeat = !reqKBeat && curNeedsSecondBeat
  val curLastRequest = !stayOnRowForSecondBeat && (reqRow + rowStep >= descActiveRows)

  val curPortValid = Wire(Vec(params.busChannel, Bool()))
  for (c <- 0 until params.busChannel) {
    val row = reqRow + Mux(batchMode, c.U(rowStepWidth.W), 0.U(rowStepWidth.W))
    val rowMaskIdx = row(rowIndexWidth - 1, 0)
    val inRange = row < descActiveRows && row < rowCount.U
    curPortValid(c) := inRange && descRowValidMask(rowMaskIdx) && (batchMode || c.U === 0.U)
  }
  val curPortMask = curPortValid.asUInt
  val curHasPorts = curPortMask.orR

  io.busReq.valid := prefetchActive && curHasPorts && !io.flush
  io.busReq.bits.regId := 0.U
  val reqPosition = Wire(UInt(log2ScaleTransactionCount.W))
  if (log2ScaleTransactionCount == 1) {
    reqPosition := reqKBeat
  } else {
    reqPosition := Cat(reqRow(log2ScaleTransactionCount - 2, 0), reqKBeat)
  }
  io.busReq.bits.position := reqPosition
  io.busReq.bits.addr := alignDown(curRowAddr) + Mux(reqKBeat,
    params.channelWidth.U(params.addrWidth.W), 0.U(params.addrWidth.W))
  io.busReq.bits.stride := Mux(batchMode, descRowStride, 0.U)
  io.busReq.bits.swizzle := 0.U
  io.busReq.bits.portMask := curPortMask
  io.busReq.bits.byteMode := false.B
  io.busReq.bits.dataType := descDataType
  io.busReq.bits.wideK := false.B
  io.busReq.bits.zeroPad.hiValid := true.B
  io.busReq.bits.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))
  io.busReq.bits.last := curLastRequest

  val skipEmptyRequest = prefetchActive && !curHasPorts && !io.flush
  val advanceRequest = io.busReq.fire || skipEmptyRequest
  when(advanceRequest) {
    when(stayOnRowForSecondBeat) {
      reqKBeat := true.B
    }.otherwise {
      reqKBeat := false.B
      reqRow := reqRow + rowStep
      reqRowAddr := reqRowAddr + rowAddrStep
    }
    when(curLastRequest) {
      prefetchActive := false.B
      requestsDone := true.B
    }
  }

  val respBeatValid = VecInit(io.busResp.map(_.valid)).asUInt.orR
  val respAccepted = respBeatValid && !draining && !io.flush && inflight =/= 0.U
  val inflightDelta = inflight + io.busReq.fire.asUInt - respAccepted.asUInt
  when(!io.flush && (io.busReq.fire || respAccepted)) {
    inflight := inflightDelta
  }

  val drainRespAccepted = draining && respBeatValid && drainCount =/= 0.U
  val drainCountAfterResp = drainCount - drainRespAccepted.asUInt
  when(!io.flush && drainRespAccepted) {
    drainCount := drainCountAfterResp
    when(drainCountAfterResp === 0.U) {
      draining := false.B
    }
  }

  val rowOffsetStride = byteOffset(descRowStride)
  val rowOffsets = (0 until rowCount).scanLeft(byteOffset(descBaseAddr)) { case (prev, _) =>
    val nextOffset = prev +& rowOffsetStride
    nextOffset(offsetWidth - 1, 0)
  }.take(rowCount)
  val rowOffsetVec = VecInit(rowOffsets)

  val writeHits = Wire(Vec(params.busChannel * params.sK, Bool()))
  for (c <- 0 until params.busChannel) {
    val resp = io.busResp(c)
    val respKBeat = resp.position(0)
    val respRow = resp.position >> 1
    val row = respRow + Mux(batchMode, c.U(rowStepWidth.W), 0.U(rowStepWidth.W))
    val rowMaskIdx = row(rowIndexWidth - 1, 0)
    val rowInRange = row < descActiveRows && row < rowCount.U
    val rowValid = rowInRange && descRowValidMask(rowMaskIdx)
    val rowOffset = rowOffsetVec(rowMaskIdx)
    val secondBeatFirstK = params.channelWidth.U - rowOffset
    val rowSub = row >> laneOffsetWidth
    val lane = row(laneOffsetWidth - 1, 0)
    for (k <- 0 until params.sK) {
      val kValue = k.U(math.max(1, log2Ceil(params.sK + 1)).W)
      val inActiveK = kValue < descActiveKGroups
      val inFirstBeat = !respKBeat && rowOffset + kValue < params.channelWidth.U
      val inSecondBeat = respKBeat && kValue >= secondBeatFirstK
      val byteIndexWide = Mux(respKBeat, kValue - secondBeatFirstK, rowOffset + kValue)
      val byteIndex = byteIndexWide(offsetWidth - 1, 0)
      val slot = Wire(UInt(log2CountXTile.W))
      if (isA) {
        slot := (k.U(log2CountXTile.W) << params.log2SM) | rowSub.pad(log2CountXTile)
      } else {
        slot := (rowSub.pad(log2CountXTile) << params.log2SK) | k.U(log2CountXTile.W)
      }
      val writeHit = resp.valid && !io.flush && !draining && windowActive && rowValid &&
        inActiveK && (inFirstBeat || inSecondBeat)
      writeHits(c * params.sK + k) := writeHit
      when(writeHit) {
        rawStorage(slot)(lane) := resp.data(byteIndex)
      }
    }
  }
  val writeInc = PopCount(writeHits)
  when(!io.flush && writeInc =/= 0.U) {
    writtenWriteCount := writtenWriteCount + writeInc
  }
  val windowDataReady = writtenWriteCount >= expectedWriteCount

  when(!io.flush && !windowReady && windowActive && requestsDone && inflight === 0.U &&
    !prefetchActive && windowDataReady) {
    windowReady := true.B
  }

  val ackFire = windowReady && pendingAckCount =/= 0.U
  io.localAck := ackFire
  io.idle := !windowActive && !prefetchActive && !draining &&
    inflight === 0.U && pendingAckCount === 0.U

  val startWindow = io.cmdIn.fire && cmdStartsWindow
  val acceptScaleCmd = io.cmdIn.fire && io.cmdIn.bits.scale.enable
  val closeWindow = io.cmdIn.fire && io.cmdIn.bits.scale.windowLast
  val releaseFire = io.release && windowActive
  val pendingAckNext = pendingAckCount + acceptScaleCmd.asUInt - ackFire.asUInt
  val acceptedNext = acceptedCount + acceptScaleCmd.asUInt
  val releaseNext = releaseCount + releaseFire.asUInt
  val startExpectedRows = PopCount(lowerRows(io.cmdIn.bits.scale.rowValidMask))
  val startExpectedWrites = startExpectedRows * io.cmdIn.bits.scale.activeKGroups
  val windowCanRetire = windowClosed &&
    pendingAckNext === 0.U &&
    releaseNext >= acceptedNext &&
    !prefetchActive &&
    requestsDone &&
    inflight === 0.U

  when(startWindow) {
    for (slot <- 0 until slotCount) {
      for (lane <- 0 until lanes) {
        rawStorage(slot)(lane) := identityScaleRaw
      }
    }
    windowActive := true.B
    windowClosed := false.B
    windowReady := false.B
    requestsDone := false.B
    prefetchActive := true.B
    descBaseAddr := io.cmdIn.bits.scale.windowBaseAddr
    descRowStride := io.cmdIn.bits.scale.rowStride
    descDataType := io.cmdIn.bits.dataType
    descActiveRows := io.cmdIn.bits.scale.activeRows
    descActiveKGroups := io.cmdIn.bits.scale.activeKGroups
    descRowValidMask := lowerRows(io.cmdIn.bits.scale.rowValidMask)
    batchMode := byteOffset(io.cmdIn.bits.scale.rowStride) === 0.U
    reqRow := 0.U
    reqRowAddr := io.cmdIn.bits.scale.windowBaseAddr
    reqKBeat := false.B
    acceptedCount := 1.U
    releaseCount := 0.U
    pendingAckCount := 1.U
    inflight := 0.U
    expectedWriteCount := startExpectedWrites.pad(writeCountWidth)(writeCountWidth - 1, 0)
    writtenWriteCount := 0.U
  }

  when(closeWindow) {
    windowClosed := true.B
  }
  when(!startWindow && (acceptScaleCmd || ackFire)) {
    pendingAckCount := pendingAckNext
  }
  when(!startWindow && acceptScaleCmd) {
    acceptedCount := acceptedNext
  }
  when(releaseFire) {
    releaseCount := releaseNext
  }
  when(windowCanRetire) {
    windowActive := false.B
    windowClosed := false.B
    windowReady := false.B
    requestsDone := false.B
  }

  when(io.flush) {
    val activeDrainRemaining = Mux(respBeatValid && inflight =/= 0.U, inflight - 1.U, inflight)
    val currentDrainRemaining = drainCountAfterResp
    val flushDrainRemaining = Mux(draining, currentDrainRemaining, activeDrainRemaining)
    windowActive := false.B
    windowClosed := false.B
    windowReady := false.B
    requestsDone := false.B
    prefetchActive := false.B
    acceptedCount := 0.U
    releaseCount := 0.U
    pendingAckCount := 0.U
    expectedWriteCount := 0.U
    writtenWriteCount := 0.U
    draining := flushDrainRemaining =/= 0.U
    drainCount := flushDrainRemaining
    inflight := 0.U
  }
}

object MatScaleRegisters extends App {
  ChiselStage.emitSystemVerilog(
    new MatScaleRegisters(MatParams(
      sM = 2, sN = 2, sK = 16
    ), 5, 8, isA = false),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/MatScaleRegisters"
    )
  )
}
