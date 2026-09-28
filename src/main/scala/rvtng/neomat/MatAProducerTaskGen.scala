package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

class MatAProducerTaskGen(matParams: MatTaskConfig) extends Module {
  private val cW = matParams.cM
  private val wBlock = matParams.sM * cW
  private val baseCiStep = matParams.cK
  private val baseCiBlock = matParams.sK * baseCiStep
  private val coordWidth = matParams.MNKWidth * 2
  private val setupCycles = math.max(matParams.tcsr.convCtrlWidth, cW)
  private val setupCountWidth = math.max(1, log2Ceil(setupCycles))

  private def lowAddr(value: UInt): UInt =
    value.pad(matParams.addrWidth)(matParams.addrWidth - 1, 0)

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new MatAProducerTaskGenCmd(matParams)))
    val cmdOut = Decoupled(new DPALoadCmd(matParams, matParams.log2CountATile))
    val ackIn = Input(Bool())
    val ackOut = Decoupled(new MatProducerAck(matParams, matParams.log2CountATile))
    val releaseIn = Input(Bool())
  })

  val valid = RegInit(false.B)
  val setupActive = RegInit(false.B)
  val finish = Wire(Bool())
  io.cmdIn.ready := (!valid && !setupActive) || finish
  val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)
  val operandType = NeoMatDataType.aType(cmd.dataType)
  val wideK = NeoMatDataType.is4BitClass(operandType)
  val doublePayloadBytes = wideK || NeoMatDataType.needsDoubleStorageRead(operandType)
  val usesScale = NeoMatDataType.usesMX(operandType)

  // Four task-static products share one bit-serial setup phase.  This keeps
  // generic multipliers out of the functional datapath while preserving one
  // leaf command per cycle once the task starts.
  val setupCount = Reg(UInt(setupCountWidth.W))
  val strideHBits = Reg(UInt(matParams.tcsr.convCtrlWidth.W))
  val strideWBits = Reg(UInt(matParams.tcsr.convCtrlWidth.W))
  val padUBits = Reg(UInt(matParams.tcsr.convCtrlWidth.W))
  val padLBits = Reg(UInt(matParams.tcsr.convCtrlWidth.W))
  val hiTerm = Reg(UInt(matParams.addrWidth.W))
  val wiTerm = Reg(UInt(matParams.addrWidth.W))
  val hStep = Reg(UInt(matParams.addrWidth.W))
  val wStep = Reg(UInt(matParams.addrWidth.W))
  val padHBytes = Reg(UInt(matParams.addrWidth.W))
  val padWBytes = Reg(UInt(matParams.addrWidth.W))

  val laneCoordOffsets = Reg(Vec(cW, UInt(coordWidth.W)))
  val laneCoord = Reg(UInt(coordWidth.W))

  val nextHStep = lowAddr(hStep +& Mux(strideHBits(0), hiTerm, 0.U))
  val nextWStep = lowAddr(wStep +& Mux(strideWBits(0), wiTerm, 0.U))
  val nextPadHBytes = lowAddr(padHBytes +& Mux(padUBits(0), hiTerm, 0.U))
  val nextPadWBytes = lowAddr(padWBytes +& Mux(padLBits(0), wiTerm, 0.U))
  val lastSetup = setupCount === (setupCycles - 1).U
  val loopStart = setupActive && lastSetup

  when(io.cmdIn.fire) {
    valid := false.B
    setupActive := true.B
    setupCount := 0.U
    strideHBits := io.cmdIn.bits.strideH
    strideWBits := io.cmdIn.bits.strideW
    padUBits := io.cmdIn.bits.padU
    padLBits := io.cmdIn.bits.padL
    hiTerm := io.cmdIn.bits.hiStride
    wiTerm := io.cmdIn.bits.wiStride
    hStep := 0.U
    wStep := 0.U
    padHBytes := 0.U
    padWBytes := 0.U
    laneCoord := 0.U

    assert(io.cmdIn.bits.strideDilationH ===
      lowAddr(io.cmdIn.bits.dilationH * io.cmdIn.bits.hiStride),
      "StrideDilationH must equal dilationH * hiStride")
    assert(io.cmdIn.bits.strideDilationW ===
      lowAddr(io.cmdIn.bits.dilationW * io.cmdIn.bits.wiStride),
      "StrideDilationW must equal dilationW * wiStride")
  }.elsewhen(setupActive) {
    hStep := nextHStep
    wStep := nextWStep
    padHBytes := nextPadHBytes
    padWBytes := nextPadWBytes
    strideHBits := strideHBits >> 1
    strideWBits := strideWBits >> 1
    padUBits := padUBits >> 1
    padLBits := padLBits >> 1
    hiTerm := lowAddr(hiTerm << 1)
    wiTerm := lowAddr(wiTerm << 1)

    when(setupCount < cW.U) {
      if (cW == 1) {
        laneCoordOffsets(0) := laneCoord
      } else {
        laneCoordOffsets(setupCount(log2Ceil(cW) - 1, 0)) := laneCoord
      }
      laneCoord := laneCoord + cmd.strideW
    }

    when(lastSetup) {
      setupActive := false.B
      valid := true.B
    }.otherwise {
      setupCount := setupCount + 1.U
    }
  }.elsewhen(finish) {
    valid := false.B
  }

  val trFreeCount = RegInit((1 << matParams.log2CountATile).U)
  val trRdyCount = RegInit(0.U((matParams.log2CountATile + 1).W))
  val trAllocHead = RegInit(0.U(matParams.log2CountATile.W))
  val trAckHead = RegInit(0.U(matParams.log2CountATile.W))

  when(io.cmdOut.fire) {
    trAllocHead := trAllocHead + 1.U
  }
  when(io.ackOut.fire) {
    trAckHead := trAckHead + 1.U
  }
  trFreeCount := trFreeCount + io.releaseIn.asUInt - io.cmdOut.fire.asUInt
  trRdyCount := trRdyCount + io.ackIn.asUInt - io.ackOut.fire.asUInt

  io.cmdOut.valid := valid && trFreeCount =/= 0.U
  io.cmdOut.bits.regId := trAllocHead
  io.ackOut.valid := trRdyCount =/= 0.U
  io.ackOut.bits.regId := trAckHead

  val ciStepAddr = Mux(doublePayloadBytes,
    (baseCiStep * 2).U(matParams.addrWidth.W),
    baseCiStep.U(matParams.addrWidth.W))
  val ciTileAddr = Mux(doublePayloadBytes,
    (baseCiBlock * 2).U(matParams.addrWidth.W),
    baseCiBlock.U(matParams.addrWidth.W))
  val mxfp8CiTileBlockAdvanceBytes = if (matParams.sK >= 4)
    lowAddr(cmd.scaleBlockStride << log2Ceil(matParams.sK / 4))
  else lowAddr(cmd.scaleBlockStride)
  val ciTileBlockAdvanceBytes = Mux(wideK,
    lowAddr(cmd.scaleBlockStride << matParams.log2SK),
    mxfp8CiTileBlockAdvanceBytes)
  val payloadSubWStep = lowAddr(wStep << matParams.log2CM)
  val payloadWTileStep = lowAddr(wStep << (matParams.log2SM + matParams.log2CM))
  val subWCoordStep =
    (cmd.strideW.pad(coordWidth) << matParams.log2CM)(coordWidth - 1, 0)
  val wTileCoordStep =
    (cmd.strideW.pad(coordWidth) << (matParams.log2SM + matParams.log2CM))(coordWidth - 1, 0)

  val payloadOrigin = lowAddr(cmd.addr - nextPadHBytes - nextPadWBytes)
  val zeroAddr = 0.U(matParams.addrWidth.W)
  val zeroCoord = 0.U(coordWidth.W)
  val subCiScaleStep = Wire(UInt(matParams.addrWidth.W))

  // Inner -> outer: subW, subCi, wTile, ciTile, h, s, r.
  val subWDim = 0
  val subCiDim = 1
  val wTileDim = 2
  val ciTileDim = 3
  val numDims = 7
  val bounds = MatLoopBounds(matParams, wideK, cmd.taskCi, 1.U, cmd.taskWo)

  val loop = MatLoopGenerator(
    start = loopStart,
    advance = io.cmdOut.fire,
    numDims = numDims,
    counterWidth = matParams.MNKWidth,
    inits = Seq(
      payloadOrigin,
      cmd.addr,
      zeroCoord,
      zeroCoord,
      cmd.scaleBaseAddr
    ),
    strides = Seq(
      Seq(payloadSubWStep, zeroAddr, zeroCoord, subWCoordStep,
        matParams.aScale.ownerBytes.U(matParams.addrWidth.W)),
      Seq(ciStepAddr, ciStepAddr, zeroCoord, zeroCoord, subCiScaleStep),
      Seq(payloadWTileStep, zeroAddr, zeroCoord, wTileCoordStep,
        (matParams.sM * matParams.aScale.ownerBytes).U(matParams.addrWidth.W)),
      Seq(ciTileAddr, ciTileAddr, zeroCoord, zeroCoord, ciTileBlockAdvanceBytes),
      Seq(hStep, zeroAddr, cmd.strideH.pad(coordWidth), zeroCoord, zeroAddr),
      Seq(cmd.strideDilationW, zeroAddr, zeroCoord,
        cmd.dilationW.pad(coordWidth), zeroAddr),
      Seq(cmd.strideDilationH, zeroAddr,
        cmd.dilationH.pad(coordWidth), zeroCoord, zeroAddr)
    )
  ) { counters =>
    Seq(
      bounds.subWLast(counters(wTileDim)),
      bounds.subCiLast(counters(ciTileDim)),
      bounds.wTileLast,
      bounds.ciTileLast,
      cmd.taskHo - 1.U,
      cmd.taskWk - 1.U,
      cmd.taskHk - 1.U
    )
  }
  val payloadAddr = loop.iterators(0)
  val safePayloadAddr = loop.iterators(1)
  val hiBase = loop.iterators(2)
  val wiBase = loop.iterators(3)
  val packedScaleAddr = loop.iterators(4)

  val padUWide = cmd.padU.pad(coordWidth)
  val padLWide = cmd.padL.pad(coordWidth)
  val taskHiWide = cmd.taskHi.pad(coordWidth)
  val taskWiWide = cmd.taskWi.pad(coordWidth)
  val hiGePad = hiBase >= padUWide
  val hiOffset = Mux(hiGePad, hiBase - padUWide, 0.U(coordWidth.W))
  val hiValid = hiGePad && hiOffset < taskHiWide

  val laneWiBase = Wire(Vec(cW, UInt(coordWidth.W)))
  val wiValidVec = Wire(Vec(cW, Bool()))
  for (lane <- 0 until cW) {
    laneWiBase(lane) := wiBase + laneCoordOffsets(lane)
    val laneGePad = laneWiBase(lane) >= padLWide
    val laneWi = Mux(laneGePad,
      laneWiBase(lane) - padLWide,
      0.U(coordWidth.W))
    wiValidVec(lane) := hiValid && laneGePad && laneWi < taskWiWide
  }
  val wiValidMask = wiValidVec.asUInt

  val subWIdx = loop.counters(subWDim)
  val subCi = bounds.subCiValue(loop.counters(subCiDim))
  val ciTile = bounds.ciTileValue(loop.counters(ciTileDim))
  val curCiIndex = ciTile + subCi
  val scaleCiGroup = curCiIndex >> matParams.log2CK
  val scaleGroup = scaleCiGroup(1, 0)
  val scaleOwner = (subWIdx << matParams.log2SK) +
    (subCi >> (matParams.log2CK + 2))
  subCiScaleStep := Mux(wideK || scaleGroup === 3.U,
    cmd.scaleBlockStride,
    zeroAddr)

  finish := valid && io.cmdOut.fire && loop.last

  io.cmdOut.bits.dataType := cmd.dataType
  io.cmdOut.bits.wideK := wideK
  io.cmdOut.bits.addr := Mux(wiValidMask.orR, payloadAddr, safePayloadAddr)
  io.cmdOut.bits.stride := wStep
  io.cmdOut.bits.swizzle := cmd.swizzle
  io.cmdOut.bits.uramRange := cmd.uramRange
  io.cmdOut.bits.zeroPad.hiValid := hiValid
  io.cmdOut.bits.zeroPad.wiValidMask := wiValidMask
  io.cmdOut.bits.scale.ownerAddr := Mux(usesScale, packedScaleAddr, 0.U)
  io.cmdOut.bits.scale.ownerId := Mux(usesScale, scaleOwner, 0.U)
  io.cmdOut.bits.scale.groupSel := Mux(usesScale && !wideK, scaleGroup, 0.U)
  io.cmdOut.bits.scale.ownerLast := usesScale &&
    (wideK || scaleGroup === 3.U ||
      (loop.lasts(ciTileDim) && loop.lasts(subCiDim)))
}

object MatAProducerTaskGen extends App {
  ChiselStage.emitSystemVerilog(
    new MatAProducerTaskGen(MatParams(
      sM = 2, sN = 2, sK = 16
    )),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/MatAProducerTaskGen"
    )
  )
}
