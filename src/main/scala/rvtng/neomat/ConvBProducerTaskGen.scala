package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

class ConvBProducerTaskGen(matParams: MatTaskConfig) extends Module {
  private val baseCiTileStep = matParams.sK * matParams.cK
  private val baseSubCiStep = matParams.cK

  private def lowAddr(value: UInt): UInt =
    value.pad(matParams.addrWidth)(matParams.addrWidth - 1, 0)

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvBProducerTaskGenCmd(matParams)))
    val cmdOut = Decoupled(new DPALoadCmd(matParams, matParams.log2CountBTile))
    val ackIn = Input(Bool())
    val ackOut = Decoupled(new MatProducerAck(matParams, matParams.log2CountBTile))
    val releaseIn = Input(Bool())
  })

  val valid = RegInit(false.B)
  val finish = Wire(Bool())
  io.cmdIn.ready := !valid || finish
  val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)
  val operandType = NeoMatDataType.bType(cmd.dataType)
  val wideK = NeoMatDataType.is4BitClass(operandType)
  val doublePayloadBytes = wideK || NeoMatDataType.needsDoubleStorageRead(operandType)
  val usesScale = NeoMatDataType.usesMX(operandType)

  val trFreeCount = RegInit((1 << matParams.log2CountBTile).U)
  val trRdyCount = RegInit(0.U((matParams.log2CountBTile + 1).W))
  val trAllocHead = RegInit(0.U(matParams.log2CountBTile.W))
  val trAckHead = RegInit(0.U(matParams.log2CountBTile.W))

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

  val ciTileAddrStep = Mux(doublePayloadBytes,
    (baseCiTileStep * 2).U(matParams.addrWidth.W),
    baseCiTileStep.U(matParams.addrWidth.W))
  val subCiAddrStep = Mux(doublePayloadBytes,
    (baseSubCiStep * 2).U(matParams.addrWidth.W),
    baseSubCiStep.U(matParams.addrWidth.W))
  val mxfp8CiTileBlockAdvanceBytes = if (matParams.sK >= 4)
    lowAddr(cmd.scaleBlockStride << log2Ceil(matParams.sK / 4))
  else lowAddr(cmd.scaleBlockStride)
  val ciTileBlockAdvanceBytes = Mux(wideK,
    lowAddr(cmd.scaleBlockStride << matParams.log2SK),
    mxfp8CiTileBlockAdvanceBytes)

  val zeroAddr = 0.U(matParams.addrWidth.W)
  val subCiScaleStep = Wire(UInt(matParams.addrWidth.W))

  // Inner -> outer: subCo, subCi, coTile, wTile, ciTile, h, s, r.
  val subCoDim = 0
  val subCiDim = 1
  val coTileDim = 2
  val wTileDim = 3
  val ciTileDim = 4
  val numDims = 8
  val bounds = ConvLoopBounds(matParams, wideK, cmd.taskCi, cmd.taskCo, cmd.taskWo)

  val loop = ConvLoopGenerator(
    start = io.cmdIn.fire,
    advance = io.cmdOut.fire,
    numDims = numDims,
    counterWidth = matParams.MNKWidth,
    inits = Seq(
      Mux(io.cmdIn.fire, io.cmdIn.bits.addr, cmd.addr),
      Mux(io.cmdIn.fire, io.cmdIn.bits.scaleBaseAddr, cmd.scaleBaseAddr)
    ),
    strides = Seq(
      Seq(
        (cmd.coStride << matParams.log2CN)(matParams.addrWidth - 1, 0),
        matParams.bScale.ownerBytes.U(matParams.addrWidth.W)
      ),
      Seq(
        subCiAddrStep,
        subCiScaleStep
      ),
      Seq(
        (cmd.coStride << (matParams.log2SN + matParams.log2CN))(matParams.addrWidth - 1, 0),
        (matParams.sN * matParams.bScale.ownerBytes).U(matParams.addrWidth.W)
      ),
      Seq(zeroAddr, zeroAddr),
      Seq(ciTileAddrStep, ciTileBlockAdvanceBytes),
      Seq(zeroAddr, zeroAddr),
      Seq(cmd.wkStride, zeroAddr),
      Seq(cmd.hkStride, zeroAddr)
    )
  ) { counters =>
    Seq(
      bounds.subCoLast(counters(coTileDim)),
      bounds.subCiLast(counters(ciTileDim)),
      bounds.coTileLast,
      bounds.wTileLast,
      bounds.ciTileLast,
      cmd.taskHo - 1.U,
      cmd.taskWk - 1.U,
      cmd.taskHk - 1.U
    )
  }

  val subCoIdx = loop.counters(subCoDim)
  val subCi = bounds.subCiValue(loop.counters(subCiDim))
  val ciTile = bounds.ciTileValue(loop.counters(ciTileDim))
  val curCiIndex = ciTile + subCi
  val scaleCiGroup = curCiIndex >> matParams.log2CK
  val scaleGroup = scaleCiGroup(1, 0)
  val scaleOwner = (subCoIdx << matParams.log2SK) +
    (subCi >> (matParams.log2CK + 2))
  subCiScaleStep := Mux(wideK || scaleGroup === 3.U,
    cmd.scaleBlockStride,
    zeroAddr)

  finish := valid && io.cmdOut.fire && loop.last
  when(io.cmdIn.fire) {
    valid := true.B
  }.elsewhen(finish) {
    valid := false.B
  }

  io.cmdOut.bits.dataType := cmd.dataType
  io.cmdOut.bits.wideK := wideK
  io.cmdOut.bits.addr := loop.iterators.head
  io.cmdOut.bits.stride := cmd.coStride
  io.cmdOut.bits.swizzle := cmd.swizzle
  io.cmdOut.bits.uramRange := cmd.uramRange
  io.cmdOut.bits.zeroPad.hiValid := true.B
  io.cmdOut.bits.zeroPad.wiValidMask := Fill(matParams.cM, 1.U(1.W))
  io.cmdOut.bits.scale.ownerAddr := Mux(usesScale, loop.iterators(1), 0.U)
  io.cmdOut.bits.scale.ownerId := Mux(usesScale, scaleOwner, 0.U)
  io.cmdOut.bits.scale.groupSel := Mux(usesScale && !wideK, scaleGroup, 0.U)
  io.cmdOut.bits.scale.ownerLast := usesScale &&
    (wideK || scaleGroup === 3.U ||
      (loop.lasts(ciTileDim) && loop.lasts(subCiDim)))
}

object ConvBProducerTaskGen extends App {
  ChiselStage.emitSystemVerilog(
    new ConvBProducerTaskGen(MatParams(
      sM = 2, sN = 2, sK = 16
    )),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/ConvBProducerTaskGen"
    )
  )
}
