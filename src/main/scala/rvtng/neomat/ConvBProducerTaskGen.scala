package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

class ConvBProducerTaskGen(params: MatParams) extends Module {
  private val baseCiTileStep = params.sK * params.cK
  private val baseSubCiStep = params.cK

  private def lowAddr(value: UInt): UInt =
    value.pad(params.addrWidth)(params.addrWidth - 1, 0)

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvBProducerTaskGenCmd(params)))
    val cmdOut = Decoupled(new DPALoadCmd(params, params.log2CountBTile))
    val ackIn = Input(Bool())
    val ackOut = Decoupled(new MatProducerAck(params, params.log2CountBTile))
    val releaseIn = Input(Bool())
  })

  val valid = RegInit(false.B)
  val finish = Wire(Bool())
  io.cmdIn.ready := !valid || finish
  val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)
  val wideK = NeoMatDataType.is4BitK(cmd.dataType)
  val usesScale = NeoMatDataType.isMXFP8E4M3(cmd.dataType) ||
    NeoMatDataType.isMXFP4(cmd.dataType)
  val ciByteAddressed = NeoMatDataType.is16BitFloat(cmd.dataType) ||
    NeoMatDataType.isFP8(cmd.dataType) ||
    NeoMatDataType.isMXFP8E4M3(cmd.dataType) || wideK

  val trFreeCount = RegInit((1 << params.log2CountBTile).U)
  val trRdyCount = RegInit(0.U((params.log2CountBTile + 1).W))
  val trAllocHead = RegInit(0.U(params.log2CountBTile.W))
  val trAckHead = RegInit(0.U(params.log2CountBTile.W))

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

  val ciTileAddrStep = Mux(wideK,
    (baseCiTileStep * 2).U(params.addrWidth.W),
    Mux(ciByteAddressed,
      baseCiTileStep.U(params.addrWidth.W),
      (baseCiTileStep * 4).U(params.addrWidth.W)))
  val subCiAddrStep = Mux(wideK,
    (baseSubCiStep * 2).U(params.addrWidth.W),
    Mux(ciByteAddressed,
      baseSubCiStep.U(params.addrWidth.W),
      (baseSubCiStep * 4).U(params.addrWidth.W)))
  val mxfp8CiTileBlockAdvanceBytes = if (params.sK >= 4)
    lowAddr(cmd.scaleBlockStride << log2Ceil(params.sK / 4))
  else lowAddr(cmd.scaleBlockStride)
  val ciTileBlockAdvanceBytes = Mux(wideK,
    lowAddr(cmd.scaleBlockStride << params.log2SK),
    mxfp8CiTileBlockAdvanceBytes)

  val zeroAddr = 0.U(params.addrWidth.W)
  val subCiScaleStep = Wire(UInt(params.addrWidth.W))

  // Inner -> outer: subCo, subCi, coTile, wTile, ciTile, h, s, r.
  val subCoDim = 0
  val subCiDim = 1
  val coTileDim = 2
  val wTileDim = 3
  val ciTileDim = 4
  val numDims = 8
  val bounds = ConvLoopBounds(params, wideK, cmd.taskCi, cmd.taskCo, cmd.taskWo)

  val loop = ConvLoopGenerator(
    start = io.cmdIn.fire,
    advance = io.cmdOut.fire,
    numDims = numDims,
    counterWidth = params.MNKWidth,
    inits = Seq(
      Mux(io.cmdIn.fire, io.cmdIn.bits.addr, cmd.addr),
      Mux(io.cmdIn.fire, io.cmdIn.bits.scaleBaseAddr, cmd.scaleBaseAddr)
    ),
    strides = Seq(
      Seq(
        (cmd.coStride << params.log2CN)(params.addrWidth - 1, 0),
        MatScaleRegisters.WordBytes.U(params.addrWidth.W)
      ),
      Seq(
        subCiAddrStep,
        subCiScaleStep
      ),
      Seq(
        (cmd.coStride << (params.log2SN + params.log2CN))(params.addrWidth - 1, 0),
        (params.sN * MatScaleRegisters.WordBytes).U(params.addrWidth.W)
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
  val scaleCiGroup = curCiIndex >> params.log2CK
  val scaleGroup = scaleCiGroup(1, 0)
  val scaleOwner = (subCoIdx << params.log2SK) +
    (subCi >> (params.log2CK + 2))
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
  io.cmdOut.bits.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))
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
