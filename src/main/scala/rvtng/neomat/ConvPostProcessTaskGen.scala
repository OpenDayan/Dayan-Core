package rvtng.neomat

import chisel3._
import chisel3.util._

class ConvPostProcessTaskGen(params: MatParams) extends Module {
  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvPostProcessTaskGenCmd(params)))
    val cmdOut = Decoupled(new DPAPostProcessCmd(params))
  })

  val valid = RegInit(false.B)
  val finish = Wire(Bool())
  io.cmdIn.ready := !valid || finish
  val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)
  val wideK = NeoMatDataType.is4BitClass(NeoMatDataType.aType(cmd.dataType))
  val zeroAddr = 0.U(params.addrWidth.W)

  // Inner -> outer: subCo, subW, coTile, wTile, ciTile, h, s, r.
  val subCoDim = 0
  val subWDim = 1
  val coTileDim = 2
  val wTileDim = 3
  val ciTileDim = 4
  val sDim = 6
  val rDim = 7
  val numDims = 8
  val bounds = ConvLoopBounds(params, wideK, cmd.taskCi, cmd.taskCo, cmd.taskWo)

  val loop = ConvLoopGenerator(
    start = io.cmdIn.fire,
    advance = io.cmdOut.fire,
    numDims = numDims,
    counterWidth = params.MNKWidth,
    inits = Seq(Mux(io.cmdIn.fire, io.cmdIn.bits.addr, cmd.addr)),
    strides = Seq(
      Seq((params.cN * 4).U(params.addrWidth.W)),
      Seq((cmd.woStride << params.log2CM)(params.addrWidth - 1, 0)),
      Seq((params.sN * params.cN * 4).U(params.addrWidth.W)),
      Seq((cmd.woStride << (params.log2SM + params.log2CM))(params.addrWidth - 1, 0)),
      Seq(zeroAddr),
      Seq(cmd.hoStride),
      Seq(zeroAddr),
      Seq(zeroAddr)
    )
  ) { counters =>
    Seq(
      bounds.subCoLast(counters(coTileDim)),
      bounds.subWLast(counters(wTileDim)),
      bounds.coTileLast,
      bounds.wTileLast,
      bounds.ciTileLast,
      cmd.taskHo - 1.U,
      cmd.taskWk - 1.U,
      cmd.taskHk - 1.U
    )
  }

  finish := valid && io.cmdOut.fire && loop.last
  when(io.cmdIn.fire) {
    valid := true.B
  }.elsewhen(finish) {
    valid := false.B
  }

  val subCoIdx = loop.counters(subCoDim)
  val subWIdx = loop.counters(subWDim)
  val activeWBlock = bounds.activeWBlock(loop.counters(wTileDim))
  val activeCoBlock = bounds.activeCoBlock(loop.counters(coTileDim))
  val firstReduction = loop.counters(rDim) === 0.U &&
    loop.counters(sDim) === 0.U && loop.counters(ciTileDim) === 0.U

  io.cmdOut.valid := valid
  io.cmdOut.bits.addr := loop.iterators.head
  io.cmdOut.bits.stride := cmd.woStride
  io.cmdOut.bits.swizzle := cmd.swizzle
  io.cmdOut.bits.uramRange := cmd.uramRange
  io.cmdOut.bits.clear := !cmd.accumulate && firstReduction
  io.cmdOut.bits.last := loop.last
  io.cmdOut.bits.slotInCohort :=
    (subWIdx << params.log2SN).asUInt | subCoIdx
  io.cmdOut.bits.cohortLast := loop.lasts(subWDim) && loop.lasts(subCoDim)
  io.cmdOut.bits.activeMask := VecInit.tabulate(params.countCTile) { slot =>
    val wSlot = slot / params.sN
    val coSlot = slot % params.sN
    (activeWBlock > (wSlot * params.cM).U) &&
      (activeCoBlock > (coSlot * params.cN).U)
  }.asUInt
}
