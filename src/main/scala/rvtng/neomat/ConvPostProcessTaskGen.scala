package rvtng.neomat

import chisel3._
import chisel3.util._

class ConvPostProcessTaskGen(matParams: MatTaskConfig) extends Module {
  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvPostProcessTaskGenCmd(matParams)))
    val cmdOut = Decoupled(new DPAPostProcessCmd(matParams))
  })

  val valid = RegInit(false.B)
  val finish = Wire(Bool())
  io.cmdIn.ready := !valid || finish
  val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)
  val wideK = NeoMatDataType.is4BitClass(NeoMatDataType.aType(cmd.dataType))
  val zeroAddr = 0.U(matParams.addrWidth.W)

  // Inner -> outer: subCo, subW, coTile, wTile, ciTile, h, s, r.
  val subCoDim = 0
  val subWDim = 1
  val coTileDim = 2
  val wTileDim = 3
  val ciTileDim = 4
  val sDim = 6
  val rDim = 7
  val numDims = 8
  val bounds = ConvLoopBounds(matParams, wideK, cmd.taskCi, cmd.taskCo, cmd.taskWo)

  val loop = ConvLoopGenerator(
    start = io.cmdIn.fire,
    advance = io.cmdOut.fire,
    numDims = numDims,
    counterWidth = matParams.MNKWidth,
    inits = Seq(Mux(io.cmdIn.fire, io.cmdIn.bits.addr, cmd.addr)),
    strides = Seq(
      Seq((matParams.cN * 4).U(matParams.addrWidth.W)),
      Seq((cmd.woStride << matParams.log2CM)(matParams.addrWidth - 1, 0)),
      Seq((matParams.sN * matParams.cN * 4).U(matParams.addrWidth.W)),
      Seq((cmd.woStride << (matParams.log2SM + matParams.log2CM))(matParams.addrWidth - 1, 0)),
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
    (subWIdx << matParams.log2SN).asUInt | subCoIdx
  io.cmdOut.bits.cohortLast := loop.lasts(subWDim) && loop.lasts(subCoDim)
  io.cmdOut.bits.activeMask := VecInit.tabulate(matParams.countCTile) { slot =>
    val wSlot = slot / matParams.sN
    val coSlot = slot % matParams.sN
    (activeWBlock > (wSlot * matParams.cM).U) &&
      (activeCoBlock > (coSlot * matParams.cN).U)
  }.asUInt
}
