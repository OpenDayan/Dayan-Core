package rvtng.neomat

import chisel3._
import chisel3.util._

class ConvConsumerTaskGen(matParams: MatTaskConfig) extends Module {
  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvConsumerTaskGenCmd(matParams)))
    val cmdOut = Decoupled(new DPACalcCmd(matParams))
    val aAck = Flipped(Decoupled(new MatProducerAck(matParams, matParams.log2CountATile)))
    val bAck = Flipped(Decoupled(new MatProducerAck(matParams, matParams.log2CountBTile)))
    val ppAlloc = Flipped(Decoupled(Bool()))
  })

  val valid = RegInit(false.B)
  val finish = Wire(Bool())
  io.cmdIn.ready := !valid || finish
  val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)
  val wideK = NeoMatDataType.is4BitClass(NeoMatDataType.aType(cmd.dataType))

  // Inner -> outer: subCo, subW, subCi, coTile, wTile, ciTile, h, s, r.
  val subCoDim = 0
  val subWDim = 1
  val subCiDim = 2
  val coTileDim = 3
  val wTileDim = 4
  val ciTileDim = 5
  val numDims = 9
  val bounds = ConvLoopBounds(matParams, wideK, cmd.taskCi, cmd.taskCo, cmd.taskWo)

  val loop = ConvLoopGenerator(
    start = io.cmdIn.fire,
    advance = io.cmdOut.fire,
    numDims = numDims,
    counterWidth = matParams.MNKWidth,
    inits = Seq.empty,
    strides = Seq.fill(numDims)(Seq.empty)
  ) { counters =>
    Seq(
      bounds.subCoLast(counters(coTileDim)),
      bounds.subWLast(counters(wTileDim)),
      bounds.subCiLast(counters(ciTileDim)),
      bounds.coTileLast,
      bounds.wTileLast,
      bounds.ciTileLast,
      cmd.taskHo - 1.U,
      cmd.taskWk - 1.U,
      cmd.taskHk - 1.U
    )
  }

  val aScoreBoard = Mem(matParams.countATile, UInt(matParams.log2CountATile.W))
  val bScoreBoard = Mem(matParams.countBTile, UInt(matParams.log2CountBTile.W))

  finish := valid && io.cmdOut.fire && loop.last
  when(io.cmdIn.fire) {
    valid := true.B
  }.elsewhen(finish) {
    valid := false.B
  }

  val subCoIdx = loop.counters(subCoDim)
  val subWIdx = loop.counters(subWDim)
  val subCiIdx = loop.counters(subCiDim)
  val coTile = bounds.coTileValue(loop.counters(coTileDim))
  val activeWBlock = bounds.activeWBlock(loop.counters(wTileDim))
  val activeCoBlock = bounds.activeCoBlock(loop.counters(coTileDim))

  val aScoreBoardIdx = (subCiIdx << matParams.log2SM).asUInt | subWIdx
  val bScoreBoardIdx = (subCoIdx << matParams.log2SK).asUInt | subCiIdx

  val aFetch = coTile === 0.U && subCoIdx === 0.U
  val bFetch = subWIdx === 0.U
  val cClear = subCiIdx === 0.U
  val cWriteback = loop.lasts(subCiDim)

  io.cmdOut.valid := valid &&
    (!aFetch || io.aAck.valid) &&
    (!bFetch || io.bAck.valid) &&
    (!cWriteback || io.ppAlloc.valid)

  io.cmdOut.bits.regA := Mux(aFetch,
    io.aAck.bits.regId,
    aScoreBoard.read(aScoreBoardIdx))
  io.cmdOut.bits.regB := Mux(bFetch,
    io.bAck.bits.regId,
    bScoreBoard.read(bScoreBoardIdx))
  io.cmdOut.bits.regC := (subWIdx << matParams.log2SN).asUInt | subCoIdx
  io.cmdOut.bits.cSlotMask := VecInit.tabulate(matParams.countCTile) { slot =>
    val wSlot = slot / matParams.sN
    val coSlot = slot % matParams.sN
    (activeWBlock > (wSlot * matParams.cM).U) &&
      (activeCoBlock > (coSlot * matParams.cN).U)
  }.asUInt
  io.cmdOut.bits.releaseA := loop.lasts(coTileDim) && loop.lasts(subCoDim)
  io.cmdOut.bits.releaseB := loop.lasts(subWDim)
  io.cmdOut.bits.dataType := cmd.dataType
  io.cmdOut.bits.bf16 := cmd.bf16
  io.cmdOut.bits.clear := cClear
  io.cmdOut.bits.writeback := cWriteback

  io.aAck.ready := aFetch && io.cmdOut.fire
  io.bAck.ready := bFetch && io.cmdOut.fire
  io.ppAlloc.ready := cWriteback && io.cmdOut.fire

  when(io.aAck.fire) {
    aScoreBoard(aScoreBoardIdx) := io.aAck.bits.regId
  }
  when(io.bAck.fire) {
    bScoreBoard(bScoreBoardIdx) := io.bAck.bits.regId
  }
}
