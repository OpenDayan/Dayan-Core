package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import xs.utils.mbist.MbistPipeline

// 该模块作为执行后段，接收来自前端发来的 load / calc 指令，完成矩阵乘法运算并将结果流式输出给 PE 做后处理。
class MatExec(matParams: MatParams) extends Module {
  val io = IO(new Bundle {
    val ldA = Flipped(Decoupled(new DPALoadCmd(matParams, matParams.log2CountATile)))
    val ldAAck = Output(Bool())
    val ldARelease = Output(Bool())
    val ldB = Flipped(Decoupled(new DPALoadCmd(matParams, matParams.log2CountBTile)))
    val ldBAck = Output(Bool())
    val ldBRelease = Output(Bool())
    val calc = Flipped(Decoupled(new DPACalcCmd(matParams)))

    // ppAlloc reserves the complete C tile, so collector row blocks cannot be
    // backpressured at this boundary.
    val result = Valid(new MatResultRowBlock(matParams))

    // 简化总线接口
    val busAReq = Decoupled(new MatTileReadReq(
      matParams, matParams.a))
    val busBReq = Decoupled(new MatTileReadReq(
      matParams, matParams.b))
    val busAScaleReq = Decoupled(new MatScaleReadReq(matParams, matParams.aScale))
    val busBScaleReq = Decoupled(new MatScaleReadReq(matParams, matParams.bScale))
    val busAResp = Flipped(Decoupled(
      new MatTileReadResp(matParams, matParams.a)))
    val busBResp = Flipped(Decoupled(
      new MatTileReadResp(matParams, matParams.b)))
    val busAScaleResp = Flipped(Decoupled(
      new MatScaleReadResp(matParams.aScale)))
    val busBScaleResp = Flipped(Decoupled(
      new MatScaleReadResp(matParams.bScale)))
  })

  // BUS 2B View
  val busDataA_2B = io.busAResp.bits.data
    .asTypeOf(Vec(matParams.a.portCount,
      Vec(matParams.channelWidth / 2, UInt(16.W))))
  val busDataB_2B = io.busBResp.bits.data
    .asTypeOf(Vec(matParams.b.portCount,
      Vec(matParams.channelWidth / 2, UInt(16.W))))
  dontTouch(busDataA_2B)
  dontTouch(busDataB_2B)

  val matDpa = Module(new MatDpa(matParams))
  io.result := matDpa.io.result
  val calcIssue = Module(new MatCalcTaskIssue(matParams))
  calcIssue.io.calc.valid := io.calc.valid
  calcIssue.io.calc.bits.regC := io.calc.bits.regC
  calcIssue.io.calc.bits.cSlotMask := io.calc.bits.cSlotMask
  calcIssue.io.calc.bits.writeback := io.calc.bits.writeback
  io.calc.ready := calcIssue.io.calc.ready
  matDpa.io.cohort <> calcIssue.io.cohort

  // Tile Register
  val aTile = Module(new MatTileRegisters(matParams, matParams.a, enableLaneMask = true))
  val aScaleTile = Module(new MatScaleRegisters(matParams, matParams.aScale))
  MbistPipeline.PlaceMbistPipeline(2, "TileRegFileA", true)
  val bTile = Module(new MatTileRegisters(
    matParams, matParams.b, enableLaneMask = false, operandB = true))
  val bScaleTile = Module(new MatScaleRegisters(matParams, matParams.bScale))
  MbistPipeline.PlaceMbistPipeline(2, "TileRegFileB", true)
  // MbistPipeline.PlaceMbistPipeline(2, "Mat", true)

  // Tile/Scale SRAMs return one complete slot one physical clock after Calc
  // admission. Capture the matching command on that boundary so owners can be
  // released once the first FF stage accepts the slot; later spatial skew is
  // carried entirely by MatDpa FFs.
  val calcAType = NeoMatDataType.aType(io.calc.bits.dataType)
  val calcBType = NeoMatDataType.bType(io.calc.bits.dataType)
  val calcAUsesScale = NeoMatDataType.usesMX(calcAType)
  val calcBUsesScale = NeoMatDataType.usesMX(calcBType)
  val calcCmdD1 = RegNext(io.calc.bits)
  val tileReadValid = RegNext(io.calc.fire, false.B)
  val calcATypeD1 = NeoMatDataType.aType(calcCmdD1.dataType)
  val calcBTypeD1 = NeoMatDataType.bType(calcCmdD1.dataType)
  val calcAUsesScaleD1 = NeoMatDataType.usesMX(calcATypeD1)
  val calcBUsesScaleD1 = NeoMatDataType.usesMX(calcBTypeD1)
  val aPayloadReleaseCaptured = tileReadValid && calcCmdD1.releaseA
  val bPayloadReleaseCaptured = tileReadValid && calcCmdD1.releaseB
  val aScaleReleaseCaptured = aPayloadReleaseCaptured && calcAUsesScaleD1
  val bScaleReleaseCaptured = bPayloadReleaseCaptured && calcBUsesScaleD1

  // A payload/scale admission is atomic.  Completion remains producer-order
  // through slot-indexed tables rather than command/join payload queues.
  val aSlotUsesScale = Reg(Vec(matParams.countATile, Bool()))
  val aPayloadDone = Reg(Vec(matParams.countATile, Bool()))
  val aJoinHead = Reg(UInt(matParams.log2CountATile.W))
  val aJoinCount = RegInit(0.U(log2Ceil(matParams.countATile + 1).W))
  aScaleTile.io.querySlot := aJoinHead
  val aJoinAck = aJoinCount =/= 0.U && aPayloadDone(aJoinHead) &&
    (!aSlotUsesScale(aJoinHead) || aScaleTile.io.queryReady)
  val aJoinSpace = aJoinCount =/= matParams.countATile.U || aJoinAck
  val aLoadUsesScale = NeoMatDataType.usesMX(
    NeoMatDataType.aType(io.ldA.bits.dataType))
  aScaleTile.io.cmdIn.valid := io.ldA.valid && aLoadUsesScale &&
    aTile.io.cmdIn.ready && aJoinSpace
  aScaleTile.io.cmdIn.bits.slotId := io.ldA.bits.regId
  aScaleTile.io.cmdIn.bits.ownerId :=
    io.ldA.bits.scale.ownerId(matParams.log2CountATile - 1, 0)
  aScaleTile.io.cmdIn.bits.groupSel := io.ldA.bits.scale.groupSel
  aScaleTile.io.cmdIn.bits.ownerLast := io.ldA.bits.scale.ownerLast
  aScaleTile.io.cmdIn.bits.ownerAddr := io.ldA.bits.scale.ownerAddr
  aScaleTile.io.cmdIn.bits.uramRange := io.ldA.bits.uramRange
  val aCmdReady = aTile.io.cmdIn.ready && aJoinSpace &&
    (!aLoadUsesScale || aScaleTile.io.cmdIn.ready)
  val aCmdFire = io.ldA.valid && aCmdReady
  io.ldA.ready := aCmdReady
  aTile.io.cmdIn.valid := aCmdFire
  aTile.io.cmdIn.bits := io.ldA.bits

  when(aCmdFire) {
    aSlotUsesScale(io.ldA.bits.regId) := aLoadUsesScale
    aPayloadDone(io.ldA.bits.regId) := false.B
  }
  when(aTile.io.ack) {
    aPayloadDone(aTile.io.ackRegId) := true.B
  }
  when(aJoinAck) {
    aPayloadDone(aJoinHead) := false.B
  }
  when(aCmdFire && (aJoinCount === 0.U ||
      (aJoinCount === 1.U && aJoinAck))) {
    aJoinHead := io.ldA.bits.regId
  }.elsewhen(aJoinAck) {
    aJoinHead := aJoinHead + 1.U
  }
  aJoinCount := aJoinCount + aCmdFire.asUInt - aJoinAck.asUInt
  io.ldAAck := aJoinAck

  io.busAReq <> aTile.io.busReq
  aTile.io.busResp <> io.busAResp
  aScaleTile.io.release.valid := aScaleReleaseCaptured
  aScaleTile.io.release.bits := calcCmdD1.regA
  io.busAScaleReq <> aScaleTile.io.busReq
  aScaleTile.io.busResp <> io.busAScaleResp

  val bSlotUsesScale = Reg(Vec(matParams.countBTile, Bool()))
  val bPayloadDone = Reg(Vec(matParams.countBTile, Bool()))
  val bJoinHead = Reg(UInt(matParams.log2CountBTile.W))
  val bJoinCount = RegInit(0.U(log2Ceil(matParams.countBTile + 1).W))
  bScaleTile.io.querySlot := bJoinHead
  val bJoinAck = bJoinCount =/= 0.U && bPayloadDone(bJoinHead) &&
    (!bSlotUsesScale(bJoinHead) || bScaleTile.io.queryReady)
  val bJoinSpace = bJoinCount =/= matParams.countBTile.U || bJoinAck
  val bLoadUsesScale = NeoMatDataType.usesMX(
    NeoMatDataType.bType(io.ldB.bits.dataType))
  bScaleTile.io.cmdIn.valid := io.ldB.valid && bLoadUsesScale &&
    bTile.io.cmdIn.ready && bJoinSpace
  bScaleTile.io.cmdIn.bits.slotId := io.ldB.bits.regId
  bScaleTile.io.cmdIn.bits.ownerId :=
    io.ldB.bits.scale.ownerId(matParams.log2CountBTile - 1, 0)
  bScaleTile.io.cmdIn.bits.groupSel := io.ldB.bits.scale.groupSel
  bScaleTile.io.cmdIn.bits.ownerLast := io.ldB.bits.scale.ownerLast
  bScaleTile.io.cmdIn.bits.ownerAddr := io.ldB.bits.scale.ownerAddr
  bScaleTile.io.cmdIn.bits.uramRange := io.ldB.bits.uramRange
  val bCmdReady = bTile.io.cmdIn.ready && bJoinSpace &&
    (!bLoadUsesScale || bScaleTile.io.cmdIn.ready)
  val bCmdFire = io.ldB.valid && bCmdReady
  io.ldB.ready := bCmdReady
  bTile.io.cmdIn.valid := bCmdFire
  bTile.io.cmdIn.bits := io.ldB.bits

  when(bCmdFire) {
    bSlotUsesScale(io.ldB.bits.regId) := bLoadUsesScale
    bPayloadDone(io.ldB.bits.regId) := false.B
  }
  when(bTile.io.ack) {
    bPayloadDone(bTile.io.ackRegId) := true.B
  }
  when(bJoinAck) {
    bPayloadDone(bJoinHead) := false.B
  }
  when(bCmdFire && (bJoinCount === 0.U ||
      (bJoinCount === 1.U && bJoinAck))) {
    bJoinHead := io.ldB.bits.regId
  }.elsewhen(bJoinAck) {
    bJoinHead := bJoinHead + 1.U
  }
  bJoinCount := bJoinCount + bCmdFire.asUInt - bJoinAck.asUInt
  io.ldBAck := bJoinAck

  io.busBReq <> bTile.io.busReq
  bTile.io.busResp <> io.busBResp
  bScaleTile.io.release.valid := bScaleReleaseCaptured
  bScaleTile.io.release.bits := calcCmdD1.regB
  io.busBScaleReq <> bScaleTile.io.busReq
  bScaleTile.io.busResp <> io.busBScaleResp
  aScaleTile.io.re := io.calc.fire && calcAUsesScale
  aScaleTile.io.readSlot := io.calc.bits.regA
  bScaleTile.io.re := io.calc.fire && calcBUsesScale
  bScaleTile.io.readSlot := io.calc.bits.regB

  // SRAM data and the matching command cross the wrapper boundary together.
  // MatDpa owns the first capture stage; releasing a slot on this edge retains
  // the existing read/capture/reuse timing.
  io.ldARelease := aPayloadReleaseCaptured
  io.ldBRelease := bPayloadReleaseCaptured
  aTile.io.re := io.calc.fire
  bTile.io.re := io.calc.fire
  aTile.io.regId := io.calc.bits.regA
  bTile.io.regId := io.calc.bits.regB
  aScaleTile.io.readIsMxfp4D1 := calcAUsesScaleD1 && NeoMatDataType.is4BitClass(calcATypeD1)
  bScaleTile.io.readIsMxfp4D1 := calcBUsesScaleD1 && NeoMatDataType.is4BitClass(calcBTypeD1)

  matDpa.io.compute.valid := tileReadValid
  matDpa.io.compute.bits.aData := aTile.io.wideData
  matDpa.io.compute.bits.bData := bTile.io.wideData
  matDpa.io.compute.bits.aScale := aScaleTile.io.data
  matDpa.io.compute.bits.bScale := bScaleTile.io.data
  matDpa.io.compute.bits.dataType := calcCmdD1.dataType
  matDpa.io.compute.bits.regC := calcCmdD1.regC
  matDpa.io.compute.bits.clear := calcCmdD1.clear
  matDpa.io.compute.bits.writeback := calcCmdD1.writeback
  matDpa.io.dummyWriteback := RegNext(calcIssue.io.dummyWriteback, false.B)
}

object MatExec extends App {
  ChiselStage.emitSystemVerilog(
    new MatExec(MatParams(
      sM = 2, sN = 2, sK = 16
    )),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/MatExec"
    )
  )
}
