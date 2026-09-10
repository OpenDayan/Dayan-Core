package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import rvtng.fpmath.DPArray.{DPArrayTop, DPUnitOperand}
import rvtng.fpmath.signedFP.SignedFP
import rvtng.utils.RVTPerfPlacer
import xs.utils.mbist.MbistPipeline

// 内部浮点数
object MatInnerSingedFP {
  def apply(matParams: MatTaskConfig): SignedFP = new SignedFP(matParams.wE, matParams.wF)
}

/** One physical 4-row slice drained by the DPArray collector. */
class MatResultRowBlock(matParams: MatTaskConfig) extends Bundle {
  val rowBase = UInt(log2Ceil(matParams.cM).W)
  val cSlot = UInt(matParams.log2CountCTile.W)
  val lastInGroup = Bool()
  val data = Vec(matParams.resultRowsPerBlock, Vec(matParams.cN, MatInnerSingedFP(matParams)))
}

/** Delay a complete column by its relative arrival offset. Payload FFs need
  * no reset; validity and physical collector events always reset to false.
  */
object MatDpaColumnAlignment {
  def apply[T <: Data](data: T, valid: UInt, transmit: Bool, cycles: Int): (T, UInt, Bool) = {
    require(cycles >= 0)
    val delayedData = (0 until cycles).foldLeft(data)((value, _) => RegNext(value))
    val delayedValid = (0 until cycles).foldLeft(valid)((value, _) => RegNext(value, 0.U))
    val delayedTransmit = (0 until cycles).foldLeft(transmit)((value, _) => RegNext(value, false.B))
    (delayedData, delayedValid, delayedTransmit)
  }
}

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

  private val dpaParams = matParams.dpa
  private val dpBlockM = dpaParams.bM
  private val dpBlockN = dpaParams.bN
  private val dpTileRows = dpaParams.tileRows
  private val dpTileCols = dpaParams.tileCols
  private val collectorDrainCycles = matParams.collectorDrainCycles

  val dpa = Module(new DPArrayTop(
    cM = dpaParams.cM,
    cN = dpaParams.cN,
    cK = dpaParams.cK,
    bM = dpBlockM,
    bN = dpBlockN,
    fracWidth = dpaParams.fracWidth,
    dpLatency = DpaContract.resultLatency,
    numRegs = dpaParams.numRegs,
  ))

  // Tile Register
  val aTile = Module(new MatTileRegisters(matParams, matParams.a, enableLaneMask = true))
  val aScaleTile = Module(new MatScaleRegisters(matParams, matParams.aScale))
  MbistPipeline.PlaceMbistPipeline(2, "TileRegFileA", true)
  val bTile = Module(new MatTileRegisters(
    matParams, matParams.b, enableLaneMask = false, operandB = true))
  val bScaleTile = Module(new MatScaleRegisters(matParams, matParams.bScale))
  MbistPipeline.PlaceMbistPipeline(2, "TileRegFileB", true)
  // MbistPipeline.PlaceMbistPipeline(2, "Mat", true)

  // Tile View
  val aTileBytes = Wire(Vec(matParams.cM, Vec(matParams.cK, UInt(8.W))))
  val bTileBytes = Wire(Vec(matParams.cN, Vec(matParams.cK, UInt(8.W))))
  val aTileWideBytes = Wire(Vec(matParams.cM, Vec(matParams.cK * 2, UInt(8.W))))
  val bTileWideBytes = Wire(Vec(matParams.cN, Vec(matParams.cK * 2, UInt(8.W))))
  for (m <- 0 until matParams.cM) {
    for (k <- 0 until matParams.cK) {
      aTileBytes(m)(k) := aTile.io.data(m * matParams.cK + k)
      aTileWideBytes(m)(k) := aTile.io.wideData(m * matParams.cK * 2 + k)
      aTileWideBytes(m)(matParams.cK + k) := aTile.io.wideData(m * matParams.cK * 2 + matParams.cK + k)
    }
  }
  for (n <- 0 until matParams.cN) {
    for (k <- 0 until matParams.cK) {
      bTileBytes(n)(k) := bTile.io.data(n * matParams.cK + k)
      bTileWideBytes(n)(k) := bTile.io.wideData(n * matParams.cK * 2 + k)
      bTileWideBytes(n)(matParams.cK + k) := bTile.io.wideData(n * matParams.cK * 2 + matParams.cK + k)
    }
  }
  val aTileBF16 = aTileBytes.asTypeOf(Vec(matParams.cM, Vec(matParams.cK / 2, UInt(16.W))))
  val bTileBF16 = bTileBytes.asTypeOf(Vec(matParams.cN, Vec(matParams.cK / 2, UInt(16.W))))
  dontTouch(aTileBytes)
  dontTouch(bTileBytes)
  dontTouch(aTileBF16)
  dontTouch(bTileBF16)

  // Tile/Scale SRAMs return one complete slot one physical clock after Calc
  // admission. Capture the matching command on that boundary so owners can be
  // released once the first FF stage accepts the slot; later spatial skew is
  // carried entirely by MatExec FFs.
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

  private def dpOutToMatInner(exp: SInt, frac: SInt): SignedFP = {
    val out = Wire(new SignedFP(matParams.wE, matParams.wF))
    val isZero = frac === 0.S
    val adjustedExp = exp + 1.S
    val clippedExp = Mux(adjustedExp > ((BigInt(1) << (matParams.wE - 1)) - 1).S,
      ((BigInt(1) << (matParams.wE - 1)) - 1).S,
      Mux(adjustedExp < (-(BigInt(1) << (matParams.wE - 1))).S,
        (-(BigInt(1) << (matParams.wE - 1))).S,
        adjustedExp))
    out.exp := Mux(isZero, (-(BigInt(1) << (matParams.wE - 1))).S(matParams.wE.W),
      clippedExp.asUInt(matParams.wE - 1, 0).asSInt)
    out.frac := Mux(isZero, 0.S(matParams.wF.W),
      frac(frac.getWidth - 1, frac.getWidth - matParams.wF).asSInt)
    out
  }

  // -------------------------------------------------------------------------
  // Four-phase C-slot framer
  // -------------------------------------------------------------------------
  // Every reduction cohort occupies physical phases C0..C3.  Real phases
  // consume Calc commands; tail phases are local bubbles.  On the final round
  // those bubbles become dummy collector tokens without touching Tile/Scale
  // registers, producer credits, ppAlloc, or matExecEvent.
  val slotPhase = RegInit(0.U(matParams.log2CountCTile.W))
  val cohortActive = RegInit(false.B)
  val cohortMaskReg = RegInit(0.U(matParams.countCTile.W))
  val cohortWritebackReg = RegInit(false.B)

  val activeCohortMask = Mux(cohortActive, cohortMaskReg, io.calc.bits.cSlotMask)
  val activeCohortWriteback = Mux(cohortActive, cohortWritebackReg, io.calc.bits.writeback)
  val phaseIsReal = activeCohortMask(slotPhase)

  // DPTile consumes four collector tokens in S0..S3, then drains through the
  // remaining states.  A later writeback cohort may not reach the collector
  // during this fixed tail; ordinary reduction work may continue.
  val collectorCooldown = RegInit(0.U(math.max(1, log2Ceil(collectorDrainCycles + 1)).W))
  val collectorMaskQ = Module(new Queue(UInt(matParams.countCTile.W), 4,
    pipe = false, flow = false, useSyncReadMem = false, hasFlush = false))

  val canStartCohort = !activeCohortWriteback ||
    (collectorCooldown === 0.U && collectorMaskQ.io.enq.ready)
  val realPhaseAdvance = phaseIsReal && io.calc.valid && (cohortActive || canStartCohort)
  val dummyPhaseAdvance = !phaseIsReal &&
    Mux(cohortActive, true.B, io.calc.valid && canStartCohort)
  val slotAdvance = realPhaseAdvance || dummyPhaseAdvance

  io.calc.ready := phaseIsReal && (cohortActive || canStartCohort)

  when(!cohortActive && io.calc.valid) {
    chisel3.assert(io.calc.bits.cSlotMask.orR,
      "A systolic C-slot cohort must contain at least one real slot.")
  }
  when(io.calc.fire) {
    chisel3.assert(io.calc.bits.cSlotMask === activeCohortMask,
      "All real Calc commands in a cohort must carry the same cSlotMask.")
    chisel3.assert(io.calc.bits.writeback === activeCohortWriteback,
      "All real Calc commands in a cohort must agree on writeback phase.")
    chisel3.assert(io.calc.bits.regC === slotPhase,
      "Real Calc command arrived out of fixed C0..C3 phase order.")
    chisel3.assert(phaseIsReal, "A real Calc fired in a masked-off C phase.")
  }

  when(!cohortActive && slotAdvance) {
    cohortMaskReg := io.calc.bits.cSlotMask
    cohortWritebackReg := io.calc.bits.writeback
  }
  when(slotAdvance) {
    when(slotPhase === (matParams.countCTile - 1).U) {
      slotPhase := 0.U
      cohortActive := false.B
    }.otherwise {
      slotPhase := slotPhase + 1.U
      cohortActive := true.B
    }
  }

  // Publish metadata at the first physical phase.  The four tokens may be
  // separated by arbitrary real-command stalls and the first output can drain
  // before phase 3 is admitted.
  val finalCohortStart = !cohortActive && slotAdvance && activeCohortWriteback
  val finalCohortEnd = slotAdvance &&
    slotPhase === (matParams.countCTile - 1).U && activeCohortWriteback
  collectorMaskQ.io.enq.valid := finalCohortStart
  collectorMaskQ.io.enq.bits := activeCohortMask
  chisel3.assert(!(collectorMaskQ.io.enq.valid && !collectorMaskQ.io.enq.ready),
    "Collector metadata queue overflowed despite admission reservation.")
  chisel3.assert(!(finalCohortStart && collectorCooldown =/= 0.U),
    "A new collector cohort started during the previous drain window.")

  when(finalCohortEnd) {
    collectorCooldown := collectorDrainCycles.U
  }.elsewhen(collectorCooldown =/= 0.U) {
    collectorCooldown := collectorCooldown - 1.U
  }

  val collectorTokenCount = RegInit(0.U(log2Ceil(matParams.countCTile + 1).W))
  when(slotAdvance && activeCohortWriteback) {
    when(slotPhase === (matParams.countCTile - 1).U) {
      chisel3.assert(collectorTokenCount === (matParams.countCTile - 1).U,
        "A writeback cohort must contain exactly four collector tokens.")
      collectorTokenCount := 0.U
    }.otherwise {
      collectorTokenCount := collectorTokenCount + 1.U
    }
  }

  // Observe recurrence independently of admission control. The fixed C-slot
  // phases provide the spacing; history advances through stalls and dummy phases.
  class CFireHistory extends Bundle {
    val valid = Bool()
    val regC = UInt(matParams.log2CountCTile.W)
  }
  private val accHistoryCycles = DpaContract.supportedAccIssueInterval - 1
  require(accHistoryCycles > 0)
  val cFireHistory = RegInit(VecInit(Seq.fill(accHistoryCycles)(0.U.asTypeOf(new CFireHistory))))
  for (idx <- cFireHistory.indices.reverse) {
    if (idx == 0) {
      cFireHistory(idx).valid := io.calc.fire
      cFireHistory(idx).regC := io.calc.bits.regC
    } else {
      cFireHistory(idx) := cFireHistory(idx - 1)
    }
  }
  val cBankConflict = VecInit(cFireHistory.map { old =>
    old.valid && old.regC === io.calc.bits.regC
  }).asUInt.orR

  chisel3.assert(!(io.calc.fire && cBankConflict),
    "A C bank was reused before the DPA issue interval elapsed.")

  // The full-slot SRAM response is converted to DPA-native words and then
  // enters one mandatory FF stage. Advance valid on every physical clock so
  // bubbles remain bubbles instead of being compressed by an enable.
  val calcCmdAtDpa = RegNext(calcCmdD1)
  val computeValid = RegNext(tileReadValid, false.B)
  val realWriteback = computeValid && calcCmdAtDpa.writeback
  val dummyWritebackD1 = RegNext(dummyPhaseAdvance && activeCohortWriteback, false.B)
  val dummyWriteback = RegNext(dummyWritebackD1, false.B)

  io.ldARelease := aPayloadReleaseCaptured
  io.ldBRelease := bPayloadReleaseCaptured

  aTile.io.re := io.calc.fire
  bTile.io.re := io.calc.fire
  aTile.io.regId := io.calc.bits.regA
  bTile.io.regId := io.calc.bits.regB

  val calcDataTypeAtDpa = calcCmdAtDpa.dataType
  val calcATypeAtDpa = NeoMatDataType.aType(calcDataTypeAtDpa)
  val calcBTypeAtDpa = NeoMatDataType.bType(calcDataTypeAtDpa)
  val calcModeTF32AtDpa = NeoMatDataType.is16BitClass(calcATypeAtDpa)
  val calcModeFP14AtDpa = NeoMatDataType.is8BitClass(calcATypeAtDpa)
  val calcMode4BitAtDpa = NeoMatDataType.is4BitClass(calcATypeAtDpa)
  val calcModeSupportedAtDpa = calcModeTF32AtDpa || calcModeFP14AtDpa ||
    calcMode4BitAtDpa

  dpa.io.in_valid := computeValid && calcModeSupportedAtDpa
  dpa.io.in_mode_tf32 := calcModeTF32AtDpa
  dpa.io.in_mode_fp14 := calcModeFP14AtDpa
  dpa.io.in_mode_4bit := calcMode4BitAtDpa
  dpa.io.in_mode_a_is_fp4 := NeoMatDataType.isFP4(calcATypeAtDpa)
  dpa.io.in_mode_b_is_fp4 := NeoMatDataType.isFP4(calcBTypeAtDpa)
  dpa.io.in_mode_a_is_s4 := NeoMatDataType.isSInt4(calcATypeAtDpa)
  dpa.io.in_mode_b_is_s4 := NeoMatDataType.isSInt4(calcBTypeAtDpa)
  dpa.io.in_writeback := realWriteback
  dpa.io.in_dummy_writeback := dummyWriteback
  dpa.io.in_acc_idx := calcCmdAtDpa.regC.pad(DpaContract.accumulatorIndexBits)(
    DpaContract.accumulatorIndexBits - 1, 0)
  dpa.io.in_acc_clear := calcCmdAtDpa.clear
  RVTPerfPlacer("matExecEvent", dpa.io.in_valid)

  val calcAUsesMXFP8ScaleD1 = calcAUsesScaleD1 &&
    NeoMatDataType.is8BitClass(calcATypeD1)
  val calcBUsesMXFP8ScaleD1 = calcBUsesScaleD1 &&
    NeoMatDataType.is8BitClass(calcBTypeD1)
  val calcAUsesMXFP4ScaleD1 = calcAUsesScaleD1 &&
    NeoMatDataType.is4BitClass(calcATypeD1)
  val calcBUsesMXFP4ScaleD1 = calcBUsesScaleD1 &&
    NeoMatDataType.is4BitClass(calcBTypeD1)
  aScaleTile.io.readIsMxfp4D1 := calcAUsesMXFP4ScaleD1
  bScaleTile.io.readIsMxfp4D1 := calcBUsesMXFP4ScaleD1
  val identityScaleExp = 0.S.asTypeOf(chiselTypeOf(dpa.io.in_u8_scale_a(0)))
  for (m <- 0 until matParams.cM) {
    val spatialDelay = DpaContract.aInputOffset(m, dpaParams)
    val payloadDelay = spatialDelay + 1
    val tileWords = MatOperandPacker.wordsFromStorageBytes(
      aTileWideBytes(m), DPUnitOperand.N_LANES / 2)
    dpa.io.in_a(m) := ShiftRegister(tileWords, payloadDelay)

    // Select with the current D1 mode before delaying.  Selecting a delayed
    // scale with the current mode would mismatch adjacent datatypes.
    val selectedU8 = Mux(calcAUsesMXFP8ScaleD1,
      aScaleTile.io.data(m)(0), identityScaleExp)
    dpa.io.in_u8_scale_a(m) := ShiftRegister(selectedU8,
      payloadDelay + DpaContract.u8ScaleOffset, identityScaleExp, true.B)
    for (p <- 0 until DPUnitOperand.N_LANES / 2) {
      val selectedU4 = Mux(calcAUsesMXFP4ScaleD1,
        aScaleTile.io.data(m)(p / 2), identityScaleExp)
      dpa.io.in_scale_a(m)(p) := ShiftRegister(selectedU4,
        payloadDelay + DpaContract.u4ScaleOffset, identityScaleExp, true.B)
    }
  }
  for (n <- 0 until matParams.cN) {
    val spatialDelay = DpaContract.bInputOffset(n, dpaParams)
    val payloadDelay = spatialDelay + 1
    val tileWords = MatOperandPacker.wordsFromStorageBytes(
      bTileWideBytes(n), DPUnitOperand.N_LANES / 2)
    dpa.io.in_b(n) := ShiftRegister(tileWords, payloadDelay)

    val selectedU8 = Mux(calcBUsesMXFP8ScaleD1,
      bScaleTile.io.data(n)(0), identityScaleExp)
    dpa.io.in_u8_scale_b(n) := ShiftRegister(selectedU8,
      payloadDelay + DpaContract.u8ScaleOffset, identityScaleExp, true.B)
    for (p <- 0 until DPUnitOperand.N_LANES / 2) {
      val selectedU4 = Mux(calcBUsesMXFP4ScaleD1,
        bScaleTile.io.data(n)(p / 2), identityScaleExp)
      dpa.io.in_scale_b(n)(p) := ShiftRegister(selectedU4,
        payloadDelay + DpaContract.u4ScaleOffset, identityScaleExp, true.B)
    }
  }

  chisel3.assert(!computeValid || calcModeSupportedAtDpa,
    "MatExec received a datatype unsupported by the DPUnit path.")
  chisel3.assert(!(realWriteback && dummyWriteback),
    "realWriteback and dummyWriteback must be mutually exclusive.")
  chisel3.assert(!dummyWriteback || !computeValid,
    "A dummy collector token must not launch a real computation.")

  // -------------------------------------------------------------------------
  // Align physical columns using their relative DPA output times, then stream
  // one complete row block. Compensation supports any nonnegative delay.
  // -------------------------------------------------------------------------
  val alignedColumnData =
    Wire(Vec(dpTileCols, Vec(dpBlockM, Vec(dpBlockN, MatInnerSingedFP(matParams)))))
  val alignedColumnValid =
    Wire(Vec(dpTileCols, Vec(dpBlockM, Vec(dpBlockN, Bool()))))
  val alignedColumnTransmit = Wire(Vec(dpTileCols, Bool()))
  for (tileCol <- 0 until dpTileCols) {
    val converted =
      Wire(Vec(dpBlockM, Vec(dpBlockN, MatInnerSingedFP(matParams))))
    for (r <- 0 until dpBlockM; n <- 0 until dpBlockN) {
      converted(r)(n) := dpOutToMatInner(
        dpa.io.out_exp(tileCol)(r)(n),
        dpa.io.out_frac(tileCol)(r)(n)
      )
    }
    val (data, valid, transmit) = MatDpaColumnAlignment(
      converted, dpa.io.out_valid(tileCol).asUInt, dpa.io.out_transmit_valid(tileCol),
      DpaContract.columnAlignmentCycles(tileCol, dpaParams))
    alignedColumnData(tileCol) := data
    alignedColumnValid(tileCol) := valid.asTypeOf(alignedColumnValid(tileCol))
    alignedColumnTransmit(tileCol) := transmit
  }
  val columnsTransmit = alignedColumnTransmit.asUInt.andR
  chisel3.assert(
    alignedColumnTransmit.asUInt.andR || !alignedColumnTransmit.asUInt.orR,
    "The systolic collector columns did not align after compensation."
  )

  private val physicalBlocksPerCohort = DpaContract.collectorBlocks(dpaParams)
  val physicalBlockIdx = RegInit(0.U(log2Ceil(physicalBlocksPerCohort).W))
  val cSlotOut = physicalBlockIdx(matParams.log2CountCTile - 1, 0)
  val rowGroup = (dpTileRows - 1).U -
    (physicalBlockIdx >> matParams.log2CountCTile)
  val rowBaseOut = (rowGroup << log2Ceil(dpBlockM))(log2Ceil(matParams.cM) - 1, 0)
  val drainMask = Mux(collectorMaskQ.io.deq.valid, collectorMaskQ.io.deq.bits, 0.U)
  val expectedRealBlock = drainMask(cSlotOut)
  val physicalCohortLast = physicalBlockIdx === (physicalBlocksPerCohort - 1).U

  collectorMaskQ.io.deq.ready := columnsTransmit && physicalCohortLast
  when(columnsTransmit) {
    chisel3.assert(collectorMaskQ.io.deq.valid,
      "Systolic collector produced a row block without cohort metadata.")
    when(physicalCohortLast) {
      physicalBlockIdx := 0.U
    }.otherwise {
      physicalBlockIdx := physicalBlockIdx + 1.U
    }
  }

  val alignedValid = Wire(Vec(dpBlockM, Vec(matParams.cN, Bool())))
  for (r <- 0 until dpBlockM) {
    for (n <- 0 until matParams.cN) {
      val tileCol = n / dpBlockN
      val localCol = n % dpBlockN
      io.result.bits.data(r)(n) := alignedColumnData(tileCol)(r)(localCol)
      alignedValid(r)(n) := alignedColumnValid(tileCol)(r)(localCol)
    }
  }
  io.result.bits.rowBase := rowBaseOut
  io.result.bits.cSlot := cSlotOut
  io.result.bits.lastInGroup := !(drainMask >> (cSlotOut +& 1.U)).orR
  io.result.valid := columnsTransmit && expectedRealBlock

  val allPayloadValid = alignedValid.flatten.reduce(_ && _)
  val anyPayloadValid = alignedValid.flatten.reduce(_ || _)
  when(columnsTransmit) {
    when(expectedRealBlock) {
      chisel3.assert(allPayloadValid,
        "A real collector row block contained invalid DP results.")
    }.otherwise {
      chisel3.assert(!anyPayloadValid,
        "A dummy collector row block leaked a stale DP result.")
    }
  }

  val realBlockCount = RegInit(0.U(log2Ceil(physicalBlocksPerCohort + 1).W))
  when(columnsTransmit) {
    val realBlockCountNext = realBlockCount + expectedRealBlock.asUInt
    when(physicalCohortLast) {
      chisel3.assert(realBlockCountNext === PopCount(drainMask) * dpTileRows.U,
        "Collector emitted the wrong number of real row blocks.")
      realBlockCount := 0.U
    }.otherwise {
      realBlockCount := realBlockCountNext
    }
  }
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
