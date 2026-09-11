package rvtng.neomat

import chisel3._
import chisel3.util._
import rvtng.fpmath.DPArray.{DPArrayTop, DPUnitOperand}
import rvtng.fpmath.signedFP.SignedFP
import rvtng.utils.RVTPerfPlacer

/** Same-cycle Tile/Scale SRAM response and its matching compute control.
  * Payload bytes already use the tile storage format. MatDpa captures them
  * before applying the DPA's spatial input skew and scale delays.
  */
class MatDpaCompute(matParams: MatParams) extends Bundle {
  val aData = Vec(matParams.a.tileBytes * 2, UInt(8.W))
  val bData = Vec(matParams.b.tileBytes * 2, UInt(8.W))
  val aScale = Vec(matParams.cM, Vec(MatProtocol.ScaleGroupsPerWord, SInt(9.W)))
  val bScale = Vec(matParams.cN, Vec(MatProtocol.ScaleGroupsPerWord, SInt(9.W)))
  val dataType = UInt(NeoMatDataType.width.W)
  val regC = UInt(matParams.log2CountCTile.W)
  val clear = Bool()
  val writeback = Bool()
}

/** Committed on the first physical phase of a writeback cohort, one cycle
  * before its first compute or dummy token reaches the SRAM-response boundary.
  * MatExec checks ready before starting the cohort; later phases may stall.
  */
class MatDpaCohort(matParams: MatParams) extends Bundle {
  val cSlotMask = UInt(matParams.countCTile.W)
}

// 内部浮点数
object MatInnerSingedFP {
  def apply(matParams: MatTaskConfig): SignedFP = new SignedFP(matParams.wE, matParams.wF)
}

/** One complete physical 4-row slice drained by the DPArray collector. */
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

/** Adapts same-cycle stored operands to the DPA and emits complete row blocks.
  * The SRAM-response boundary is unbuffered: the existing first capture stage,
  * spatial skew and collector timing all remain inside this module.
  */
class MatDpa(matParams: MatParams) extends Module {
  val io = IO(new Bundle {
    val compute = Flipped(Valid(new MatDpaCompute(matParams)))
    // Already delayed to the same SRAM-response boundary as compute.
    val dummyWriteback = Input(Bool())
    val cohort = Flipped(Decoupled(new MatDpaCohort(matParams)))
    // The caller reserves post-process capacity before issuing writeback.
    val result = Valid(new MatResultRowBlock(matParams))
  })

  private val dpaParams = matParams.dpa
  private val dpBlockM = dpaParams.bM
  private val dpBlockN = dpaParams.bN
  private val dpTileRows = dpaParams.tileRows
  private val dpTileCols = dpaParams.tileCols

  val dpa = Module(new DPArrayTop(
    cM = dpaParams.cM,
    cN = dpaParams.cN,
    cK = dpaParams.cK,
    bM = dpBlockM,
    bN = dpBlockN,
    fracWidth = dpaParams.fracWidth,
    dpLatency = DpaContract.resultLatency,
    numRegs = dpaParams.numRegs
  ))

  // Tile View
  val aTileBytes = Wire(Vec(matParams.cM, Vec(matParams.cK, UInt(8.W))))
  val bTileBytes = Wire(Vec(matParams.cN, Vec(matParams.cK, UInt(8.W))))
  val aTileWideBytes = Wire(Vec(matParams.cM, Vec(matParams.cK * 2, UInt(8.W))))
  val bTileWideBytes = Wire(Vec(matParams.cN, Vec(matParams.cK * 2, UInt(8.W))))
  for (m <- 0 until matParams.cM) {
    for (k <- 0 until matParams.cK) {
      aTileBytes(m)(k) := io.compute.bits.aData(m * matParams.cK * 2 + k)
      aTileWideBytes(m)(k) := io.compute.bits.aData(m * matParams.cK * 2 + k)
      aTileWideBytes(m)(matParams.cK + k) := io.compute.bits.aData(m * matParams.cK * 2 + matParams.cK + k)
    }
  }
  for (n <- 0 until matParams.cN) {
    for (k <- 0 until matParams.cK) {
      bTileBytes(n)(k) := io.compute.bits.bData(n * matParams.cK * 2 + k)
      bTileWideBytes(n)(k) := io.compute.bits.bData(n * matParams.cK * 2 + k)
      bTileWideBytes(n)(matParams.cK + k) := io.compute.bits.bData(n * matParams.cK * 2 + matParams.cK + k)
    }
  }
  val aTileBF16 = aTileBytes.asTypeOf(Vec(matParams.cM, Vec(matParams.cK / 2, UInt(16.W))))
  val bTileBF16 = bTileBytes.asTypeOf(Vec(matParams.cN, Vec(matParams.cK / 2, UInt(16.W))))
  dontTouch(aTileBytes)
  dontTouch(bTileBytes)
  dontTouch(aTileBF16)
  dontTouch(bTileBF16)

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

  val collectorMaskQ = Module(new Queue(UInt(matParams.countCTile.W), 4,
    pipe = false, flow = false, useSyncReadMem = false, hasFlush = false))

  collectorMaskQ.io.enq.valid := io.cohort.valid
  collectorMaskQ.io.enq.bits := io.cohort.bits.cSlotMask
  io.cohort.ready := collectorMaskQ.io.enq.ready
  chisel3.assert(!(io.cohort.valid && !io.cohort.ready),
    "Collector metadata queue overflowed despite admission reservation.")

  // Advance the mandatory capture stage on every physical clock, including
  // bubbles. Scale selection uses the current SRAM response before its delays.
  val computeValid = RegNext(io.compute.valid, false.B)
  val realWriteback = computeValid && RegNext(io.compute.bits.writeback)
  val dummyWriteback = RegNext(io.dummyWriteback, false.B)
  val calcATypeD1 = NeoMatDataType.aType(io.compute.bits.dataType)
  val calcBTypeD1 = NeoMatDataType.bType(io.compute.bits.dataType)
  val calcAUsesScaleD1 = NeoMatDataType.usesMX(calcATypeD1)
  val calcBUsesScaleD1 = NeoMatDataType.usesMX(calcBTypeD1)

  val calcDataTypeAtDpa = RegNext(io.compute.bits.dataType)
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
  dpa.io.in_acc_idx := RegNext(io.compute.bits.regC).pad(DpaContract.accumulatorIndexBits)(
    DpaContract.accumulatorIndexBits - 1, 0)
  dpa.io.in_acc_clear := RegNext(io.compute.bits.clear)
  RVTPerfPlacer("matExecEvent", dpa.io.in_valid)

  val calcAUsesMXFP8ScaleD1 = calcAUsesScaleD1 &&
    NeoMatDataType.is8BitClass(calcATypeD1)
  val calcBUsesMXFP8ScaleD1 = calcBUsesScaleD1 &&
    NeoMatDataType.is8BitClass(calcBTypeD1)
  val calcAUsesMXFP4ScaleD1 = calcAUsesScaleD1 &&
    NeoMatDataType.is4BitClass(calcATypeD1)
  val calcBUsesMXFP4ScaleD1 = calcBUsesScaleD1 &&
    NeoMatDataType.is4BitClass(calcBTypeD1)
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
      io.compute.bits.aScale(m)(0), identityScaleExp)
    dpa.io.in_u8_scale_a(m) := ShiftRegister(selectedU8,
      payloadDelay + DpaContract.u8ScaleOffset, identityScaleExp, true.B)
    for (p <- 0 until DPUnitOperand.N_LANES / 2) {
      val selectedU4 = Mux(calcAUsesMXFP4ScaleD1,
        io.compute.bits.aScale(m)(p / 2), identityScaleExp)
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
      io.compute.bits.bScale(n)(0), identityScaleExp)
    dpa.io.in_u8_scale_b(n) := ShiftRegister(selectedU8,
      payloadDelay + DpaContract.u8ScaleOffset, identityScaleExp, true.B)
    for (p <- 0 until DPUnitOperand.N_LANES / 2) {
      val selectedU4 = Mux(calcBUsesMXFP4ScaleD1,
        io.compute.bits.bScale(n)(p / 2), identityScaleExp)
      dpa.io.in_scale_b(n)(p) := ShiftRegister(selectedU4,
        payloadDelay + DpaContract.u4ScaleOffset, identityScaleExp, true.B)
    }
  }

  chisel3.assert(!computeValid || calcModeSupportedAtDpa,
    "MatDpa received a datatype unsupported by the DPUnit path.")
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
