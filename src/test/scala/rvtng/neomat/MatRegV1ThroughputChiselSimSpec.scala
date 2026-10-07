/*
 * ChiselSim reproduction of the npu-kernels matreg v1 single-MAT throughput
 * contract. This is a control/timing gate for MatTop + PartialURAM; it does not
 * initialize tensors or replace arithmetic correctness tests.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.{ChiselSimTraceConfig, ChiselSimTraceScope}
import rvtng.neouram.{PartialURAM, URAMParms}
import rvtng.top.{TensorInst, TensorResp}

import scala.collection.mutable.ArrayBuffer
import scala.io.Source

class MatRegV1ThroughputHarness(params: MatParams) extends Module {
  private val inner = Module(new MatTop(params))
  require(inner.io.uramIfs(0).params.portCount == params.a.portCount)
  require(inner.io.uramIfs(1).params.portCount == params.b.portCount)
  require(inner.io.uramIfs.map(_.params.portCount).toSeq == Seq(
    params.a.portCount, params.b.portCount,
    1, 1, params.resultRowsPerBlock, params.resultRowsPerBlock))
  inner.io.uramIfs.zipWithIndex.foreach { case (channel, index) =>
    val p = channel.params
    println(s"""MATREG_CHANNEL {"cM":${params.cM},"cN":${params.cN},"channel":$index,"ports":${p.portCount},"port_bytes":${p.portBytes},"id_bits":${p.idWidth},"fifo_depth":${p.fifoSize}}""")
  }
  private val uram = PartialURAM(inner.io.uramIfs)

  val io = IO(new Bundle {
    val instReq = Flipped(Decoupled(new TensorInst))
    val instResp = Decoupled(new TensorResp)
    val profileActive = Input(Bool())

    val waveobsProfileActive = Output(Bool())
    val waveobsTaskAdmission = Output(Bool())
    val waveobsCalcValid = Output(Bool())
    val waveobsCalcReady = Output(Bool())
    val waveobsCalcFire = Output(Bool())
    val waveobsDpaInValid = Output(Bool())
    val waveobsLdAValid = Output(Bool())
    val waveobsLdAReady = Output(Bool())
    val waveobsLdBValid = Output(Bool())
    val waveobsLdBReady = Output(Bool())
    val waveobsPpAllocValid = Output(Bool())
    val waveobsPpAllocReady = Output(Bool())
    val waveobsResultValid = Output(Bool())
    val waveobsCReadReqValid = Output(Bool())
    val waveobsCReadReqReady = Output(Bool())
    val waveobsCWriteReqValid = Output(Bool())
    val waveobsCWriteReqReady = Output(Bool())
    val waveobsFinish = Output(Bool())
    val waveobsUramReqValid = Output(UInt(6.W))
    val waveobsUramReqReady = Output(UInt(6.W))
  })

  inner.io.instReq <> io.instReq
  io.instResp <> inner.io.instResp
  inner.io.sbComp.ready := true.B

  private def tap[T <: Data](signal: T): T = BoringUtils.tapAndRead(signal)

  val calcValid = tap(inner.taskGen.calc.valid)
  val calcReady = tap(inner.exe.calc.ready)
  val calcFire = calcValid && calcReady
  val dpaInValid = RegNext(RegNext(calcFire, false.B), false.B)

  io.waveobsProfileActive := io.profileActive
  io.waveobsTaskAdmission :=
    tap(inner.taskGen.cmdIn.valid) && tap(inner.taskGen.cmdIn.ready)
  io.waveobsCalcValid := calcValid
  io.waveobsCalcReady := calcReady
  io.waveobsCalcFire := calcFire
  io.waveobsDpaInValid := dpaInValid
  io.waveobsLdAValid := tap(inner.taskGen.ldA.valid)
  io.waveobsLdAReady := tap(inner.exe.ldA.ready)
  io.waveobsLdBValid := tap(inner.taskGen.ldB.valid)
  io.waveobsLdBReady := tap(inner.exe.ldB.ready)
  io.waveobsPpAllocValid := tap(inner.pp.ppAlloc.valid)
  io.waveobsPpAllocReady := tap(inner.taskGen.ppAlloc.ready)
  io.waveobsResultValid := tap(inner.exe.result.valid)
  io.waveobsCReadReqValid := tap(inner.pp.busRReq.valid)
  io.waveobsCReadReqReady := tap(inner.pp.busRReq.ready)
  io.waveobsCWriteReqValid := tap(inner.pp.busWReq.valid)
  io.waveobsCWriteReqReady := tap(inner.pp.busWReq.ready)
  io.waveobsFinish := inner.io.finish
  io.waveobsUramReqValid := VecInit(inner.io.uramIfs.map(_.a.valid)).asUInt
  io.waveobsUramReqReady := VecInit(inner.io.uramIfs.map(_.a.ready)).asUInt

  dontTouch(io.waveobsProfileActive)
  dontTouch(io.waveobsTaskAdmission)
  dontTouch(io.waveobsCalcValid)
  dontTouch(io.waveobsCalcReady)
  dontTouch(io.waveobsCalcFire)
  dontTouch(io.waveobsDpaInValid)
  dontTouch(io.waveobsLdAValid)
  dontTouch(io.waveobsLdAReady)
  dontTouch(io.waveobsLdBValid)
  dontTouch(io.waveobsLdBReady)
  dontTouch(io.waveobsPpAllocValid)
  dontTouch(io.waveobsPpAllocReady)
  dontTouch(io.waveobsResultValid)
  dontTouch(io.waveobsCReadReqValid)
  dontTouch(io.waveobsCReadReqReady)
  dontTouch(io.waveobsCWriteReqValid)
  dontTouch(io.waveobsCWriteReqReady)
  dontTouch(io.waveobsFinish)
  dontTouch(io.waveobsUramReqValid)
  dontTouch(io.waveobsUramReqReady)
}

abstract class MatShapeThroughputChiselSimSpec(cM: Int, cN: Int)
    extends AnyFlatSpec
    with rvtng.IsolatedChiselSim {
  private val traceConfig = ChiselSimTraceConfig(
    depth = Some(sys.env.get("RVTNG_CHISELSIM_TRACE_DEPTH").fold(99)(_.toInt)),
    excludedScopes =
      if (sys.env.get("RVTNG_CHISELSIM_EXCLUDE_DPARRAY_TRACE").contains("1"))
        Seq(ChiselSimTraceScope("*.MatExec.matDpa.dpa.tile_*.dpArray"))
      else Seq.empty
  )

  private case class MatRegCase(
      name: String,
      label: String,
      dataType: BigInt,
      conv: Boolean,
      reduction: Int,
      elementBits: Int,
      scaled: Boolean,
      expectedCalc: Int,
      kernelSwizzle: (BigInt, BigInt, BigInt)
  )

  private case class SwizzleCase(name: String, values: (BigInt, BigInt, BigInt))

  private case class CycleSample(
      taskAdmission: Boolean,
      dpa: Boolean,
      calcValid: Boolean,
      calcReady: Boolean,
      ldAValid: Boolean,
      ldAReady: Boolean,
      ldBValid: Boolean,
      ldBReady: Boolean,
      ppAllocValid: Boolean,
      ppAllocReady: Boolean,
      resultValid: Boolean,
      cReadReqValid: Boolean,
      cReadReqReady: Boolean,
      cWriteReqValid: Boolean,
      cWriteReqReady: Boolean,
      uramReqValid: Int,
      uramReqReady: Int
  )

  private val cases = Seq(
    MatRegCase("bf16_gemm", "BF16 GEMM", 0x02, conv = false, 128, 16,
      scaled = false, 512, (0x050305, 0x050305, 0x050205)),
    MatRegCase("bf16_conv", "BF16 Conv", 0x02, conv = true, 128, 16,
      scaled = false, 4608, (0x050305, 0x060402, 0x060203)),
    MatRegCase("fp8_gemm", "FP8 GEMM", 0x04, conv = false, 256, 8,
      scaled = false, 512, (0x050305, 0x050305, 0x050205)),
    MatRegCase("fp8_conv", "FP8 Conv", 0x04, conv = true, 256, 8,
      scaled = false, 4608, (0x050305, 0x060402, 0x060203)),
    MatRegCase("mxfp8_gemm", "MXFP8 GEMM", 0x06, conv = false, 256, 8,
      scaled = true, 512, (0x050305, 0x060402, 0x060203)),
    MatRegCase("fp4_gemm", "FP4 GEMM", 0x08, conv = false, 512, 4,
      scaled = false, 256, (0x070301, 0x070301, 0x070202)),
    MatRegCase("fp4_conv", "FP4 Conv", 0x08, conv = true, 512, 4,
      scaled = false, 2304, (0x070301, 0x070301, 0x070106)),
    MatRegCase("mxfp4_gemm", "MXFP4 GEMM", 0x09, conv = false, 512, 4,
      scaled = true, 256, (0x060302, 0x070301, 0x070202)),
    MatRegCase("sint4_gemm", "SINT4 GEMM", 0x8659, conv = false, 512, 4,
      scaled = false, 256, (0x070301, 0x070301, 0x070202)),
    MatRegCase("sint4_conv", "SINT4 Conv", 0x8659, conv = true, 512, 4,
      scaled = false, 2304, (0x070301, 0x070301, 0x070106))
  )

  // Preserve the baseline number of output tiles in each array direction.
  private val gemmM = 4 * cM
  private val gemmN = 16 * cN
  private val convHo = 8
  private val convWo = 2 * cM
  private val convCo = 4 * cN
  private val convHi = convHo + 2
  private val convWi = convWo + 2

  private val swizzleProfile =
    sys.env.getOrElse("RVTNG_MATREG_SWIZZLE_PROFILE", "shape") match {
      case profile @ ("zero" | "kernels" | "legacy" | "shape") => profile
      case other =>
        throw new IllegalArgumentException(
          s"Unknown RVTNG_MATREG_SWIZZLE_PROFILE `$other`; expected zero, kernels or shape"
        )
    }

  // Selected from 665 RTL trials after bank-mapping screening. Minimize total
  // cycles, then Calc span; these are task-specific, not universal layouts.
  private val measuredSwizzles: Map[(Int, Int, String), (BigInt, BigInt, BigInt)] = Map(
    (4, 8, "bf16_gemm") -> (0x070301, 0x050204, 0x050204),
    (4, 8, "bf16_conv") -> (0x070301, 0x050204, 0x000000),
    (4, 8, "mxfp8_gemm") -> (0x000000, 0x060402, 0x050204),
    (4, 8, "fp4_gemm") -> (0x070301, 0x050204, 0x050204),
    (4, 8, "fp4_conv") -> (0x000000, 0x060104, 0x070301),
    (4, 8, "mxfp4_gemm") -> (0x000000, 0x060302, 0x050204)
  )

  // npu-kernels 489fb3acd06f, include/neomat_matreg_swizzle.hpp.
  // The earlier df6add83dde0 A/B=0 defaults are not the optimized 10-case baseline.
  private def defaultSwizzle(cfg: MatRegCase): SwizzleCase = {
    val family = if (cfg.name.startsWith("fp8_")) cfg.name.replace("fp8_", "bf16_")
      else cfg.name.replace("sint4_", "fp4_")
    val values = if (swizzleProfile == "zero") (BigInt(0), BigInt(0), BigInt(0))
      else if (swizzleProfile == "shape" && (cM, cN) != (16, 8))
        measuredSwizzles((cM, cN, family))
      else cfg.kernelSwizzle
    SwizzleCase(swizzleProfile, values)
  }

  // Optional CSV: shape,case,variant,a,b,c (hex MBS). Every row runs in a
  // fresh simulator/reset while sharing the compiled RTL for this shape.
  private lazy val swizzlePlan = sys.env.get("RVTNG_MATREG_SWIZZLE_PLAN").map { path =>
    val source = Source.fromFile(path)
    try source.getLines().filter(line => line.nonEmpty && !line.startsWith("#"))
      .map { line =>
        val fields = line.split(",").map(_.trim)
        require(fields.length == 6, s"Invalid swizzle plan row: $line")
        require(fields(2).matches("[A-Za-z0-9_-]+"), s"Invalid variant name: ${fields(2)}")
        val values = fields.drop(3).map(value => BigInt(value.stripPrefix("0x"), 16))
        require(values.forall(value => value >= 0 && value < (BigInt(1) << 24)))
        (fields(0), fields(1), SwizzleCase(fields(2), (values(0), values(1), values(2))))
      }.toVector
    finally source.close()
  }

  private def selectedSwizzles(cfg: MatRegCase): Seq[SwizzleCase] = swizzlePlan match {
    case None => Seq(defaultSwizzle(cfg))
    case Some(plan) => plan.collect {
      case (shape, name, variant) if shape == s"${cM}x${cN}" && name == cfg.name => variant
    }
  }

  private val maxWaitCycles =
    sys.env
      .get("RVTNG_MATREG_TIMEOUT_CYCLES")
      .orElse(sys.props.get("matregTimeoutCycles"))
      .fold(1000000L)(_.toLong)
  require(maxWaitCycles > 0, "RVTNG_MATREG_TIMEOUT_CYCLES must be positive")

  // Default measures the first MAT after reset. Two unmeasured warmups permit
  // comparison with the historical npu-kernels single-MAT measurement.
  private val warmupTasks = sys.env.get("RVTNG_MATREG_WARMUP_TASKS").fold(0)(_.toInt)
  require(warmupTasks == 0 || warmupTasks == 2,
    "RVTNG_MATREG_WARMUP_TASKS must be 0 (cold) or 2 (historical baseline)")

  private val uramParams = URAMParms()
  private val params = MatParams(
    tcsr = MatTcsrParams(),
    sM = 2,
    sN = 2,
    sK = 16,
    cM = cM,
    cN = cN,
    wE = 9,
    wF = 25,
    tcsrBanks = 8,
    uramParms = uramParams
  )

  private lazy val compiled = compileCached(
    cacheKey = s"neomat-matreg-v1-throughput-${cM}x${cN}-review-v1",
    module = new MatRegV1ThroughputHarness(params),
    firtoolOpts = Array("-disable-all-randomization"),
    traceConfig = traceConfig
  )

  private val uramA = BigInt(0x00000)
  private val uramB = BigInt(0x40000)
  private val uramC = BigInt(0x80000)
  private val uramAScale = BigInt(0xc0000)
  private val uramBScale = BigInt(0xd0000)
  private val matTaskWord = BigInt("20d7060b", 16)
  private val convTaskWord = BigInt("20d7260b", 16)
  private val setPtrWord = BigInt("20d7460b", 16)
  private val matBarrierWord = BigInt("0000578b", 16)

  private def bool(signal: Bool): Boolean = signal.peek().litToBoolean

  private def selectedCases: Seq[MatRegCase] = {
    val requested = sys.env
      .get("RVTNG_MATREG_CASES")
      .orElse(sys.props.get("matregCases"))
      .map(_.split(",").iterator.map(_.trim).filter(_.nonEmpty).toSet)
      .getOrElse(cases.map(_.name).toSet)
    require(requested.nonEmpty, "RVTNG_MATREG_CASES selected no cases")
    val unknown = requested -- cases.map(_.name).toSet
    require(unknown.isEmpty, s"Unknown matreg cases: ${unknown.toSeq.sorted.mkString(",")}")
    cases.filter(cfg => requested(cfg.name))
  }

  private def init(dut: MatRegV1ThroughputHarness): Unit = {
    dut.io.instReq.valid.poke(false.B)
    dut.io.instReq.bits.instWord.poke(0.U)
    dut.io.instReq.bits.rs1Data.poke(0.U)
    dut.io.instReq.bits.rs2Data.poke(0.U)
    dut.io.instReq.bits.rdData.poke(0.U)
    dut.io.instResp.ready.poke(true.B)
    dut.io.profileActive.poke(false.B)
  }

  private def runCase(
      dut: MatRegV1ThroughputHarness,
      cfg: MatRegCase,
      swizzle: SwizzleCase
  ): Long = {
    var cycle = 0L
    var profiling = false
    val samples = ArrayBuffer.empty[CycleSample]

    def sample(): Unit = {
      if (profiling) {
        samples += CycleSample(
          taskAdmission = bool(dut.io.waveobsTaskAdmission),
          dpa = bool(dut.io.waveobsDpaInValid),
          calcValid = bool(dut.io.waveobsCalcValid),
          calcReady = bool(dut.io.waveobsCalcReady),
          ldAValid = bool(dut.io.waveobsLdAValid),
          ldAReady = bool(dut.io.waveobsLdAReady),
          ldBValid = bool(dut.io.waveobsLdBValid),
          ldBReady = bool(dut.io.waveobsLdBReady),
          ppAllocValid = bool(dut.io.waveobsPpAllocValid),
          ppAllocReady = bool(dut.io.waveobsPpAllocReady),
          resultValid = bool(dut.io.waveobsResultValid),
          cReadReqValid = bool(dut.io.waveobsCReadReqValid),
          cReadReqReady = bool(dut.io.waveobsCReadReqReady),
          cWriteReqValid = bool(dut.io.waveobsCWriteReqValid),
          cWriteReqReady = bool(dut.io.waveobsCWriteReqReady),
          uramReqValid = dut.io.waveobsUramReqValid.peek().litValue.toInt,
          uramReqReady = dut.io.waveobsUramReqReady.peek().litValue.toInt
        )
      }
    }

    def step(): Unit = {
      sample()
      dut.clock.step()
      cycle += 1
    }

    def waitUntil(description: String)(done: => Boolean): Unit = {
      var waited = 0L
      while (!done) {
        assert(
          waited < maxWaitCycles,
          s"${cfg.name}: timed out waiting for $description after $waited cycles at cycle $cycle"
        )
        step()
        waited += 1
      }
    }

    def driveInst(instWord: BigInt, rs1: BigInt, rs2: BigInt, rd: BigInt): Unit = {
      dut.io.instReq.valid.poke(true.B)
      dut.io.instReq.bits.instWord.poke(instWord.U)
      dut.io.instReq.bits.rs1Data.poke(rs1.U)
      dut.io.instReq.bits.rs2Data.poke(rs2.U)
      dut.io.instReq.bits.rdData.poke(rd.U)
    }

    def sendInst(
        instWord: BigInt,
        rs1: BigInt = 0,
        rs2: BigInt = 0,
        rd: BigInt = 0,
        startProfile: Boolean = false
    ): Long = {
      driveInst(instWord, rs1, rs2, rd)
      waitUntil("instReq.ready")(bool(dut.io.instReq.ready))
      val fireCycle = cycle
      if (startProfile) {
        profiling = true
        dut.io.profileActive.poke(true.B)
      }
      step()
      dut.io.instReq.valid.poke(false.B)
      fireCycle
    }

    def waitBarrier(): Long = {
      sendInst(matBarrierWord)
      waitUntil("barrier response")(bool(dut.io.instResp.valid))
      val responseCycle = cycle
      step()
      responseCycle
    }

    def writeCsr(offset: Int, value: BigInt): Unit = {
      val word = (BigInt(0x2) << 23) | (BigInt(offset) << 13) | BigInt(0x0b)
      sendInst(word, rd = value)
    }

    def configureGemm(): Unit = {
      val aStride = cfg.reduction * cfg.elementBits / 8
      val bStride = cfg.reduction * cfg.elementBits / 8
      val (aSwizzle, bSwizzle, cSwizzle) = swizzle.values
      writeCsr(3, gemmM - 1)
      writeCsr(7, gemmN - 1)
      writeCsr(0, cfg.reduction - 1)
      writeCsr(8, aStride)
      writeCsr(12, bStride)
      writeCsr(13, gemmN * 4)
      if (cfg.scaled) {
        writeCsr(19, (gemmM / params.cM) * params.aScale.ownerBytes)
        writeCsr(23, (gemmN / params.cN) * params.bScale.ownerBytes)
      }
      writeCsr(15, aSwizzle)
      writeCsr(16, bSwizzle)
      writeCsr(17, cSwizzle)
      writeCsr(9, 0)
      writeCsr(18, cfg.dataType)
    }

    def configureConv(): Unit = {
      val ciBytes = cfg.reduction * cfg.elementBits / 8
      val (iSwizzle, kSwizzle, oSwizzle) = swizzle.values
      val wiStride = ciBytes
      val hiStride = convWi * wiStride
      val wkStride = ciBytes
      val hkStride = 3 * wkStride
      val coStride = 3 * 3 * ciBytes
      val woStride = convCo * 4
      val hoStride = convWo * woStride
      // Dimension TCSRs use inclusive last indices; strides remain byte counts.
      Seq(
        0 -> (cfg.reduction - 1),
        1 -> (convWi - 1),
        2 -> (convHi - 1),
        3 -> (convWo - 1),
        4 -> (convHo - 1),
        5 -> (3 - 1),
        6 -> (3 - 1),
        7 -> (convCo - 1),
        8 -> wiStride,
        9 -> hiStride,
        10 -> wkStride,
        11 -> hkStride,
        12 -> coStride,
        13 -> woStride,
        14 -> hoStride
      ).foreach { case (offset, value) => writeCsr(offset, value) }
      if (cfg.scaled) {
        writeCsr(19, 3 * 3 * convHo * (convWo / cM) * params.aScale.ownerBytes)
        writeCsr(20, 0)
        writeCsr(21, 0)
        writeCsr(22, 0)
        writeCsr(23, 3 * 3 * (convCo / cN) * params.bScale.ownerBytes)
      }
      writeCsr(15, iSwizzle)
      writeCsr(16, kSwizzle)
      writeCsr(17, oSwizzle)
      writeCsr(18, cfg.dataType)
      writeCsr(24, 0)
      writeCsr(25, 0)
      writeCsr(26, 1)
      writeCsr(27, 1)
      writeCsr(28, 1)
      writeCsr(29, 1)
      writeCsr(30, wiStride)
      writeCsr(31, hiStride)
    }

    init(dut)
    dut.clock.step(2)
    cycle += 2
    if (cfg.conv) configureConv() else configureGemm()

    if (cfg.scaled) {
      sendInst(setPtrWord, rs1 = uramAScale, rs2 = uramBScale)
      waitBarrier()
    }

    val taskWord = if (cfg.conv) convTaskWord else matTaskWord
    for (_ <- 0 until warmupTasks) {
      sendInst(taskWord, rs1 = uramA, rs2 = uramB, rd = uramC)
      waitBarrier()
    }
    val profileStart = sendInst(
      taskWord,
      rs1 = uramA,
      rs2 = uramB,
      rd = uramC,
      startProfile = true
    )
    val profileEnd = waitBarrier()
    profiling = false
    dut.io.profileActive.poke(false.B)

    assert(samples.count(_.taskAdmission) == 1, s"${cfg.name}: expected exactly one MAT")
    val activeIndices = samples.indices.filter(idx => samples(idx).calcValid && samples(idx).calcReady)
    assert(activeIndices.nonEmpty, s"${cfg.name}: no Calc activity")
    val first = activeIndices.head
    val last = activeIndices.last
    val body = samples.slice(first, last + 1)
    val calc = activeIndices.size
    val span = last - first + 1
    val total = (profileEnd - profileStart + 1).toInt
    val dpaIndices = samples.indices.filter(idx => samples(idx).dpa)
    assert(dpaIndices.size == calc && dpaIndices.head == first + 2 && dpaIndices.last == last + 2)
    assert(samples.size == total)

    def count(predicate: CycleSample => Boolean): Int = body.count(predicate)
    val counters = Seq(
      "calc_queue_empty" -> count(s => !s.calcValid),
      "calc_backpressure" -> count(s => s.calcValid && !s.calcReady),
      "ld_a_backpressure" -> count(s => s.ldAValid && !s.ldAReady),
      "ld_b_backpressure" -> count(s => s.ldBValid && !s.ldBReady),
      "pp_alloc_credit_idle" -> count(s => s.ppAllocValid && !s.ppAllocReady),
      "result_valid" -> count(_.resultValid),
      "c_read_req_backpressure" ->
        count(s => s.cReadReqValid && !s.cReadReqReady),
      "c_write_req_backpressure" ->
        count(s => s.cWriteReqValid && !s.cWriteReqReady),
      "uram_a_req_backpressure" ->
        count(s => (s.uramReqValid & 0x1) != 0 && (s.uramReqReady & 0x1) == 0),
      "uram_b_req_backpressure" ->
        count(s => (s.uramReqValid & 0x2) != 0 && (s.uramReqReady & 0x2) == 0),
      "uram_c_write_req_backpressure" ->
        count(s => (s.uramReqValid & 0x20) != 0 && (s.uramReqReady & 0x20) == 0)
    )

    val peakOpsPerCycle = params.cM * params.cN *
      (if (cfg.elementBits == 16) 32 else if (cfg.elementBits == 8) 64 else 256)
    val outputElements = if (cfg.conv) convHo * convWo * convCo else gemmM * gemmN
    val logicalOps = BigInt(2) * outputElements * cfg.reduction * (if (cfg.conv) 9 else 1)
    val expectedCalc = (logicalOps / peakOpsPerCycle).toInt
    assert(logicalOps == BigInt(expectedCalc) * peakOpsPerCycle)
    assert(expectedCalc == cfg.expectedCalc && calc == expectedCalc,
      s"${cfg.name}: expected ${cfg.expectedCalc} Calc cycles, derived $expectedCalc, observed $calc")
    val opsPerCycle = logicalOps.toDouble / total
    val bodyOpsPerCycle = logicalOps.toDouble / span
    val requestCounters = Seq.tabulate(6) { channel =>
      val mask = 1 << channel
      s"uram_channel_${channel}_requests" -> samples.count(s =>
        (s.uramReqValid & mask) != 0 && (s.uramReqReady & mask) != 0)
    }

    val attainment = calc.toDouble * 100.0 / span.toDouble
    val counterJson = (counters ++ requestCounters)
      .map { case (name, value) => s""""$name":$value""" }
      .mkString(",")
    val sizeJson = if (cfg.conv)
      s""""hi":$convHi,"wi":$convWi,"ci":${cfg.reduction},"ho":$convHo,"wo":$convWo,"co":$convCo,"hk":3,"wk":3"""
    else s""""m":$gemmM,"n":$gemmN,"k":${cfg.reduction}"""
    val (aSwizzle, bSwizzle, cSwizzle) = swizzle.values
    println(
      f"""MATREG_RESULT {"case":"${cfg.name}","cM":$cM,"cN":$cN,"size":{$sizeJson},"variant":"${swizzle.name}","a_swizzle":"0x${aSwizzle.toString(16)}","b_swizzle":"0x${bSwizzle.toString(16)}","c_swizzle":"0x${cSwizzle.toString(16)}","warmup_tasks":$warmupTasks,"measured_tasks":1,"task_admissions":1,"cycle_boundary":"mat_inst_fire_to_barrier","logical_ops":$logicalOps,"peak_ops_per_cycle":$peakOpsPerCycle,"ops_per_cycle":$opsPerCycle%.4f,"body_ops_per_cycle":$bodyOpsPerCycle%.4f,"label":"${cfg.label}","swizzle_profile":"$swizzleProfile","theoretical_calc":$expectedCalc,"calc":$calc,"span":$span,"body_holes":${span - calc},"total":$total,"attainment":$attainment%.4f,"startup":$first,"drain":${samples.size - 1 - last},"counters":{$counterJson}}"""
    )
    cycle
  }

  behavior of s"matreg v1 ${cM}x${cN} ChiselSim throughput"

  it should "reproduce the selected single-MAT cases" in {
    val a = params.a
    val b = params.b
    println(s"""MATREG_STATIC {"cM":$cM,"cN":$cN,"a_ports":${a.portCount},"b_ports":${b.portCount},"a_banks":${a.storageBankCount},"b_banks":${b.storageBankCount},"a_base_transactions":${a.baseTransactionCount},"b_base_transactions":${b.baseTransactionCount},"a_scale_words":${params.aScale.wordCount},"b_scale_words":${params.bScale.wordCount},"c_row_bytes":${cN * 4},"result_queue_blocks":${params.bufferedResultTiles * params.c.blocksPerTile},"total_ports":${a.portCount + b.portCount + 10}}""")
    val simulation = compiled
    val scenarios = for (cfg <- selectedCases; swizzle <- selectedSwizzles(cfg)) yield (cfg, swizzle)
    require(scenarios.nonEmpty, s"No scenarios selected for ${cM}x${cN}")
    require(scenarios.map { case (cfg, swizzle) => (cfg.name, swizzle.name) }.distinct.size == scenarios.size,
      "Swizzle plan contains duplicate case/variant names")
    NeomatSramTestUtils.resetSramProtoDefinitions()
    val runs = scenarios.map { case (cfg, swizzle) =>
      s"${cfg.name}-${swizzle.name}" -> { (dut: MatRegV1ThroughputHarness) =>
        val startedAt = System.nanoTime()
        val simulatedCycles = runCase(dut, cfg, swizzle)
        val wallSeconds = (System.nanoTime() - startedAt).toDouble / 1e9
        val cyclesPerSecond = simulatedCycles.toDouble / wallSeconds
        println(
          f"""MATREG_RUNTIME {"case":"${cfg.name}","variant":"${swizzle.name}","cycles":$simulatedCycles,"wall_seconds":$wallSeconds%.6f,"cycles_per_second":$cyclesPerSecond%.3f}"""
        )
      }
    }
    simulation.runParallel(runs: _*)
  }
}

class MatRegV1ThroughputChiselSimSpec extends MatShapeThroughputChiselSimSpec(16, 8)
