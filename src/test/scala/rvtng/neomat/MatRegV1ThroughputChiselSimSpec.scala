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

class MatRegV1ThroughputHarness(params: MatParams) extends Module {
  private val inner = Module(new MatTop(params))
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

  val calcValid = tap(inner.ctgen.calc.valid)
  val calcReady = tap(inner.exe.calc.ready)
  val calcFire = calcValid && calcReady
  val dpaInValid = RegNext(RegNext(calcFire, false.B), false.B)

  io.waveobsProfileActive := io.profileActive
  io.waveobsTaskAdmission :=
    tap(inner.ctgen.cmdIn.valid) && tap(inner.ctgen.cmdIn.ready)
  io.waveobsCalcValid := calcValid
  io.waveobsCalcReady := calcReady
  io.waveobsCalcFire := calcFire
  io.waveobsDpaInValid := dpaInValid
  io.waveobsLdAValid := tap(inner.ctgen.ldA.valid)
  io.waveobsLdAReady := tap(inner.exe.ldA.ready)
  io.waveobsLdBValid := tap(inner.ctgen.ldB.valid)
  io.waveobsLdBReady := tap(inner.exe.ldB.ready)
  io.waveobsPpAllocValid := tap(inner.pp.ppAlloc.valid)
  io.waveobsPpAllocReady := tap(inner.ctgen.ppAlloc.ready)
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

class MatRegV1ThroughputChiselSimSpec
    extends AnyFlatSpec
    with rvtng.IsolatedChiselSim {
  private val traceDepth = sys.env
    .get("RVTNG_CHISELSIM_TRACE_DEPTH")
    .fold(99)(_.toInt)
  private val excludeDPArrayTrace =
    sys.env.get("RVTNG_CHISELSIM_EXCLUDE_DPARRAY_TRACE").contains("1")
  private val traceConfig = ChiselSimTraceConfig(
    depth = Some(traceDepth),
    excludedScopes =
      if (excludeDPArrayTrace)
        Seq(ChiselSimTraceScope("*.MatExec.dpa.tile_*.dpArray"))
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
      legacySwizzle: (BigInt, BigInt, BigInt)
  )

  private case class CycleSample(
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

  private val swizzleProfile =
    sys.env.getOrElse("RVTNG_MATREG_SWIZZLE_PROFILE", "zero") match {
      case profile @ ("zero" | "legacy") => profile
      case other =>
        throw new IllegalArgumentException(
          s"Unknown RVTNG_MATREG_SWIZZLE_PROFILE `$other`; expected zero or legacy"
        )
    }

  private val maxWaitCycles =
    sys.env
      .get("RVTNG_MATREG_TIMEOUT_CYCLES")
      .orElse(sys.props.get("matregTimeoutCycles"))
      .fold(1000000L)(_.toLong)
  require(maxWaitCycles > 0, "RVTNG_MATREG_TIMEOUT_CYCLES must be positive")

  private val uramParams = URAMParms()
  private val params = MatParams(
    addrWidth = uramParams.addrWidth,
    MNKWidth = 16,
    sM = 2,
    sN = 2,
    sK = 16,
    cM = 16,
    cN = 8,
    cK = 32,
    wE = 9,
    wF = 25,
    busChannel = 8,
    channelWidth = 32,
    tcsrBanks = 8,
    uramParms = uramParams
  )

  private lazy val compiled = compileCached(
    cacheKey = "neomat-matreg-v1-throughput-production-shape-v1",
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
      cfg: MatRegCase
  ): Long = {
    var cycle = 0L
    var profiling = false
    val samples = ArrayBuffer.empty[CycleSample]

    def sample(): Unit = {
      if (profiling) {
        samples += CycleSample(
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
      val (aSwizzle, bSwizzle, cSwizzle) =
        if (swizzleProfile == "legacy") cfg.legacySwizzle else (BigInt(0), BigInt(0), BigInt(0))
      writeCsr(3, 63)
      writeCsr(7, 127)
      writeCsr(0, cfg.reduction - 1)
      writeCsr(8, aStride)
      writeCsr(12, bStride)
      writeCsr(13, 128 * 4)
      if (cfg.scaled) {
        writeCsr(19, 4 * 64)
        writeCsr(23, 16 * 32)
      }
      writeCsr(15, aSwizzle)
      writeCsr(16, bSwizzle)
      writeCsr(17, cSwizzle)
      writeCsr(9, 0)
      writeCsr(18, cfg.dataType)
    }

    def configureConv(): Unit = {
      val ciBytes = cfg.reduction * cfg.elementBits / 8
      val (iSwizzle, kSwizzle, oSwizzle) =
        if (swizzleProfile == "legacy") cfg.legacySwizzle else (BigInt(0), BigInt(0), BigInt(0))
      val wiStride = ciBytes
      val hiStride = 34 * wiStride
      val wkStride = ciBytes
      val hkStride = 3 * wkStride
      val coStride = 3 * 3 * ciBytes
      val woStride = 32 * 4
      val hoStride = 32 * woStride
      Seq(
        0 -> cfg.reduction,
        1 -> 34,
        2 -> 10,
        3 -> 32,
        4 -> 8,
        5 -> 3,
        6 -> 3,
        7 -> 32,
        8 -> wiStride,
        9 -> hiStride,
        10 -> wkStride,
        11 -> hkStride,
        12 -> coStride,
        13 -> woStride,
        14 -> hoStride
      ).foreach { case (offset, value) => writeCsr(offset, value) }
      if (cfg.scaled) {
        writeCsr(19, 3 * 3 * 8 * 2 * 64)
        writeCsr(20, 0)
        writeCsr(21, 0)
        writeCsr(22, 0)
        writeCsr(23, 3 * 3 * 4 * 32)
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
    for (_ <- 0 until 2) {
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

    val activeIndices = samples.indices.filter(idx => samples(idx).dpa)
    assert(activeIndices.nonEmpty, s"${cfg.name}: no DPA activity")
    val first = activeIndices.head
    val last = activeIndices.last
    val body = samples.slice(first, last + 1)
    val calc = activeIndices.size
    val span = last - first + 1
    val total = (profileEnd - profileStart + 1).toInt

    def count(predicate: CycleSample => Boolean): Int = body.count(predicate)
    val counters = Seq(
      "calc_queue_empty" -> count(s => !s.calcValid),
      "calc_backpressure" -> count(s => s.calcValid && !s.calcReady),
      "ld_a_backpressure" -> count(s => s.ldAValid && !s.ldAReady),
      "ld_b_backpressure" -> count(s => s.ldBValid && !s.ldBReady),
      "pp_alloc_backpressure" -> count(s => s.ppAllocValid && !s.ppAllocReady),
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

    assert(
      calc == cfg.expectedCalc,
      s"${cfg.name}: expected ${cfg.expectedCalc} Calc cycles, observed $calc"
    )
    val attainment = calc.toDouble * 100.0 / span.toDouble
    val counterJson = counters
      .map { case (name, value) => s""""$name":$value""" }
      .mkString(",")
    println(
      f"""MATREG_RESULT {"case":"${cfg.name}","label":"${cfg.label}","swizzle_profile":"$swizzleProfile","calc":$calc,"span":$span,"body_holes":${span - calc},"total":$total,"attainment":$attainment%.4f,"startup":$first,"drain":${samples.size - 1 - last},"counters":{$counterJson}}"""
    )
    cycle
  }

  behavior of "matreg v1 production-shape ChiselSim throughput"

  it should "reproduce the selected single-MAT cases" in {
    val simulation = compiled
    selectedCases.foreach { cfg =>
      NeomatSramTestUtils.resetSramProtoDefinitions()
      var simulatedCycles = 0L
      val startedAt = System.nanoTime()
      simulation.run(cfg.name) { dut =>
        simulatedCycles = runCase(dut, cfg)
      }
      val wallSeconds = (System.nanoTime() - startedAt).toDouble / 1e9
      val cyclesPerSecond = simulatedCycles.toDouble / wallSeconds
      println(
        f"""MATREG_RUNTIME {"case":"${cfg.name}","cycles":$simulatedCycles,"wall_seconds":$wallSeconds%.6f,"cycles_per_second":$cyclesPerSecond%.3f}"""
      )
    }
  }
}
