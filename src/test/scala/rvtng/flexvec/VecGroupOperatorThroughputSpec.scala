package rvtng.flexvec

import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import FlashAttentionEightRowTestSupport.Workload
import VecGroupThroughputTestSupport._

class VecGroupOperatorThroughputSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecGroup operator throughput"

  private val params = VecParams(
    maxInstCount = 512,
    maxInflightBlock = 4,
    maxThreadCount = 8,
    maxVecGroup = 1,
    maxVecSubCore = 4,
    laneWidth = 64,
    subRegLaneWidth = 16,
    lsuPortBytes = 128
  )

  private val dim2Size = 64
  private val dim3Size = 4
  private val taskCount = dim2Size * dim3Size
  private val arithmeticIterations = 120
  private val mixedIterations = 60
  private val siluCycleLimit = 7200
  private val attentionCycleLimit = 52500
  private val mixedMinimumOpsPerCycle = 20.0
  private val mixedFpMinimumOpsPerCycle = 25.0
  private val u32Mask = (BigInt(1) << 32) - 1

  private def raw(op6: Int, body: BigInt = 0): BigInt =
    (BigInt(op6 & 0x3f) << 26) | body

  private def load(name: String, vb: Int, sel: Int, address: Long): KernelInst =
    KernelInst(name, raw(0x10,
      (BigInt(vb & 1) << 25) | (BigInt(sel & 3) << 15)), address)

  private def store(name: String, sel: Int, vrs1: Int, address: Long): KernelInst =
    KernelInst(name, raw(0x11,
      (BigInt(sel & 3) << 20) | (BigInt(vrs1 & 0x1f) << 15)), address)

  private def fp(
    name: String,
    op: Int,
    vb: Int,
    vrs2: Int,
    vrs1: Int
  ): KernelInst =
    KernelInst(name, raw(0x22,
      (BigInt(vb & 1) << 25) |
        (BigInt(vrs2 & 0x1f) << 20) |
        (BigInt(vrs1 & 0x1f) << 15) |
        (BigInt(op & 3) << 10)))

  private def int(
    name: String,
    op: Int,
    vb: Int,
    vrs2: Int,
    vrs1: Int
  ): KernelInst =
    KernelInst(name, raw(0x21,
      (BigInt(vb & 1) << 25) |
        (BigInt(vrs2 & 0x1f) << 20) |
        (BigInt(vrs1 & 0x1f) << 15) |
        (BigInt(op & 0xff) << 7)))

  private def cmp(
    name: String,
    isFp: Boolean,
    vrs2: Int,
    vrs1: Int,
    sd: Int,
    pred: Int
  ): KernelInst =
    KernelInst(name, raw(0x23,
      (BigInt(vrs2 & 0x1f) << 20) |
        (BigInt(vrs1 & 0x1f) << 15) |
        (BigInt(sd & 7) << 12) |
        (BigInt(if (isFp) 2 else 1) << 10) |
        (BigInt(pred & 7) << 7)))

  private def mux(
    name: String,
    vb: Int,
    vrs2: Int,
    vrs1: Int,
    s2: Int
  ): KernelInst =
    KernelInst(name, raw(0x23,
      (BigInt(vb & 1) << 25) |
        (BigInt(vrs2 & 0x1f) << 20) |
        (BigInt(vrs1 & 0x1f) << 15) |
        (BigInt(s2 & 7) << 12)))

  private def shuffleXor(
    name: String,
    vb: Int,
    vrs1: Int,
    amount: Int
  ): KernelInst =
    KernelInst(name, raw(0x1f,
      (BigInt(vb & 1) << 25) | (BigInt(vrs1 & 0x1f) << 15)), amount)

  private def sfu(name: String, vb: Int, op: Int, vrs1: Int): KernelInst =
    KernelInst(name, raw(0x20,
      (BigInt(vb & 1) << 25) |
        (BigInt(0x02) << 20) |
        (BigInt(op & 0x3f) << 12) |
        (BigInt(vrs1 & 0x1f) << 7)))

  private def floatBits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL)

  private def bitsFloat(bits: BigInt): Float =
    java.lang.Float.intBitsToFloat((bits & u32Mask).toInt)

  private def checkNear(
    actual: Seq[BigInt],
    expected: Seq[Double],
    absTolerance: Double,
    relTolerance: Double,
    clue: String
  ): Unit = {
    require(actual.length == expected.length)
    actual.zip(expected).zipWithIndex.foreach { case ((bits, exp), lane) =>
      val got = bitsFloat(bits).toDouble
      val tolerance = math.max(absTolerance, math.abs(exp) * relTolerance)
      assert(java.lang.Double.isFinite(got), s"$clue lane $lane is not finite: $got")
      assert(math.abs(got - exp) <= tolerance,
        f"$clue lane $lane: got=$got%.7f expected=$exp%.7f tolerance=$tolerance%.7f")
    }
  }

  private object SiluWorkload {
    val input = 0x000L
    val negLog2E = 0x100L
    val one = 0x200L
    val output = 0x300L
    val taskStride = 0x400L

    val program: Vector[KernelInst] = Vector(
      load("x", vb = 0, sel = 0, input),
      load("-log2(e)", vb = 1, sel = 1, negLog2E),
      fp("-x*log2(e)", op = 2, vb = 0, vrs2 = 16, vrs1 = 0),
      sfu("exp(-x)", vb = 0, op = 1, vrs1 = 0),
      load("one", vb = 1, sel = 2, one),
      fp("one+exp(-x)", op = 0, vb = 0, vrs2 = 16, vrs1 = 0),
      sfu("sigmoid", vb = 0, op = 5, vrs1 = 0),
      fp("silu", op = 2, vb = 0, vrs2 = 0, vrs1 = 4),
      store("output", sel = 3, vrs1 = 0, output)
    )

    def inputs(task: Int): Vector[Float] =
      Vector.tabulate(params.laneWidth) { lane =>
        -4.0f + ((lane + task) % 17) * 0.5f
      }

    def initialize(memory: UramModel, task: Int): Unit = {
      val base = task * taskStride
      memory.writeVector(base + input, inputs(task).map(floatBits))
      memory.writeVector(base + negLog2E,
        Vector.fill(params.laneWidth)(floatBits(-1.4426950408889634f)))
      memory.writeVector(base + one,
        Vector.fill(params.laneWidth)(floatBits(1.0f)))
    }

    def check(memory: UramModel, task: Int): Unit = {
      val base = task * taskStride
      val expected = inputs(task).map { value =>
        val x = value.toDouble
        x / (1.0 + math.exp(-x))
      }
      checkNear(
        memory.readVector(base + output),
        expected,
        absTolerance = 0.12,
        relTolerance = 0.15,
        clue = s"SiLU task $task"
      )
    }
  }

  private object LegacySoftmaxWorkload {
    val score = 0x000L
    val pv = 0x100L
    val o = 0x200L
    val m = 0x300L
    val l = 0x400L
    val newM = 0x500L
    val tileSum = 0x600L
    val alpha = 0x700L
    val threshold = 0x800L
    val lane = 0x900L
    val scale = 0xa00L
    val floor = 0xb00L
    val zero = 0xc00L
    val taskStride = 0x1000L
    val validLanes = 48
    val expectedTileSum: Double = 12.0 * (1.0 + 0.5 + 0.25 + 0.125)

    private def maxStage(mask: Int): Vector[KernelInst] = Vector(
      shuffleXor(s"max.shuffle.$mask", vb = 1, vrs1 = 0, mask),
      cmp(s"max.cmp.$mask", isFp = true, vrs2 = 16, vrs1 = 0, sd = 0, pred = 0x4),
      mux(s"max.mux.$mask", vb = 0, vrs2 = 16, vrs1 = 0, s2 = 0)
    )

    private def sumStage(mask: Int): Vector[KernelInst] = Vector(
      shuffleXor(s"sum.shuffle.$mask", vb = 1, vrs1 = 0, mask),
      fp(s"sum.add.$mask", op = 0, vb = 0, vrs2 = 16, vrs1 = 0)
    )

    val program: Vector[KernelInst] = {
      val prefix = Vector(
        load("score", vb = 0, sel = 0, score),
        load("scale", vb = 1, sel = 1, scale),
        fp("score*scale", op = 2, vb = 0, vrs2 = 16, vrs1 = 0),
        load("lane", vb = 1, sel = 1, lane),
        load("threshold", vb = 1, sel = 2, threshold),
        cmp("lane<=threshold", isFp = false, vrs2 = 16, vrs1 = 17, sd = 0, pred = 0x6),
        load("mask.floor", vb = 1, sel = 1, floor),
        mux("mask.score", vb = 0, vrs2 = 0, vrs1 = 16, s2 = 0),
        store("spill.masked.score", sel = 0, vrs1 = 0, score)
      )
      val rowMax = Vector(32, 16, 8, 4, 2, 1).flatMap(maxStage)
      val probability = Vector(
        load("old.m", vb = 1, sel = 3, m),
        cmp("max(rowmax,m)", isFp = true, vrs2 = 16, vrs1 = 0, sd = 0, pred = 0x4),
        mux("new.m", vb = 0, vrs2 = 16, vrs1 = 0, s2 = 0),
        store("spill.new.m", sel = 3, vrs1 = 0, newM),
        load("masked.score", vb = 0, sel = 0, score),
        load("reload.new.m", vb = 1, sel = 3, newM),
        fp("score-new.m", op = 1, vb = 0, vrs2 = 16, vrs1 = 0),
        load("exp.floor", vb = 1, sel = 1, floor),
        cmp("clamp.exp.input", isFp = true, vrs2 = 16, vrs1 = 0, sd = 0, pred = 0x4),
        mux("clamped.exp.input", vb = 0, vrs2 = 16, vrs1 = 0, s2 = 0),
        sfu("exp2.probability", vb = 0, op = 1, vrs1 = 0),
        load("remask.lane", vb = 1, sel = 1, lane),
        load("remask.threshold", vb = 1, sel = 2, threshold),
        cmp("remask.valid", isFp = false, vrs2 = 16, vrs1 = 17, sd = 0, pred = 0x6),
        load("zero", vb = 1, sel = 1, zero),
        mux("clear.invalid.p", vb = 0, vrs2 = 0, vrs1 = 16, s2 = 0),
        store("spill.p", sel = 0, vrs1 = 0, score)
      )
      val rowSum = Vector(32, 16, 8, 4, 2, 1).flatMap(sumStage) ++ Vector(
        store("spill.tile.sum", sel = 3, vrs1 = 0, tileSum)
      )
      val stateUpdate = Vector(
        load("alpha.old.m", vb = 0, sel = 3, m),
        load("alpha.new.m", vb = 1, sel = 3, newM),
        fp("old.m-new.m", op = 1, vb = 0, vrs2 = 16, vrs1 = 0),
        load("alpha.floor", vb = 1, sel = 1, floor),
        cmp("clamp.alpha.input", isFp = true, vrs2 = 16, vrs1 = 0, sd = 0, pred = 0x4),
        mux("clamped.alpha.input", vb = 0, vrs2 = 16, vrs1 = 0, s2 = 0),
        sfu("exp2.alpha", vb = 0, op = 1, vrs1 = 0),
        store("spill.alpha", sel = 3, vrs1 = 0, alpha),
        load("alpha", vb = 0, sel = 3, alpha),
        load("old.l", vb = 1, sel = 3, l),
        fp("alpha*old.l", op = 2, vb = 0, vrs2 = 16, vrs1 = 0),
        load("tile.sum", vb = 1, sel = 3, tileSum),
        fp("new.l", op = 0, vb = 0, vrs2 = 16, vrs1 = 0),
        store("spill.new.l", sel = 3, vrs1 = 0, l),
        load("commit.new.m", vb = 0, sel = 3, newM),
        store("spill.m", sel = 3, vrs1 = 0, m)
      )
      prefix ++ rowMax ++ probability ++ rowSum ++ stateUpdate
    }

    def initialize(memory: UramModel, task: Int): Unit = {
      val base = task * taskStride
      memory.writeVector(base + score,
        Vector.tabulate(params.laneWidth)(laneIdx => floatBits(-(laneIdx % 4).toFloat)))
      memory.writeVector(base + scale,
        Vector.fill(params.laneWidth)(floatBits(1.0f)))
      memory.writeVector(base + lane,
        Vector.tabulate(params.laneWidth)(BigInt(_)))
      memory.writeVector(base + threshold,
        Vector.fill(params.laneWidth)(BigInt(validLanes - 1)))
      memory.writeVector(base + floor,
        Vector.fill(params.laneWidth)(BigInt("ff7fffff", 16)))
      memory.writeVector(base + zero,
        Vector.fill(params.laneWidth)(BigInt(0)))
      memory.writeVector(base + m,
        Vector.fill(params.laneWidth)(floatBits(0.0f)))
      memory.writeVector(base + l,
        Vector.fill(params.laneWidth)(floatBits(0.0f)))
    }

    def check(memory: UramModel, task: Int): Unit = {
      val base = task * taskStride
      val probabilities = memory.readVector(base + score)
      probabilities.zipWithIndex.foreach { case (bits, laneIdx) =>
        if (laneIdx < validLanes) {
          val expected = math.pow(2.0, -(laneIdx % 4).toDouble)
          val got = bitsFloat(bits).toDouble
          assert(math.abs(got - expected) <= 0.03,
            f"Softmax task $task lane $laneIdx: got=$got%.7f expected=$expected%.7f")
        } else {
          assert(bits == 0,
            s"Softmax task $task masked lane $laneIdx is 0x${bits.toString(16)}")
        }
      }
      checkNear(
        memory.readVector(base + newM),
        Vector.fill(params.laneWidth)(0.0),
        absTolerance = 0.0,
        relTolerance = 0.0,
        clue = s"Softmax task $task newM"
      )
      checkNear(
        memory.readVector(base + m),
        Vector.fill(params.laneWidth)(0.0),
        absTolerance = 0.0,
        relTolerance = 0.0,
        clue = s"Softmax task $task m"
      )
      checkNear(
        memory.readVector(base + alpha),
        Vector.fill(params.laneWidth)(1.0),
        absTolerance = 0.03,
        relTolerance = 0.03,
        clue = s"Softmax task $task alpha"
      )
      checkNear(
        memory.readVector(base + tileSum),
        Vector.fill(params.laneWidth)(expectedTileSum),
        absTolerance = 0.15,
        relTolerance = 0.02,
        clue = s"Softmax task $task tileSum"
      )
      checkNear(
        memory.readVector(base + l),
        Vector.fill(params.laneWidth)(expectedTileSum),
        absTolerance = 0.15,
        relTolerance = 0.02,
        clue = s"Softmax task $task l"
      )
    }
  }

  private case class PeakOperator(
    name: String,
    op: Int,
    input: Float,
    expected: Float,
    minimumOpsPerCycle: Double
  )

  private object ArithmeticWorkload {
    val input = 0x000L
    val output = 0x100L
    val taskStride = 0x200L

    def program(operator: PeakOperator): Vector[KernelInst] = {
      val isMultiply = operator.op == 2
      val loads = if (isMultiply) {
        Vector(load("input", vb = 0, sel = 0, input))
      } else {
        Vector.tabulate(params.subRegBankCount) { copy =>
          load(s"input.$copy", vb = 1, sel = 0, input)
        }
      }
      loads ++ Vector.tabulate(arithmeticIterations) { iteration =>
        val source = if (isMultiply) 0 else 16 + iteration % params.subRegBankCount
        fp(s"${operator.name}.$iteration", operator.op, vb = 0,
          vrs2 = source, vrs1 = source)
      } ++
        Vector(store("output", sel = 1, vrs1 = 0, output))
    }

    def initialize(memory: UramModel, task: Int, operator: PeakOperator): Unit = {
      val base = task * taskStride
      memory.writeVector(base + input,
        Vector.fill(params.laneWidth)(floatBits(operator.input)))
    }

    def check(memory: UramModel, task: Int, operator: PeakOperator): Unit = {
      val base = task * taskStride
      checkNear(
        memory.readVector(base + output),
        Vector.fill(params.laneWidth)(operator.expected.toDouble),
        absTolerance = 0.0,
        relTolerance = 0.0,
        clue = s"FP ${operator.name} task $task"
      )
    }
  }

  private object MixedAddWorkload {
    val input = 0x000L
    val intOutput = 0x100L
    val fpOutput = 0x200L
    val taskStride = 0x300L
    val inputBits = floatBits(1.0f)
    val intExpected = (inputBits * 2) & u32Mask

    val program: Vector[KernelInst] =
      Vector.tabulate(params.subRegBankCount) { copy =>
        load(s"input.$copy", vb = 1, sel = 0, input)
      } ++ Vector.tabulate(mixedIterations) { iteration =>
        val fpSource = 16 + (2 * iteration) % params.subRegBankCount
        val intSource = 16 + (2 * iteration + 1) % params.subRegBankCount
        Vector(
          fp(s"fp.add.$iteration", op = 0, vb = 0, vrs2 = fpSource, vrs1 = fpSource),
          int(s"int.add.$iteration", op = 0x04, vb = 0, vrs2 = intSource, vrs1 = intSource)
        )
      }.flatten ++ Vector(
        store("int.output", sel = 1, vrs1 = 0, intOutput),
        fp("fp.add.check", op = 0, vb = 0, vrs2 = 16, vrs1 = 16),
        store("fp.output", sel = 2, vrs1 = 0, fpOutput)
      )

    def initialize(memory: UramModel, task: Int): Unit = {
      val base = task * taskStride
      memory.writeVector(base + input, Vector.fill(params.laneWidth)(inputBits))
    }

    def check(memory: UramModel, task: Int): Unit = {
      val base = task * taskStride
      checkNear(
        memory.readVector(base + fpOutput),
        Vector.fill(params.laneWidth)(2.0),
        absTolerance = 0.0,
        relTolerance = 0.0,
        clue = s"mixed FP add task $task"
      )
      memory.readVector(base + intOutput).zipWithIndex.foreach { case (actual, lane) =>
        assert(actual == intExpected,
          s"mixed Int add task $task lane $lane: got 0x${actual.toString(16)}, " +
            s"expected 0x${intExpected.toString(16)}")
      }
    }
  }

  private object MixedFpAddMulWorkload {
    val input = 0x000L
    val mulOutput = 0x100L
    val addOutput = 0x200L
    val taskStride = 0x300L
    val inputBits = floatBits(1.0f)

    val program: Vector[KernelInst] =
      Vector.tabulate(params.subRegBankCount) { copy =>
        load(s"input.$copy", vb = 1, sel = 0, input)
      } ++ Vector.tabulate(mixedIterations) { iteration =>
        val addSource = 16 + (2 * iteration) % params.subRegBankCount
        val mulSource = 16 + (2 * iteration + 1) % params.subRegBankCount
        Vector(
          fp(s"fp.add.$iteration", op = 0, vb = 0, vrs2 = addSource, vrs1 = addSource),
          fp(s"fp.mul.$iteration", op = 2, vb = 0, vrs2 = mulSource, vrs1 = mulSource)
        )
      }.flatten ++ Vector(
        store("mul.output", sel = 1, vrs1 = 0, mulOutput),
        fp("fp.add.check", op = 0, vb = 0, vrs2 = 16, vrs1 = 16),
        store("add.output", sel = 2, vrs1 = 0, addOutput)
      )

    def initialize(memory: UramModel, task: Int): Unit = {
      val base = task * taskStride
      memory.writeVector(base + input, Vector.fill(params.laneWidth)(inputBits))
    }

    def check(memory: UramModel, task: Int): Unit = {
      val base = task * taskStride
      checkNear(
        memory.readVector(base + mulOutput),
        Vector.fill(params.laneWidth)(1.0),
        absTolerance = 0.0,
        relTolerance = 0.0,
        clue = s"mixed FP mul task $task"
      )
      checkNear(
        memory.readVector(base + addOutput),
        Vector.fill(params.laneWidth)(2.0),
        absTolerance = 0.0,
        relTolerance = 0.0,
        clue = s"mixed FP add task $task"
      )
    }
  }

  private def tasks(testParams: VecParams, stride: Long): Vector[Task] =
    (for {
      d3 <- 0 until dim3Size
      d2 <- 0 until dim2Size
    } yield {
      val task = d3 * dim2Size + d2
      Task(base = task * stride, slotId = task % testParams.maxInflightBlock, d2, d3)
    }).toVector

  private def attentionTasks(workload: Workload): Vector[Task] =
    Vector.tabulate(taskCount / FlashAttentionEightRowTestSupport.RowsPerThread) { block =>
      Task(
        base = block * workload.layout.taskStride,
        slotId = block % params.maxInflightBlock,
        d2 = block % dim2Size,
        d3 = block / dim2Size,
        uramChannelStrides = workload.layout.uramChannelStrides
      )
    }

  it should "measure deterministic multi-task SiLU cycles with a 128B LSU" in {
    simulate(new VecGroup(params, groupId = 0)) { dut =>
      val memory = new UramModel(params)
      for (task <- 0 until taskCount) {
        SiluWorkload.initialize(memory, task)
      }

      val result = runWorkload(
        dut,
        params,
        SiluWorkload.program,
        tasks(params, SiluWorkload.taskStride),
        memory
      )

      for (task <- 0 until taskCount) {
        SiluWorkload.check(memory, task)
      }
      println(s"[FlexVec throughput] ${result.summary("SiLU-128B")} DIM2=$dim2Size DIM3=$dim3Size")
      assert(result.totalCycles <= siluCycleLimit,
        s"128B LSU SiLU throughput regressed: ${result.totalCycles} cycles, limit $siluCycleLimit")
    }
  }

  it should "compare eight-row D=128/256 attention against the one-row baseline" in {
    assert(LegacySoftmaxWorkload.program.length == 73)
    var legacyResult = Option.empty[RunResult]
    simulate(new VecGroup(params, groupId = 0)) { dut =>
      val memory = new UramModel(params)
      for (task <- 0 until taskCount) {
        LegacySoftmaxWorkload.initialize(memory, task)
      }

      val result = runWorkload(
        dut,
        params,
        LegacySoftmaxWorkload.program,
        tasks(params, LegacySoftmaxWorkload.taskStride),
        memory
      )

      for (task <- 0 until taskCount) {
        LegacySoftmaxWorkload.check(memory, task)
      }
      println(s"[FlexVec throughput] ${result.summary("attention-legacy-1row")} " +
        s"DIM2=$dim2Size DIM3=$dim3Size")
      assert(result.totalCycles <= attentionCycleLimit,
        s"128B LSU attention throughput regressed: ${result.totalCycles} cycles, limit $attentionCycleLimit")
      legacyResult = Some(result)
    }

    val baseline = legacyResult.get
    val baselineScores = taskCount.toLong * LegacySoftmaxWorkload.validLanes
    val baselineRate = baselineScores.toDouble / baseline.totalCycles

    Seq(128, 256).foreach { d =>
      val workload = Workload(d)
      val blockTasks = attentionTasks(workload)
      simulate(new VecGroup(params, groupId = 0)) { dut =>
        val memory = new UramModel(params)
        blockTasks.foreach(task => workload.initialize(memory, task.base))
        val result = runWorkload(
          dut,
          params,
          workload.program,
          blockTasks,
          memory
        )
        blockTasks.foreach(task => workload.check(memory, task.base, s"D=$d block=${task.d2}"))

        val expectedReads = blockTasks.length * workload.expectedReadRequestsPerTask
        val expectedWrites = blockTasks.length * workload.expectedWriteRequestsPerTask
        assert(result.uramReadRequests == expectedReads,
          s"D=$d issued ${result.uramReadRequests} reads, expected $expectedReads")
        assert(result.uramWriteRequests == expectedWrites,
          s"D=$d issued ${result.uramWriteRequests} writes, expected $expectedWrites")

        val rowElements = blockTasks.length.toLong * workload.rowElementsPerTask
        val rate = rowElements.toDouble / result.totalCycles
        val normalizedSpeedup = rate / baselineRate
        val twoGroupRate = rate * 2.0
        val bf16MatScoreRate = 16.0 * 8.0 / (d / 16.0)
        println(f"[FlexVec attention optimized] D=$d rows=$taskCount " +
          f"insts=${workload.program.length} maxClockHand=${workload.maxClockHandAge} " +
          f"cycles=${result.totalCycles} row-elements/cycle=$rate%.3f " +
          f"normalized-speedup=$normalizedSpeedup%.2fx " +
          f"two-group/mat-rate=$twoGroupRate%.3f/$bf16MatScoreRate%.3f")
        assert(normalizedSpeedup >= 4.0,
          f"D=$d normalized attention speedup regressed: $normalizedSpeedup%.2fx < 4.00x")
      }
    }
  }

  private val peakOperators = Seq(
    PeakOperator("add", op = 0, input = 1.0f, expected = 2.0f,
      minimumOpsPerCycle = 30.0),
    PeakOperator("sub", op = 1, input = 1.0f, expected = 0.0f,
      minimumOpsPerCycle = 30.0),
    PeakOperator("mul", op = 2, input = 1.0f, expected = 1.0f,
      minimumOpsPerCycle = 30.0)
  )

  peakOperators.foreach { operator =>
    it should s"measure sustained FP ${operator.name} throughput with large DIM2/DIM3 parallelism" in {
      simulate(new VecGroup(params, groupId = 0)) { dut =>
        val memory = new UramModel(params)
        for (task <- 0 until taskCount) {
          ArithmeticWorkload.initialize(memory, task, operator)
        }

        val result = runWorkload(
          dut,
          params,
          ArithmeticWorkload.program(operator),
          tasks(params, ArithmeticWorkload.taskStride),
          memory
        )

        for (task <- 0 until taskCount) {
          ArithmeticWorkload.check(memory, task, operator)
        }
        val scalarOps = taskCount.toLong * arithmeticIterations * params.laneWidth
        val opsPerCycle = scalarOps.toDouble / result.totalCycles
        val peakOpsPerCycle = params.laneWidth.toDouble /
          (if (operator.op == 2) params.multiplyRatio else params.fpAddSubRatio)
        println(f"[FlexVec FP peak] ${operator.name} DIM2=$dim2Size DIM3=$dim3Size " +
          f"scalarOps=$scalarOps cycles=${result.totalCycles} ops/cycle=$opsPerCycle%.3f " +
          f"theoretical=$peakOpsPerCycle%.1f utilization=${opsPerCycle / peakOpsPerCycle * 100}%.2f%%")
        assert(opsPerCycle >= operator.minimumOpsPerCycle,
          f"FP ${operator.name} throughput regressed: $opsPerCycle%.3f < ${operator.minimumOpsPerCycle}%.3f")
        assert(opsPerCycle <= peakOpsPerCycle,
          f"FP ${operator.name} exceeded the structural peak: $opsPerCycle%.3f > $peakOpsPerCycle%.3f")
      }
    }
  }

  it should "measure concurrent resident FP and integer add throughput" in {
    assert(MixedAddWorkload.program.length <= params.maxInstCount)
    simulate(new VecGroup(params, groupId = 0)) { dut =>
      val memory = new UramModel(params)
      for (task <- 0 until taskCount) {
        MixedAddWorkload.initialize(memory, task)
      }

      val result = runWorkload(
        dut,
        params,
        MixedAddWorkload.program,
        tasks(params, MixedAddWorkload.taskStride),
        memory
      )

      for (task <- 0 until taskCount) {
        MixedAddWorkload.check(memory, task)
      }
      val opsPerKind = taskCount.toLong * mixedIterations * params.laneWidth
      val fpOpsPerCycle = opsPerKind.toDouble / result.totalCycles
      val intOpsPerCycle = opsPerKind.toDouble / result.totalCycles
      val fpPeak = params.laneWidth.toDouble / params.fpAddSubRatio
      val intPeak = params.laneWidth.toDouble / params.integerRatio
      println(f"[FlexVec mixed peak] DIM2=$dim2Size DIM3=$dim3Size cycles=${result.totalCycles} " +
        f"FP-add=$fpOpsPerCycle%.3f/$fpPeak%.1f ops/cycle " +
        f"Int-add=$intOpsPerCycle%.3f/$intPeak%.1f ops/cycle " +
        f"combined=${fpOpsPerCycle + intOpsPerCycle}%.3f ops/cycle")
      assert(fpOpsPerCycle >= mixedMinimumOpsPerCycle,
        f"mixed FP add throughput regressed: $fpOpsPerCycle%.3f < $mixedMinimumOpsPerCycle%.3f")
      assert(intOpsPerCycle >= mixedMinimumOpsPerCycle,
        f"mixed Int add throughput regressed: $intOpsPerCycle%.3f < $mixedMinimumOpsPerCycle%.3f")
      assert(fpOpsPerCycle <= fpPeak,
        f"mixed FP add exceeded the structural peak: $fpOpsPerCycle%.3f > $fpPeak%.3f")
      assert(intOpsPerCycle <= intPeak,
        f"mixed Int add exceeded the structural peak: $intOpsPerCycle%.3f > $intPeak%.3f")
    }
  }

  it should "measure concurrent resident FP add and FP multiply throughput" in {
    assert(MixedFpAddMulWorkload.program.length <= params.maxInstCount)
    simulate(new VecGroup(params, groupId = 0)) { dut =>
      val memory = new UramModel(params)
      for (task <- 0 until taskCount) {
        MixedFpAddMulWorkload.initialize(memory, task)
      }

      val result = runWorkload(
        dut,
        params,
        MixedFpAddMulWorkload.program,
        tasks(params, MixedFpAddMulWorkload.taskStride),
        memory
      )

      for (task <- 0 until taskCount) {
        MixedFpAddMulWorkload.check(memory, task)
      }
      val opsPerKind = taskCount.toLong * mixedIterations * params.laneWidth
      val addOpsPerCycle = opsPerKind.toDouble / result.totalCycles
      val mulOpsPerCycle = opsPerKind.toDouble / result.totalCycles
      val addPeak = params.laneWidth.toDouble / params.fpAddSubRatio
      val mulPeak = params.laneWidth.toDouble / params.multiplyRatio
      println(f"[FlexVec mixed FP peak] DIM2=$dim2Size DIM3=$dim3Size cycles=${result.totalCycles} " +
        f"FP-add=$addOpsPerCycle%.3f/$addPeak%.1f ops/cycle " +
        f"FP-mul=$mulOpsPerCycle%.3f/$mulPeak%.1f ops/cycle " +
        f"combined=${addOpsPerCycle + mulOpsPerCycle}%.3f ops/cycle " +
        f"utilization=${addOpsPerCycle / addPeak * 100}%.2f%%")
      assert(addOpsPerCycle >= mixedFpMinimumOpsPerCycle,
        f"mixed FP add throughput regressed: $addOpsPerCycle%.3f < $mixedFpMinimumOpsPerCycle%.3f")
      assert(mulOpsPerCycle >= mixedFpMinimumOpsPerCycle,
        f"mixed FP mul throughput regressed: $mulOpsPerCycle%.3f < $mixedFpMinimumOpsPerCycle%.3f")
      assert(addOpsPerCycle <= addPeak,
        f"mixed FP add exceeded the structural peak: $addOpsPerCycle%.3f > $addPeak%.3f")
      assert(mulOpsPerCycle <= mulPeak,
        f"mixed FP mul exceeded the structural peak: $mulOpsPerCycle%.3f > $mulPeak%.3f")
    }
  }
}
