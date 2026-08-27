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
  private val attentionMinimumElementsPerCycle = 2.7
  private val attentionMinimumGroupIpc = 0.65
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

  it should "sustain eight-row D=128/256 attention throughput" in {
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
        val groupIpc = workload.program.length.toDouble * blockTasks.length / result.totalCycles
        val twoGroupRate = rate * 2.0
        // One FlashAttention score participates in both QK and PV. NeoMat's
        // 16x8x16-BF16/cycle core peak therefore costs 2*D MACs per score.
        val bf16FlashMatScoreRate = 16.0 * 8.0 / (2.0 * d / 16.0)
        val matRateCoverage = twoGroupRate / bf16FlashMatScoreRate
        println(f"[FlexVec attention optimized] D=$d rows=$taskCount " +
          f"insts=${workload.program.length} maxClockHand=${workload.maxClockHandAge} " +
          f"cycles=${result.totalCycles} IPC/group=$groupIpc%.3f row-elements/cycle=$rate%.3f " +
          f"two-group/two-mat-peak=$twoGroupRate%.3f/$bf16FlashMatScoreRate%.3f " +
          f"coverage=${matRateCoverage * 100.0}%.1f%%")
        println(s"[FlexVec attention schedule] D=$d ${result.scheduleSummary}")
        println(s"[FlexVec attention ALU conflicts] D=$d ${result.aluConflictSummary}")
        assert(result.scheduleCount("Issue") == workload.program.length * blockTasks.length,
          s"D=$d PMU counted ${result.scheduleCount("Issue")} issues, expected " +
            s"${workload.program.length * blockTasks.length}")
        assert(rate >= attentionMinimumElementsPerCycle,
          f"D=$d attention throughput regressed: $rate%.3f < $attentionMinimumElementsPerCycle%.3f " +
            "row-elements/cycle")
        assert(groupIpc >= attentionMinimumGroupIpc,
          f"D=$d attention IPC regressed: $groupIpc%.3f < $attentionMinimumGroupIpc%.3f per group")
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
