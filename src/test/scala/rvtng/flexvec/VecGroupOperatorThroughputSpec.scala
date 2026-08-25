package rvtng.flexvec

import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import VecGroupThroughputTestSupport._

class VecGroupOperatorThroughputSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecGroup operator throughput"

  private val params = VecParams(
    maxInstCount = 128,
    maxInflightBlock = 4,
    maxThreadCount = 8,
    maxVecGroup = 1,
    maxVecSubCore = 4,
    laneWidth = 64,
    subRegLaneWidth = 16,
    lsuPortBytes = 128
  )

  private val taskCount = 16
  private val lsuWidths = Seq(32, 64, 128)
  private val siluBaselineCycles = Map(32 -> 1300, 64 -> 750, 128 -> 550)
  private val attentionBaselineCycles = Map(32 -> 8500, 64 -> 5400, 128 -> 4100)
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
    val taskStride = 0x1000L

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

  private object SoftmaxWorkload {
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
    val taskStride = 0x2000L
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

  private def tasks(testParams: VecParams, stride: Long): Vector[Task] =
    Vector.tabulate(taskCount) { task =>
      Task(base = task * stride, slotId = task % testParams.maxInflightBlock)
    }

  lsuWidths.foreach { lsuWidth =>
    it should s"measure deterministic multi-task SiLU cycles with a ${lsuWidth}B LSU" in {
      val testParams = params.copy(lsuPortBytes = lsuWidth)
      simulate(new VecGroup(testParams, groupId = 0)) { dut =>
        val memory = new UramModel(testParams)
        for (task <- 0 until taskCount) {
          SiluWorkload.initialize(memory, task)
        }

        val result = runWorkload(
          dut,
          testParams,
          SiluWorkload.program,
          tasks(testParams, SiluWorkload.taskStride),
          memory
        )

        for (task <- 0 until taskCount) {
          SiluWorkload.check(memory, task)
        }
        println(s"[FlexVec LSU width] ${result.summary(s"SiLU-${lsuWidth}B")}")
        assert(result.totalCycles <= siluBaselineCycles(lsuWidth),
          s"${lsuWidth}B LSU SiLU throughput regressed: ${result.totalCycles} cycles, " +
            s"baseline ${siluBaselineCycles(lsuWidth)}")
      }
    }
  }

  lsuWidths.foreach { lsuWidth =>
    it should s"measure deterministic multi-task attention cycles with a ${lsuWidth}B LSU" in {
      val testParams = params.copy(lsuPortBytes = lsuWidth)
      assert(SoftmaxWorkload.program.length == 73)
      simulate(new VecGroup(testParams, groupId = 0)) { dut =>
        val memory = new UramModel(testParams)
        for (task <- 0 until taskCount) {
          SoftmaxWorkload.initialize(memory, task)
        }

        val result = runWorkload(
          dut,
          testParams,
          SoftmaxWorkload.program,
          tasks(testParams, SoftmaxWorkload.taskStride),
          memory
        )

        for (task <- 0 until taskCount) {
          SoftmaxWorkload.check(memory, task)
        }
        println(s"[FlexVec LSU width] ${result.summary(s"attention-${lsuWidth}B")}")
        assert(result.totalCycles <= attentionBaselineCycles(lsuWidth),
          s"${lsuWidth}B LSU attention throughput regressed: ${result.totalCycles} cycles, " +
            s"baseline ${attentionBaselineCycles(lsuWidth)}")
      }
    }
  }
}
