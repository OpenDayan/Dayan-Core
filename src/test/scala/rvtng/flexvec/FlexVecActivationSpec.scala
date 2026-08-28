package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import FlexVecTestBuilder._

class FlexVecActivationSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "FlexVec activation functions"

  private val params = VecParams(
    maxInstCount = 64,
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
  private val cycleLimit = 7200

  private object Silu {
    val input: Long = 0x000L
    val output: Long = 0x100L
    val taskStride: Long = 0x200L

    val kernel: KernelProgram = {
      val builder = new ClockHandsBuilder
      val x = builder.load("x", queue = 0, selector = 0, input)
      val negLog2E = builder.g2vBroadcast32(
        "const.-log2(e)", queue = 1, floatBits(-1.4426950408889634f))
      val scaled = builder.fpBinary(
        "-x*log2(e)", func5 = 2, queue = 0, x, negLog2E)
      val exp = builder.sfu("exp(-x)", queue = 0, op = 1, scaled)
      val one = builder.g2vBroadcast32("const.one", queue = 1, floatBits(1.0f))
      val denominator = builder.fpBinary(
        "one+exp(-x)", func5 = 0, queue = 0, exp, one)
      val sigmoid = builder.sfu("sigmoid", queue = 0, op = 5, denominator)
      val silu = builder.fpBinary("silu", func5 = 2, queue = 0, x, sigmoid)
      builder.store("output", selector = 1, silu, output)
      builder.result()
    }

    require(kernel.length == 9)

    def inputs(task: Int): Vector[Float] =
      Vector.tabulate(params.laneWidth) { lane =>
        -4.0f + ((lane + task) % 17) * 0.5f
      }

    def initialize(memory: UramModel, task: Int): Unit =
      memory.writeVector(task * taskStride + input, inputs(task).map(floatBits))

    def check(memory: UramModel, task: Int): Unit = {
      val expected = inputs(task).map { value =>
        val x = value.toDouble
        x / (1.0 + math.exp(-x))
      }
      checkNear(
        memory.readVector(task * taskStride + output),
        expected,
        absTolerance = 0.12,
        relTolerance = 0.15,
        clue = s"SiLU task $task")
    }
  }

  private val tasks = (for {
    d3 <- 0 until dim3Size
    d2 <- 0 until dim2Size
  } yield {
    val task = d3 * dim2Size + d2
    Task(
      base = task * Silu.taskStride,
      slotId = task % params.maxInflightBlock,
      d2 = d2,
      d3 = d3)
  }).toVector

  it should "run SiLU without loading constants from URAM" in {
    simulate(new VecGroup(params, groupId = 0)) { dut =>
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      val memory = new UramModel(params)
      for (task <- 0 until taskCount) Silu.initialize(memory, task)

      val result = runWorkload(dut, params, Silu.kernel, tasks, memory)

      for (task <- 0 until taskCount) Silu.check(memory, task)
      assert(result.uramReadRequests == taskCount * params.lsuBeatCount,
        "SiLU must read only x; -log2(e) and 1.0 come from instruction broadcasts")
      assert(result.uramWriteRequests == taskCount * params.lsuBeatCount)
      println(s"[FlexVec Activation] ${result.summary("SiLU-128B")} " +
        s"kernelInsts=${Silu.kernel.length} maxClockHand=${Silu.kernel.maxClockHandAge}")
      assert(result.totalCycles <= cycleLimit,
        s"SiLU throughput regressed: ${result.totalCycles} cycles, limit $cycleLimit")
    }
  }
}
