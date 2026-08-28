package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import FlexVecTestBuilder._

class FlexVecAttentionSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "FlexVec Online-Softmax Attention"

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

  private val rowsPerThread = 8
  private val elemsPerRowSlice = 8
  private val rowCount = 64 * 4
  private val minimumScoresPerCyclePerGroup = 2.7
  private val minimumGroupIpc = 0.65

  private final case class Layout(d: Int) {
    require(d == 128 || d == 256)
    require(d % elemsPerRowSlice == 0)

    val rowBytes: Long = d * 4L
    val score: Long = 0L
    val m: Long = rowsPerThread * rowBytes
    val l: Long = m + 0x100L
    val taskStride: Long = if (d == 128) 0x2000L else 0x4000L
    val slices: Int = d / elemsPerRowSlice
    val uramChannelStrides: Vector[Long] =
      Vector(rowBytes, 32L, 32L, 32L)
  }

  private final case class InstructionBreakdown(
    loads: Int,
    stores: Int,
    max: Int,
    add: Int,
    subtract: Int,
    multiply: Int,
    shuffle: Int,
    eru: Int
  ) {
    val lsu: Int = loads + stores
    val total: Int = lsu + max + add + subtract + multiply + shuffle + eru
  }

  private final case class Workload(d: Int) {
    val layout = Layout(d)
    private val builder = new ClockHandsBuilder

    val kernel: KernelProgram = {
      var rowMax = builder.load("max.score.0", queue = 0, selector = 0, layout.score)
      for (slice <- 1 until layout.slices) {
        val score = builder.load(
          s"max.score.$slice",
          queue = 0,
          selector = 0,
          layout.score + slice * elemsPerRowSlice * 4L)
        rowMax = builder.fpBinary(s"max.scan.$slice", func5 = 4, queue = 0, rowMax, score)
      }
      for (amount <- Seq(4, 2, 1)) {
        val peer = builder.shuffleXor(s"max.shuffle.$amount", queue = 1, rowMax, amount)
        rowMax = builder.fpBinary(s"max.reduce.$amount", func5 = 4, queue = 0, rowMax, peer)
      }

      val oldM = builder.load("state.m", queue = 1, selector = 1, layout.m)
      val newM = builder.fpBinary("state.new.m", func5 = 4, queue = 1, rowMax, oldM)

      var tileSum = Option.empty[ClockReg]
      for (slice <- 0 until layout.slices) {
        val address = layout.score + slice * elemsPerRowSlice * 4L
        val score = builder.load(s"prob.score.$slice", queue = 0, selector = 0, address)
        val centered = builder.fpBinary(
          s"prob.center.$slice", func5 = 1, queue = 0, score, newM)
        val probability = builder.eru(s"prob.exp2.$slice", queue = 0, op = 0, centered)
        builder.store(s"prob.store.$slice", selector = 0, probability, address)
        tileSum = Some(tileSum.fold(probability) { sum =>
          builder.fpBinary(s"sum.scan.$slice", func5 = 0, queue = 0, sum, probability)
        })
      }

      var reducedSum = tileSum.get
      for (amount <- Seq(4, 2, 1)) {
        val peer = builder.shuffleXor(s"sum.shuffle.$amount", queue = 1, reducedSum, amount)
        reducedSum = builder.fpBinary(s"sum.reduce.$amount", func5 = 0, queue = 0, reducedSum, peer)
      }

      val alphaDelta = builder.fpBinary(
        "state.alpha.delta", func5 = 1, queue = 0, oldM, newM)
      val alpha = builder.eru("state.alpha", queue = 0, op = 0, alphaDelta)
      val oldL = builder.load("state.l", queue = 1, selector = 1, layout.l)
      val scaledOldL = builder.fpBinary(
        "state.alpha.old.l", func5 = 2, queue = 0, alpha, oldL)
      val newL = builder.fpBinary(
        "state.new.l", func5 = 0, queue = 0, scaledOldL, reducedSum)
      builder.store("state.commit.l", selector = 1, newL, layout.l)
      builder.store("state.commit.m", selector = 1, newM, layout.m)

      builder.result()
    }

    val instructionBreakdown = InstructionBreakdown(
      loads = 2 * layout.slices + 2,
      stores = layout.slices + 2,
      max = layout.slices + 3,
      add = layout.slices + 3,
      subtract = layout.slices + 1,
      multiply = 1,
      shuffle = 6,
      eru = layout.slices + 1
    )
    val expectedReadRequestsPerTask: Int = 4 * layout.slices + 4
    val expectedWriteRequestsPerTask: Int = 2 * layout.slices + 4
    val scoresPerTask: Int = rowsPerThread * d

    require(kernel.length == 7 * layout.slices + 19)
    require(kernel.length == instructionBreakdown.total)

    private def oldM(row: Int): Float = (row % 3) match {
      case 0 => -1.0f
      case 1 => 0.0f
      case _ => 1.0f
    }

    private def oldL(row: Int): Float = row + 1.0f

    private def score(row: Int, column: Int): Float =
      -((row + column) % 4).toFloat

    def initialize(memory: UramModel, taskBase: Long): Unit = {
      for {
        row <- 0 until rowsPerThread
        chunk <- 0 until d / 64
      } {
        val values = Vector.tabulate(64) { lane =>
          floatBits(score(row, chunk * 64 + lane))
        }
        memory.writeVector(
          taskBase + layout.score + row * layout.rowBytes + chunk * 256L,
          values)
      }
      memory.writeVector(taskBase + layout.m,
        Vector.tabulate(64)(lane => floatBits(oldM(lane / elemsPerRowSlice))))
      memory.writeVector(taskBase + layout.l,
        Vector.tabulate(64)(lane => floatBits(oldL(lane / elemsPerRowSlice))))
    }

    def check(memory: UramModel, taskBase: Long, clue: String): Unit = {
      for {
        row <- 0 until rowsPerThread
        chunk <- 0 until d / 64
      } {
        memory.readVector(taskBase + layout.score + row * layout.rowBytes + chunk * 256L)
          .zipWithIndex.foreach { case (bits, lane) =>
            val column = chunk * 64 + lane
            val newM = math.max(0.0f, oldM(row))
            val expected = math.pow(2.0, score(row, column) - newM).toFloat
            checkNear(Seq(bits), Seq(expected.toDouble), 0.035, 0.0,
              s"$clue probability row=$row column=$column")
          }
      }

      val expectedM = Vector.tabulate(64) { lane =>
        math.max(0.0f, oldM(lane / elemsPerRowSlice))
      }
      val expectedL = Vector.tabulate(64) { lane =>
        val row = lane / elemsPerRowSlice
        val newM = expectedM(lane)
        val alpha = math.pow(2.0, oldM(row) - newM).toFloat
        val periodSum = (1.0 + 0.5 + 0.25 + 0.125).toFloat
        alpha * oldL(row) + (d / 4) * periodSum * math.pow(2.0, -newM).toFloat
      }
      checkNear(memory.readVector(taskBase + layout.m), expectedM.map(_.toDouble),
        0.0, 0.0, s"$clue m")
      checkNear(memory.readVector(taskBase + layout.l), expectedL.map(_.toDouble),
        0.8, 0.0, s"$clue l")
    }
  }

  private def tasks(workload: Workload): Vector[Task] =
    Vector.tabulate(rowCount / rowsPerThread) { block =>
      Task(
        base = block * workload.layout.taskStride,
        slotId = block % params.maxInflightBlock,
        d2 = block % 64,
        d3 = block / 64,
        uramChannelStrides = workload.layout.uramChannelStrides)
    }

  it should "run spill-free D=128 and D=256 Online-Softmax with throughput checks" in {
    simulate(new VecGroup(params, groupId = 0)) { dut =>
      Seq(128, 256).foreach { d =>
        dut.reset.poke(true.B)
        dut.clock.step(2)
        dut.reset.poke(false.B)

        withClue(s"D=$d: ") {
          val workload = Workload(d)
          val blockTasks = tasks(workload)
          val memory = new UramModel(params)
          blockTasks.foreach(task => workload.initialize(memory, task.base))

          val result = runWorkload(
            dut,
            params,
            workload.kernel,
            blockTasks,
            memory,
            maxCycles = 200000)

          blockTasks.foreach(task =>
            workload.check(memory, task.base, s"D=$d task=${task.d2}/${task.d3}"))
          assert(result.uramReadRequests ==
            blockTasks.length * workload.expectedReadRequestsPerTask)
          assert(result.uramWriteRequests ==
            blockTasks.length * workload.expectedWriteRequestsPerTask)

          val scoreCount = blockTasks.length.toLong * workload.scoresPerTask
          val scoresPerCyclePerGroup = scoreCount.toDouble / result.totalCycles
          val groupIpc = result.ipc
          println(f"[FlexVec Attention] D=$d insts=${workload.kernel.length} " +
            f"maxClockHand=${workload.kernel.maxClockHandAge} cycles=${result.totalCycles} " +
            f"IPC/group=$groupIpc%.3f Scores/(Cycle*Group)=$scoresPerCyclePerGroup%.3f")
          println(s"[FlexVec Attention schedule] D=$d ${result.scheduleSummary}")
          println(s"[FlexVec Attention ALU conflicts] D=$d ${result.aluConflictSummary}")

          assert(scoresPerCyclePerGroup >= minimumScoresPerCyclePerGroup,
            f"D=$d attention throughput regressed: $scoresPerCyclePerGroup%.3f < " +
              f"$minimumScoresPerCyclePerGroup%.3f Scores/(Cycle*Group)")
          assert(groupIpc >= minimumGroupIpc,
            f"D=$d attention IPC regressed: $groupIpc%.3f < $minimumGroupIpc%.3f")
        }
      }
    }
  }
}
