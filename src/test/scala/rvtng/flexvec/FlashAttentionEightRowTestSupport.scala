package rvtng.flexvec

import scala.collection.mutable

import VecGroupThroughputTestSupport.{KernelInst, UramModel}

private[flexvec] object FlashAttentionEightRowTestSupport {
  val RowsPerThread = 8
  val ElemsPerRowSlice = 8

  private val fpAdd = 0
  private val fpSub = 1
  private val fpMul = 2
  private val fpMax = 4

  final case class Layout(d: Int) {
    require(d == 128 || d == 256)
    require(d % ElemsPerRowSlice == 0)

    val rowBytes: Long = d * 4L
    val score: Long = 0L
    val m: Long = RowsPerThread * rowBytes
    val l: Long = m + 0x100L
    val taskStride: Long = if (d == 128) 0x2000L else 0x4000L
    val slices: Int = d / ElemsPerRowSlice
    val uramChannelStrides: Vector[Long] =
      Vector(rowBytes, 32L, 32L, 32L)
  }

  final case class InstructionBreakdown(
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

  final case class Workload(d: Int) {
    val layout = Layout(d)
    private val builder = new ClockHandsBuilder

    val program: Vector[KernelInst] = {
      var rowMax = builder.load("max.score.0", queue = 0, selector = 0, layout.score)
      for (slice <- 1 until layout.slices) {
        val score = builder.load(
          s"max.score.$slice", queue = 0, selector = 0,
          layout.score + slice * ElemsPerRowSlice * 4L)
        rowMax = builder.fpBinary(s"max.scan.$slice", fpMax, queue = 0, rowMax, score)
      }
      for (amount <- Seq(4, 2, 1)) {
        val peer = builder.shuffleXor(s"max.shuffle.$amount", queue = 1, rowMax, amount)
        rowMax = builder.fpBinary(s"max.reduce.$amount", fpMax, queue = 0, rowMax, peer)
      }

      val oldM = builder.load("state.m", queue = 1, selector = 1, layout.m)
      val newM = builder.fpBinary("state.new.m", fpMax, queue = 1, rowMax, oldM)

      var tileSum = Option.empty[ClockReg]
      for (slice <- 0 until layout.slices) {
        val address = layout.score + slice * ElemsPerRowSlice * 4L
        val score = builder.load(s"prob.score.$slice", queue = 0, selector = 0, address)
        val centered = builder.fpBinary(
          s"prob.center.$slice", fpSub, queue = 0, score, newM)
        val probability = builder.eru(
          s"prob.exp2.$slice", queue = 0, op = 0, centered)
        builder.store(s"prob.store.$slice", selector = 0, probability, address)
        tileSum = Some(tileSum.fold(probability) { sum =>
          builder.fpBinary(s"sum.scan.$slice", fpAdd, queue = 0, sum, probability)
        })
      }

      var reducedSum = tileSum.get
      for (amount <- Seq(4, 2, 1)) {
        val peer = builder.shuffleXor(s"sum.shuffle.$amount", queue = 1, reducedSum, amount)
        reducedSum = builder.fpBinary(s"sum.reduce.$amount", fpAdd, queue = 0, reducedSum, peer)
      }

      val alphaDelta = builder.fpBinary(
        "state.alpha.delta", fpSub, queue = 0, oldM, newM)
      val alpha = builder.eru("state.alpha", queue = 0, op = 0, alphaDelta)
      val oldL = builder.load("state.l", queue = 1, selector = 1, layout.l)
      val scaledOldL = builder.fpBinary(
        "state.alpha.old.l", fpMul, queue = 0, alpha, oldL)
      val newL = builder.fpBinary(
        "state.new.l", fpAdd, queue = 0, scaledOldL, reducedSum)
      builder.store("state.commit.l", selector = 1, newL, layout.l)
      builder.store("state.commit.m", selector = 1, newM, layout.m)

      builder.result()
    }

    val maxClockHandAge: Int = builder.maxSourceAge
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
    val scoresPerTask: Int = RowsPerThread * d

    require(program.length == 7 * layout.slices + 19)
    require(program.length == instructionBreakdown.total)
    require(program.forall(inst => !inst.name.contains("spill") && !inst.name.contains("reload")))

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
        row <- 0 until RowsPerThread
        chunk <- 0 until d / 64
      } {
        val values = Vector.tabulate(64) { lane =>
          floatBits(score(row, chunk * 64 + lane))
        }
        memory.writeVector(taskBase + layout.score + row * layout.rowBytes + chunk * 256L, values)
      }
      memory.writeVector(taskBase + layout.m,
        Vector.tabulate(64)(lane => floatBits(oldM(lane / ElemsPerRowSlice))))
      memory.writeVector(taskBase + layout.l,
        Vector.tabulate(64)(lane => floatBits(oldL(lane / ElemsPerRowSlice))))
    }

    def check(memory: UramModel, taskBase: Long, clue: String): Unit = {
      for {
        row <- 0 until RowsPerThread
        chunk <- 0 until d / 64
      } {
        memory.readVector(taskBase + layout.score + row * layout.rowBytes + chunk * 256L)
          .zipWithIndex.foreach { case (bits, lane) =>
            val column = chunk * 64 + lane
            val newM = math.max(0.0f, oldM(row))
            val expected = math.pow(2.0, score(row, column) - newM).toFloat
            expectNear(bitsFloat(bits), expected, 0.035f,
              s"$clue probability row=$row column=$column")
          }
      }

      val expectedM = Vector.tabulate(64) { lane =>
        math.max(0.0f, oldM(lane / ElemsPerRowSlice))
      }
      val expectedL = Vector.tabulate(64) { lane =>
        val row = lane / ElemsPerRowSlice
        val newM = expectedM(lane)
        val alpha = math.pow(2.0, oldM(row) - newM).toFloat
        val periodSum = (1.0 + 0.5 + 0.25 + 0.125).toFloat
        alpha * oldL(row) + (d / 4) * periodSum * math.pow(2.0, -newM).toFloat
      }
      memory.readVector(taskBase + layout.m).zip(expectedM).zipWithIndex.foreach {
        case ((bits, expected), lane) =>
          expectNear(bitsFloat(bits), expected, 0.0f, s"$clue m lane=$lane")
      }
      memory.readVector(taskBase + layout.l).zip(expectedL).zipWithIndex.foreach {
        case ((bits, expected), lane) =>
          expectNear(bitsFloat(bits), expected, 0.8f, s"$clue l lane=$lane")
      }
    }
  }

  private final case class ClockReg(queue: Int, hand: Int)

  private final class ClockHandsBuilder {
    private val head = Array(0, 0)
    private val instructions = mutable.ArrayBuffer.empty[KernelInst]
    private var observedMaxSourceAge = 0
    def maxSourceAge: Int = observedMaxSourceAge

    private def source(reg: ClockReg): Int = {
      val age = head(reg.queue) - reg.hand
      require(age >= 0 && age < 16,
        s"Clock-Hands source age $age exceeds queue ${reg.queue} range at instruction ${instructions.length}")
      observedMaxSourceAge = math.max(observedMaxSourceAge, age)
      reg.queue * 16 + age
    }

    private def write(queue: Int, inst: => KernelInst): ClockReg = {
      require(queue == 0 || queue == 1)
      instructions += inst
      head(queue) += 1
      ClockReg(queue, head(queue))
    }

    def load(name: String, queue: Int, selector: Int, address: Long): ClockReg =
      write(queue, KernelInst(name, raw(0x10,
        (BigInt(queue) << 25) | (BigInt(selector & 3) << 15)), address))

    def store(name: String, selector: Int, value: ClockReg, address: Long): Unit =
      instructions += KernelInst(name, raw(0x11,
        (BigInt(selector & 3) << 20) | (BigInt(source(value)) << 15)), address)

    def fpBinary(
      name: String,
      func5: Int,
      queue: Int,
      left: ClockReg,
      right: ClockReg
    ): ClockReg = write(queue, KernelInst(name, raw(0x22,
      (BigInt(queue) << 25) |
        (BigInt(source(right)) << 20) |
        (BigInt(source(left)) << 15) |
        (BigInt(func5 & 0x1f) << 10))))

    def shuffleXor(name: String, queue: Int, value: ClockReg, amount: Int): ClockReg =
      write(queue, KernelInst(name, raw(0x1f,
        (BigInt(queue) << 25) | (BigInt(source(value)) << 15)), amount))

    def eru(name: String, queue: Int, op: Int, value: ClockReg): ClockReg =
      write(queue, KernelInst(name, raw(0x20,
        (BigInt(queue) << 25) |
          (BigInt(0x02) << 20) |
          (BigInt(1) << 17) |
          (BigInt(op & 0x1f) << 12) |
          (BigInt(source(value)) << 7))))

    def result(): Vector[KernelInst] = instructions.toVector
  }

  private def raw(op6: Int, body: BigInt = 0): BigInt =
    (BigInt(op6 & 0x3f) << 26) | body

  private def floatBits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL)

  private def bitsFloat(bits: BigInt): Float =
    java.lang.Float.intBitsToFloat((bits & 0xffffffffL).toInt)

  private def expectNear(actual: Float, expected: Float, tolerance: Float, clue: String): Unit = {
    require(java.lang.Float.isFinite(actual), s"$clue is not finite: $actual")
    require(math.abs(actual - expected) <= tolerance,
      s"$clue: got $actual, expected $expected +/- $tolerance")
  }
}
