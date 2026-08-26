package rvtng.network

import chisel3._
import chisel3.util._
import rvtng.utils.ROMWrapper

object ButterFlyControlLUT {
  private type Assignment = (Int, Int, Int)

  private def isPow2(value: Int): Boolean =
    value > 0 && (value & (value - 1)) == 0

  private def inversePerfectShuffle(j: Int, m: Int): Int =
    (j >> 1) | ((j & 1) << (m - 1))

  private def bitReverse(value: Int, width: Int): Int = {
    var v = value
    var result = 0
    for (_ <- 0 until width) {
      result = (result << 1) | (v & 1)
      v = v >> 1
    }
    result
  }

  private def butterflyWireGroups(n: Int, stage: Int): Seq[(Int, Int, Int)] = {
    val groups = scala.collection.mutable.ArrayBuffer.empty[(Int, Int, Int)]

    def visit(size: Int, stageStart: Int, switchStart: Int): Unit = {
      if (size != 2) {
        if (stageStart == stage) {
          groups += ((switchStart * 2, size, log2Ceil(size)))
        }
        visit(size / 2, stageStart + 1, switchStart)
        visit(size / 2, stageStart + 1, switchStart + size / 4)
      }
    }

    visit(n, 0, 0)
    groups.toSeq
  }

  private def nextStageInputLane(n: Int, stage: Int, outputLane: Int): Int = {
    butterflyWireGroups(n, stage)
      .collectFirst {
        case (start, size, logSize) if start <= outputLane && outputLane < start + size =>
          start + inversePerfectShuffle(outputLane - start, logSize)
      }
      .getOrElse {
        throw new IllegalArgumentException(s"lane $outputLane is not in any wire group for stage $stage")
      }
  }

  private def routePath(n: Int, inputLane: Int, logicalOutputLane: Int): Seq[Assignment] = {
    val numStages = log2Ceil(n)
    val tag = inputLane ^ logicalOutputLane
    val internalOutputLane = bitReverse(logicalOutputLane, numStages)
    var lane = inputLane
    val assignments = scala.collection.mutable.ArrayBuffer.empty[Assignment]

    for (stage <- 0 until numStages) {
      val state = (tag >> stage) & 1
      val switchIdx = lane / 2
      val inputPort = lane & 1
      val outputPort = inputPort ^ state
      val stageOutputLane = switchIdx * 2 + outputPort
      assignments += ((stage, switchIdx, state))

      lane =
        if (stage == numStages - 1) stageOutputLane
        else nextStageInputLane(n, stage, stageOutputLane)
    }

    require(lane == internalOutputLane, s"route ended at internal output $lane, expected $internalOutputLane")
    assignments.toSeq
  }

  private def calculateRoute(n: Int, routes: Seq[(Int, Int)]): Seq[Seq[Int]] = {
    val numStages = log2Ceil(n)
    val switchesPerStage = n / 2
    val states = Array.fill(numStages, switchesPerStage)(-1)

    for ((inputLane, logicalOutputLane) <- routes) {
      for ((stage, switchIdx, state) <- routePath(n, inputLane, logicalOutputLane)) {
        val currentState = states(stage)(switchIdx)
        require(
          currentState == -1 || currentState == state,
          s"route conflict at stage $stage switch $switchIdx"
        )
        states(stage)(switchIdx) = state
      }
    }

    states.map(_.map(state => if (state < 0) 0 else state).toSeq).toSeq
  }

  private def statesToControlValue(states: Seq[Seq[Int]], n: Int): BigInt = {
    var value = BigInt(0)
    for {
      stage <- states.indices
      switchIdx <- states(stage).indices
    } {
      val state = states(stage)(switchIdx)
      val bitOffset = 2 * (stage * (n / 2) + switchIdx)
      value |= BigInt(state) << bitOffset
    }
    value
  }

  private def controlValue(n: Int, routes: Seq[(Int, Int)]): BigInt =
    statesToControlValue(calculateRoute(n, routes), n)

  private def requireLaneCount(n: Int): Unit = {
    require(isPow2(n), "ButterFlyControlLUT requires power-of-two N")
    require(n >= 2, "ButterFlyControlLUT requires N >= 2")
  }

  private def repeatedSwitchControl(n: Int, amount: Int, broadcast: Boolean): BigInt = {
    val broadcastBit = if (broadcast) 2 else 0
    val states = Seq.tabulate(log2Ceil(n)) { stage =>
      Seq.fill(n / 2)(broadcastBit | ((amount >> stage) & 1))
    }
    statesToControlValue(states, n)
  }

  def apply(n: Int, opcode: UInt, amount: UInt): (UInt, Bool) = {
    requireLaneCount(n)

    val amountWidth = log2Ceil(n)
    require(opcode.getWidth == 3, s"Shuffle opcode must be 3 bits, got ${opcode.getWidth}")
    require(amount.getWidth == amountWidth,
      s"Shuffle amount must be $amountWidth bits, got ${amount.getWidth}")

    val controlWidth = amountWidth * n
    val rowWidth = controlWidth + 1
    val depth = 1 << (opcode.getWidth + amountWidth)
    val contents = Array.fill[Option[BigInt]](depth)(None)

    def set(op: Int, value: Int, control: BigInt, decompress: Boolean = false): Unit = {
      val addr = (op << amountWidth) | value
      val mode = if (decompress) BigInt(1) << controlWidth else BigInt(0)
      contents(addr) = Some(mode | control)
    }

    for (value <- 0 until n) {
      val xorControl = repeatedSwitchControl(n, value, broadcast = false)
      val rorRoutes = (0 until n).map { logicalOutputLane =>
        ((logicalOutputLane + value) % n, logicalOutputLane)
      }
      val rorControl = controlValue(n, rorRoutes)
      val broadcastControl = repeatedSwitchControl(n, value, broadcast = true)
      for (op <- Seq(0, 1)) set(op, value, xorControl)
      for (op <- Seq(2, 3)) set(op, value, rorControl)
      for (op <- Seq(4, 5)) set(op, value, broadcastControl)
    }

    val groupSizes = Iterator.iterate(2)(_ * 2).takeWhile(_ < n).toSeq
    groupSizes.foreach { groupSize =>
      val p = log2Ceil(groupSize)
      val compressRoutes = (0 until n / groupSize).map { logicalOutputLane =>
        (logicalOutputLane * groupSize, logicalOutputLane)
      }
      val compressControl = controlValue(n, compressRoutes)
      for (op <- Seq(6, 7)) set(op, p, compressControl)

      val decompressRoutes = (0 until n / groupSize).map { logicalInputLane =>
        (
          bitReverse(logicalInputLane, amountWidth),
          bitReverse(logicalInputLane * groupSize, amountWidth)
        )
      }
      val decompressControl = controlValue(n, decompressRoutes)
      for (op <- Seq(6, 7)) set(op, n / 2 + p, decompressControl, decompress = true)
    }

    val rom = Module(new ROMWrapper(s"shuffle_$n", depth, rowWidth, contents.toSeq))
    rom.io.addr := Cat(opcode, amount)
    (rom.io.data(controlWidth - 1, 0), rom.io.data(controlWidth))
  }
}
