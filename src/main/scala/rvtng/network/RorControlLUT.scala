package rvtng.network

import chisel3._
import chisel3.util._

object RorControlLUT {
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

  private def xorTagPath(n: Int, inputLane: Int, logicalOutputLane: Int): Seq[Assignment] = {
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

    require(
      lane == internalOutputLane,
      s"ROR route ended at internal output $lane, expected $internalOutputLane"
    )

    assignments.toSeq
  }

  private def calculateRorRoute(n: Int, offset: Int): Seq[Seq[Int]] = {
    require(isPow2(n), "N must be a power of two")
    require(n >= 2, "N must be at least 2")

    val numStages = log2Ceil(n)
    val switchesPerStage = n / 2
    val states = Array.fill(numStages, switchesPerStage)(-1)
    val realOffset = offset % n

    for (logicalOutputLane <- 0 until n) {
      val inputLane = (logicalOutputLane + realOffset) % n
      for ((stage, switchIdx, state) <- xorTagPath(n, inputLane, logicalOutputLane)) {
        val currentState = states(stage)(switchIdx)
        require(
          currentState == -1 || currentState == state,
          s"ROR route conflict at stage $stage switch $switchIdx"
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

  def apply(n: Int, amount: UInt): UInt = {
    require(isPow2(n), "RorControlLUT requires power-of-two N")
    require(n >= 2, "RorControlLUT requires N >= 2")

    val width = log2Ceil(n) * n
    val entries = (0 until n).map { offset =>
      offset.U -> statesToControlValue(calculateRorRoute(n, offset), n).U(width.W)
    }

    MuxLookup(amount, 0.U(width.W))(entries)
  }
}
