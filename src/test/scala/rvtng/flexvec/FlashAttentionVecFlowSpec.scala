package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import FlashAttentionEightRowTestSupport.Workload
import VecGroupThroughputTestSupport.{Task, UramModel, runWorkload}

class FlashAttentionVecFlowSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "FlashAttention eight-row FlexVec instruction flow"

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

  it should "execute eight rows without register spills for D=128 and D=256" in {
    simulate(new VecGroup(params, groupId = 0)) { dut =>
      Seq(128, 256).foreach { d =>
        dut.reset.poke(true.B)
        dut.clock.step(2)
        dut.reset.poke(false.B)
        withClue(s"D=$d: ") {
          val workload = Workload(d)
          assert(workload.maxClockHandAge < 16)
          assert(workload.program.length <= params.maxInstCount)
          assert(workload.instructionBreakdown.lsu == 3 * workload.layout.slices + 4)

        val memory = new UramModel(params)
        workload.initialize(memory, taskBase = 0L)
        val result = runWorkload(
          dut,
          params,
          workload.program,
          Vector(Task(
            base = 0L,
            slotId = 0,
            d2 = 0,
            d3 = 0,
            uramChannelStrides = workload.layout.uramChannelStrides)),
          memory,
          maxCycles = 100000
        )

        workload.check(memory, taskBase = 0L, clue = s"D=$d")
        assert(result.uramReadRequests == workload.expectedReadRequestsPerTask,
          s"D=$d issued ${result.uramReadRequests} reads; expected only the algorithmic " +
            s"${workload.expectedReadRequestsPerTask}")
        assert(result.uramWriteRequests == workload.expectedWriteRequestsPerTask,
          s"D=$d issued ${result.uramWriteRequests} writes; expected only P and final M/L commits " +
            s"(${workload.expectedWriteRequestsPerTask})")
        }
      }
    }
  }
}
