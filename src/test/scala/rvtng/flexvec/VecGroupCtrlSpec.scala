package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecGroupCtrlSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecGroupCtrl"

  private val params = VecParams(
    maxInstCount = 16,
    maxInflightBlock = 2,
    maxThreadCount = 2,
    maxVecGroup = 1,
    maxVecSubCore = 4,
    vecIntLatency = 3
  )

  private def dynamicPayload: BigInt = BigInt(1) << 40
  private def intAddRaw: BigInt =
    (BigInt("100001", 2) << 26) | (BigInt(0x04) << 7)
  private def sparseDynamicLoadRaw: BigInt =
    BigInt("011000", 2) << 26
  private def intAddWithBank3ThenBank0Raw: BigInt =
    intAddRaw | (BigInt(1) << 15)

  private def clearInputs(dut: VecGroupCtrl): Unit = {
    dut.io.groupId.poke(0.U)
    dut.io.taskIn.valid.poke(false.B)
    dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
    dut.io.taskResp.ready.poke(true.B)
    for (t <- 0 until params.maxThreadCount) {
      dut.io.instReq(t).ready.poke(false.B)
    }
    dut.io.instResp.poke(0.U.asTypeOf(Vec(params.instQueueBank, new VecInstFetchResp(params))))
    dut.io.issueReq.ready.poke(true.B)
    dut.io.issueResp.valid.poke(false.B)
    dut.io.issueResp.bits.poke(0.U.asTypeOf(new VecGroupIssueResp(params)))
    dut.io.scalarIssueReq.ready.poke(true.B)
    dut.io.scalarIssueResp.valid.poke(false.B)
    dut.io.scalarIssueResp.bits.poke(0.U.asTypeOf(new VecGroupScalarIssueResp(params)))
    dut.io.vectorScalarResp.valid.poke(false.B)
    dut.io.vectorScalarResp.bits.poke(0.U)
  }

  private def enqueueTask(dut: VecGroupCtrl, slotId: Int): Unit = {
    dut.io.taskIn.valid.poke(true.B)
    dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
    dut.io.taskIn.bits.slotId.poke(slotId.U)
    dut.io.taskIn.bits.startSlot.poke(slotId.U)
    dut.io.taskIn.bits.instCount.poke(1.U)
    dut.io.taskIn.bits.cmd.raw.poke(dynamicPayload.U)
    dut.io.taskIn.ready.expect(true.B)
    dut.clock.step()
    dut.io.taskIn.valid.poke(false.B)
  }

  private def waitFor(cond: => Boolean, dut: VecGroupCtrl, maxCycles: Int = 16): Unit = {
    var cycles = 0
    while (!cond && cycles < maxCycles) {
      dut.clock.step()
      cycles += 1
    }
    assert(cond, s"condition was not met within $maxCycles cycles")
  }

  private def feedInst(dut: VecGroupCtrl, thread: Int, instRaw: BigInt = intAddRaw): Unit = {
    waitFor(dut.io.instReq(thread).valid.peek().litToBoolean, dut)
    dut.io.instReq(thread).ready.poke(true.B)
    dut.clock.step()
    dut.io.instReq(thread).ready.poke(false.B)

    dut.io.instResp(0).dst(thread).poke(true.B)
    dut.io.instResp(0).inst.raw.poke(instRaw.U)
    dut.clock.step()
    dut.io.instResp.poke(0.U.asTypeOf(Vec(params.instQueueBank, new VecInstFetchResp(params))))
  }

  it should "derive scheduler latencies from the implemented ALU ratios" in {
    assert(FlexVecTiming.subCoreRfReadLatency == 4)
    assert(FlexVecTiming.shuffleResultLatency(params.laneWidth) == 2)
    assert(FlexVecTiming.aluResultLatencies(params) == Map(
      FlexVecALUGroup.MuxMinMaxCompareId -> 2,
      FlexVecALUGroup.FPAddSubId -> 6,
      FlexVecALUGroup.MultiplyId -> 6,
      FlexVecALUGroup.IntegerId -> 3,
      FlexVecALUGroup.SFUId -> 18,
      FlexVecALUGroup.ConvertId -> 3
    ))
    assert(FlexVecTiming.schedulerFixedLatencies(params).max == 18)

    val compatible = params.copy(
      muxMinMaxRatio = 2,
      fpAddSubRatio = 1,
      multiplyRatio = 1,
      integerRatio = 1,
      vecMuxLatency = 3,
      vecFpLatency = 5,
      vecMultiplyLatency = 5,
      vecIntLatency = 2
    )
    FlexVecTiming.requireSchedulerCompatible(compatible)

    val mismatches = Seq(
      params.copy(vecShuffleLatency = 3),
      params.copy(integerRatio = 1),
      params.copy(fpAddSubRatio = 1),
      params.copy(multiplyRatio = 1),
      params.copy(muxMinMaxRatio = 2)
    )
    mismatches.foreach { mismatch =>
      intercept[IllegalArgumentException] {
        FlexVecTiming.requireSchedulerCompatible(mismatch)
      }
    }
  }

  it should "hold vector issue for RF or ALU reservation conflicts" in {
    simulate(new VecGroupCtrl(params)) { dut =>
      clearInputs(dut)
      dut.io.issueReq.ready.poke(false.B)
      enqueueTask(dut, slotId = 0)
      enqueueTask(dut, slotId = 1)

      feedInst(dut, thread = 0)
      feedInst(dut, thread = 1)

      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.threadId.expect(0.U)
      dut.io.issueReq.bits.aluGroup.expect(VecGroupAluGroup.int)
      dut.io.issueReq.ready.poke(true.B)
      dut.clock.step()

      dut.io.issueReq.valid.expect(false.B)
      dut.clock.step()

      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.threadId.expect(1.U)
    }
  }

  it should "reserve RF banks at a delayed sparse issue's actual read cycles" in {
    simulate(new VecGroupCtrl(params)) { dut =>
      clearInputs(dut)
      dut.io.issueReq.ready.poke(false.B)
      enqueueTask(dut, slotId = 0)
      enqueueTask(dut, slotId = 1)

      feedInst(dut, thread = 0, instRaw = sparseDynamicLoadRaw)
      feedInst(dut, thread = 1, instRaw = intAddWithBank3ThenBank0Raw)

      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.threadId.expect(0.U)
      dut.io.issueReq.bits.issueDelay.expect(2.U)
      dut.io.issueReq.ready.poke(true.B)
      dut.clock.step()

      // Thread 1's second source would use bank 0 in both cycles occupied by
      // the delayed sparse request's two RF reads.
      dut.io.issueReq.valid.expect(false.B)
      dut.clock.step()
      dut.io.issueReq.valid.expect(false.B)
      dut.clock.step()

      dut.io.issueReq.valid.expect(true.B)
      dut.io.issueReq.bits.threadId.expect(1.U)
      dut.io.issueReq.bits.issueDelay.expect(0.U)
    }
  }
}
