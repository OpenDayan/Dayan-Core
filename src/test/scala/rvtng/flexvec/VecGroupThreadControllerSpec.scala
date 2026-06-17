package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecGroupThreadControllerSpec extends AnyFlatSpec with ChiselSim {
  behavior of "VecGroupThreadController"

  private val params = VecParams(
    maxInstCount = 16,
    maxInflightBlock = 2,
    maxThreadCount = 4,
    maxVecGroup = 1,
    maxVecSubCore = 4
  )

  private def vforkPayload(pro0: Int, pro1: Int, loop: Int, epi1: Int, epi0: Int): BigInt =
    BigInt(epi0 & 0xff) << 32 |
      BigInt(epi1 & 0xff) << 24 |
      BigInt(loop & 0xff) << 16 |
      BigInt(pro1 & 0xff) << 8 |
      BigInt(pro0 & 0xff)

  private def clearInputs(dut: VecGroupThreadController): Unit = {
    dut.io.taskIn.valid.poke(false.B)
    dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
    dut.io.taskResp.ready.poke(true.B)
    dut.io.instReq.ready.poke(true.B)
    dut.io.instResp.poke(0.U.asTypeOf(Vec(params.instQueueBank, new VecInstFetchResp(params))))
    dut.io.issueReq.ready.poke(true.B)
    dut.io.issueResp.valid.poke(false.B)
    dut.io.issueResp.bits.poke(0.U.asTypeOf(new VecGroupIssueResp(params)))
    dut.io.scalarIssueReq.ready.poke(true.B)
    dut.io.scalarIssueResp.valid.poke(false.B)
    dut.io.scalarIssueResp.bits.poke(0.U.asTypeOf(new VecGroupScalarIssueResp(params)))
  }

  private def enqueueTask(dut: VecGroupThreadController): Unit = {
    dut.io.taskIn.valid.poke(true.B)
    dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
    dut.io.taskIn.bits.slotId.poke(1.U)
    dut.io.taskIn.bits.startSlot.poke(4.U)
    dut.io.taskIn.bits.instCount.poke(5.U)
    dut.io.taskIn.bits.cmd.raw.poke(vforkPayload(pro0 = 1, pro1 = 2, loop = 3, epi1 = 4, epi0 = 5).U)
    dut.io.taskIn.bits.csr.dim0.poke(0.U)
    dut.io.taskIn.bits.csr.dim1.poke(0.U)
    dut.io.taskIn.ready.expect(true.B)
    dut.clock.step()
    dut.io.taskIn.valid.poke(false.B)
  }

  private def enqueueDynamicScalarTask(dut: VecGroupThreadController): Unit = {
    dut.io.taskIn.valid.poke(true.B)
    dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
    dut.io.taskIn.bits.slotId.poke(0.U)
    dut.io.taskIn.bits.startSlot.poke(0.U)
    dut.io.taskIn.bits.instCount.poke(1.U)
    dut.io.taskIn.bits.cmd.raw.poke((BigInt(1) << 40).U)
    dut.io.taskIn.ready.expect(true.B)
    dut.clock.step()
    dut.io.taskIn.valid.poke(false.B)
  }

  private def vectorLoadRaw: BigInt =
    BigInt("010000", 2) << 26

  private def waitFor(cond: => Boolean, dut: VecGroupThreadController, maxCycles: Int = 16): Unit = {
    var cycles = 0
    while (!cond && cycles < maxCycles) {
      dut.clock.step()
      cycles += 1
    }
    assert(cond, s"condition was not met within $maxCycles cycles")
  }

  private def driveInst(dut: VecGroupThreadController, pc: Int, ptr: Int): Unit = {
    waitFor(dut.io.instReq.valid.peek().litToBoolean, dut)
    dut.io.instReq.valid.expect(true.B)
    dut.io.instReq.bits.ptr.expect(ptr.U)
    dut.io.instReq.bits.src(0).expect(true.B)
    dut.clock.step()

    dut.io.instResp(0).dst(0).poke(true.B)
    dut.io.instResp(0).inst.raw.poke((BigInt(0x84000000L) | BigInt(pc)).U)
    dut.io.instResp(0).inst.data.poke(pc.U)
    dut.clock.step()
    dut.io.instResp.poke(0.U.asTypeOf(Vec(params.instQueueBank, new VecInstFetchResp(params))))

    waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
    dut.io.issueReq.valid.expect(true.B)
    dut.io.issueReq.bits.threadId.expect(0.U)
    dut.io.issueReq.bits.slotId.expect(1.U)
    dut.io.issueReq.bits.pc.expect(pc.U)
    dut.io.issueReq.bits.ptr.expect(ptr.U)
    dut.io.issueReq.bits.writesVec.expect(true.B)
    dut.io.issueReq.bits.variableLatency.expect(false.B)
    dut.clock.step()
  }

  it should "issue static vFork ranges in task order and complete the task" in {
    simulate(new VecGroupThreadController(params, groupId = 0, threadId = 0)) { dut =>
      clearInputs(dut)
      enqueueTask(dut)

      driveInst(dut, pc = 0, ptr = 4)
      driveInst(dut, pc = 1, ptr = 5)
      driveInst(dut, pc = 2, ptr = 6)
      driveInst(dut, pc = 3, ptr = 7)
      driveInst(dut, pc = 4, ptr = 8)

      dut.clock.step(2)
      dut.io.taskResp.valid.expect(true.B)
      dut.io.taskResp.bits.slotId.expect(1.U)
      dut.io.taskResp.bits.executedInsts.expect(5.U)
      dut.clock.step()
      dut.io.taskResp.valid.expect(false.B)
    }
  }

  it should "complete non-branch scalar instructions after the fixed scalar delay" in {
    simulate(new VecGroupThreadController(params, groupId = 0, threadId = 0)) { dut =>
      clearInputs(dut)
      enqueueDynamicScalarTask(dut)

      waitFor(dut.io.instReq.valid.peek().litToBoolean, dut)
      dut.io.instReq.valid.expect(true.B)
      dut.io.instReq.bits.ptr.expect(0.U)
      dut.clock.step()

      dut.io.instResp(0).dst(0).poke(true.B)
      dut.io.instResp(0).inst.raw.poke((BigInt("111110", 2) << 26).U)
      dut.clock.step()
      dut.io.instResp.poke(0.U.asTypeOf(Vec(params.instQueueBank, new VecInstFetchResp(params))))

      waitFor(dut.io.scalarIssueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.valid.expect(false.B)
      dut.io.scalarIssueReq.valid.expect(true.B)
      dut.io.scalarIssueReq.bits.threadId.expect(0.U)
      dut.io.scalarIssueReq.bits.slotId.expect(0.U)
      dut.io.scalarIssueReq.bits.pc.expect(0.U)
      dut.clock.step()

      dut.clock.step()
      dut.io.taskResp.valid.expect(false.B)

      dut.clock.step()
      dut.io.taskResp.valid.expect(false.B)

      dut.clock.step()
      dut.io.taskResp.valid.expect(true.B)
      dut.io.taskResp.bits.slotId.expect(0.U)
      dut.io.taskResp.bits.executedInsts.expect(1.U)
    }
  }

  it should "wait for variable-latency vector completion before task response" in {
    simulate(new VecGroupThreadController(params, groupId = 0, threadId = 0)) { dut =>
      clearInputs(dut)
      enqueueDynamicScalarTask(dut)

      waitFor(dut.io.instReq.valid.peek().litToBoolean, dut)
      dut.io.instReq.bits.ptr.expect(0.U)
      dut.clock.step()

      dut.io.instResp(0).dst(0).poke(true.B)
      dut.io.instResp(0).inst.raw.poke(vectorLoadRaw.U)
      dut.clock.step()
      dut.io.instResp.poke(0.U.asTypeOf(Vec(params.instQueueBank, new VecInstFetchResp(params))))

      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.writesVec.expect(true.B)
      dut.io.issueReq.bits.variableLatency.expect(true.B)
      dut.io.issueReq.bits.variableId.expect(0.U)
      dut.clock.step()

      dut.clock.step(3)
      dut.io.taskResp.valid.expect(false.B)

      dut.io.issueResp.valid.poke(true.B)
      dut.io.issueResp.bits.threadId.poke(0.U)
      dut.io.issueResp.bits.variableId.poke(0.U)
      dut.clock.step()
      dut.io.issueResp.valid.poke(false.B)

      dut.clock.step()
      dut.io.taskResp.valid.expect(true.B)
      dut.io.taskResp.bits.executedInsts.expect(1.U)
    }
  }
}
