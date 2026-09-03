package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable

class VecGroupCtrlSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecGroupCtrl"

  private val params = VecParams(
    maxInstCount = 128,
    maxInflightBlock = 2,
    maxThreadCount = 8,
    maxVecGroup = 1,
    maxVecSubCore = 4
  )

  private def dynamicPayload: BigInt = BigInt(1) << 40
  private def intAddRaw: BigInt =
    (BigInt("100001", 2) << 26) | (BigInt(0x04) << 7)
  private def sparseDynamicLoadRaw: BigInt =
    (BigInt("011000", 2) << 26) | (BigInt(4) << 20)
  private def intAddWithPhysicalBank2ThenBank0Raw: BigInt =
    intAddRaw | (BigInt(1) << 15) | (BigInt(3) << 20)
  private def fpRaw(op: Int): BigInt =
    (BigInt(0x22) << 26) | (BigInt(op & 3) << 10)
  private def sfuRaw(op: Int): BigInt =
    (BigInt(0x20) << 26) | (BigInt(0x02) << 20) | (BigInt(op & 0x3f) << 12)
  private def eruRaw(op: Int): BigInt =
    (BigInt(0x20) << 26) | (BigInt(0x02) << 20) |
      (BigInt(1) << 17) | (BigInt(op & 0x1f) << 12)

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
    dut.io.lsuWriteReq.valid.poke(false.B)
    dut.io.lsuWriteReq.bits.poke(0.U.asTypeOf(new VecLSURfWriteInfo(params)))
    dut.io.lsuWriteFire.poke(false.B)
  }

  private def enqueueTask(dut: VecGroupCtrl, slotId: Int, instCount: Int = 1): Unit = {
    dut.io.taskIn.valid.poke(true.B)
    dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
    dut.io.taskIn.bits.slotId.poke(slotId.U)
    dut.io.taskIn.bits.startSlot.poke(slotId.U)
    dut.io.taskIn.bits.instCount.poke(instCount.U)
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
    assert(params.vecShuffleLatency == FlexVecTiming.shuffleResultLatency(params.laneWidth))
    assert(FlexVecTiming.aluResultLatencies(params) == Map(
      FlexVecALUGroup.MuxMinMaxCompareId -> params.vecMuxLatency,
      FlexVecALUGroup.FPAddSubId -> params.vecFpLatency,
      FlexVecALUGroup.MultiplyId -> params.vecMultiplyLatency,
      FlexVecALUGroup.IntegerId -> params.vecIntLatency,
      FlexVecALUGroup.SFUId -> FlexVecTiming.sfuResultLatency(params.sfuRatio),
      FlexVecALUGroup.ConvertId -> FlexVecTiming.convertResultLatency(params.convertRatio),
      FlexVecALUGroup.ERUId -> FlexVecTiming.eruResultLatency(params.eruRatio)
    ))
    assert(FlexVecTiming.schedulerFixedLatencies(params).max ==
      FlexVecTiming.sfuResultLatency(params.sfuRatio))

    val compatible = params.copy(
      muxMinMaxRatio = 2,
      fpAddSubRatio = 1,
      multiplyRatio = 1,
      integerRatio = 1
    )
    assert(compatible.vecMuxLatency == FlexVecTiming.muxMinMaxResultLatency(2))
    assert(compatible.vecFpLatency == FlexVecTiming.fpAddSubResultLatency(1))
    assert(compatible.vecMultiplyLatency == FlexVecTiming.multiplyResultLatency(1))
    assert(compatible.vecIntLatency == FlexVecTiming.integerResultLatency(1))
    assert(params.vecEruLatency == params.eruRatio + rvtng.utils.DayanFastERU.Latency + 1)
    FlexVecTiming.requireSchedulerCompatible(compatible)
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

  it should "report all ALU groups blocking different resident threads" in {
    simulate(new VecGroupCtrl(params)) { dut =>
      clearInputs(dut)
      dut.io.issueReq.ready.poke(false.B)

      for (_ <- 0 until 4) {
        enqueueTask(dut, slotId = 0)
      }
      feedInst(dut, thread = 0, instRaw = fpRaw(op = 0))
      feedInst(dut, thread = 1, instRaw = sfuRaw(op = 1))
      feedInst(dut, thread = 2, instRaw = fpRaw(op = 0))
      feedInst(dut, thread = 3, instRaw = sfuRaw(op = 1))

      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.threadId.expect(1.U)
      dut.io.issueReq.bits.aluGroup.expect(VecGroupAluGroup.sfu)
      dut.io.issueReq.ready.poke(true.B)
      dut.clock.step()

      dut.io.issueReq.valid.expect(true.B)
      dut.io.issueReq.bits.threadId.expect(2.U)
      dut.io.issueReq.bits.aluGroup.expect(VecGroupAluGroup.fpAddSub)
      dut.clock.step()

      dut.io.issueReq.valid.expect(false.B)
      dut.io.scheduleStatus.issueCandidate.expect(true.B)
      dut.io.scheduleStatus.aluConflict.expect(true.B)
      dut.io.scheduleStatus.aluConflictMask.expect(
        ((1 << FlexVecALUGroup.FPAddSubId) | (1 << FlexVecALUGroup.SFUId)).U)
    }
  }

  it should "reserve the ERU group for its configured issue ratio" in {
    simulate(new VecGroupCtrl(params)) { dut =>
      clearInputs(dut)
      dut.io.issueReq.ready.poke(false.B)
      enqueueTask(dut, slotId = 0)
      enqueueTask(dut, slotId = 1)
      feedInst(dut, thread = 0, instRaw = eruRaw(op = 0))
      feedInst(dut, thread = 1, instRaw = eruRaw(op = 1))

      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.aluGroup.expect(VecGroupAluGroup.eru)
      dut.io.issueReq.ready.poke(true.B)
      dut.clock.step()

      dut.io.issueReq.valid.expect(false.B)
      dut.io.scheduleStatus.aluConflict.expect(true.B)
      dut.io.scheduleStatus.aluConflictMask.expect((1 << FlexVecALUGroup.ERUId).U)

      dut.clock.step()
      dut.io.issueReq.valid.expect(true.B)
      dut.io.issueReq.bits.aluGroup.expect(VecGroupAluGroup.eru)
    }
  }

  it should "avoid false RF conflicts after a zero-delay sparse issue" in {
    simulate(new VecGroupCtrl(params)) { dut =>
      clearInputs(dut)
      dut.io.issueReq.ready.poke(false.B)
      enqueueTask(dut, slotId = 0)
      enqueueTask(dut, slotId = 1)

      feedInst(dut, thread = 0, instRaw = sparseDynamicLoadRaw)
      feedInst(dut, thread = 1, instRaw = intAddWithPhysicalBank2ThenBank0Raw)

      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.threadId.expect(0.U)
      dut.io.issueReq.bits.issueDelay.expect(0.U)
      dut.io.issueReq.ready.poke(true.B)
      dut.clock.step()

      // The sparse request's second RF read uses slot 1. Thread 1's second
      // source reads the same bank in slot 2, so the accesses do not conflict.
      dut.io.issueReq.valid.expect(true.B)
      dut.io.issueReq.bits.threadId.expect(1.U)
      dut.io.issueReq.bits.issueDelay.expect(0.U)
    }
  }

  it should "reserve one RF slot for each pending LSU write" in {
    simulate(new VecGroupCtrl(params)) { dut =>
      clearInputs(dut)
      dut.io.issueReq.ready.poke(false.B)
      enqueueTask(dut, slotId = 0)
      enqueueTask(dut, slotId = 1)

      feedInst(dut, thread = 0, instRaw = sparseDynamicLoadRaw)
      feedInst(dut, thread = 1, instRaw = intAddRaw)

      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.threadId.expect(0.U)
      val loadVariableId = dut.io.issueReq.bits.variableId.peek().litValue
      val loadWriteAddr = dut.io.issueReq.bits.writeAddr.peek().litValue
      dut.io.issueReq.ready.poke(true.B)
      dut.clock.step()

      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.threadId.expect(1.U)
      dut.io.issueReq.bits.src1Bank.expect(1.U)
      dut.clock.step()

      // The fixed instruction occupies bank 1 now, so this write is reserved
      // for the following cycle. Keeping valid asserted must not reserve or
      // notify the variable dependency a second time.
      dut.io.lsuWriteReq.valid.poke(true.B)
      dut.io.lsuWriteReq.bits.threadId.poke(0.U)
      dut.io.lsuWriteReq.bits.variableId.poke(loadVariableId.U)
      dut.io.lsuWriteReq.bits.addr.poke(loadWriteAddr.U)
      dut.io.lsuWriteGrant.expect(false.B)
      dut.clock.step()

      dut.io.lsuWriteGrant.expect(true.B)
      dut.io.lsuWriteFire.poke(true.B)
      dut.clock.step()
      dut.io.lsuWriteReq.valid.poke(false.B)
      dut.io.lsuWriteFire.poke(false.B)

      waitFor(dut.io.taskResp.valid.peek().litToBoolean, dut)
      dut.io.taskResp.bits.slotId.expect(0.U)
    }
  }

  it should "dephase resident thread RF banks for consecutive FP add and multiply issue" in {
    simulate(new VecGroupCtrl(params)) { dut =>
      clearInputs(dut)
      dut.io.issueReq.ready.poke(false.B)

      for (_ <- 0 until params.maxThreadCount) {
        enqueueTask(dut, slotId = 0)
      }
      feedInst(dut, thread = 0, instRaw = fpRaw(op = 0))
      feedInst(dut, thread = 1, instRaw = fpRaw(op = 2))
      feedInst(dut, thread = 2, instRaw = fpRaw(op = 0))
      feedInst(dut, thread = 3, instRaw = fpRaw(op = 2))

      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.ready.poke(true.B)
      val issueOrder = Seq(1, 2, 3, 0)
      for (thread <- issueOrder) {
        dut.io.issueReq.valid.expect(true.B)
        dut.io.issueReq.bits.threadId.expect(thread.U)
        dut.io.issueReq.bits.aluGroup.expect(
          if ((thread & 1) == 0) VecGroupAluGroup.fpAddSub else VecGroupAluGroup.multiply)
        dut.io.issueReq.bits.writeBank.expect((1 ^ thread).U)
        dut.clock.step()
      }
    }
  }

  it should "acknowledge a dispatched thread without bubbling or duplicating the next issue" in {
    simulate(new VecGroupCtrl(params)) { dut =>
      clearInputs(dut)
      dut.io.issueReq.ready.poke(false.B)
      enqueueTask(dut, slotId = 0)
      enqueueTask(dut, slotId = 1)
      feedInst(dut, thread = 0, instRaw = fpRaw(op = 0))
      feedInst(dut, thread = 1, instRaw = fpRaw(op = 2))

      dut.clock.step()
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      val firstThread = dut.io.issueReq.bits.threadId.peek().litValue
      dut.clock.step(2)
      dut.io.issueReq.valid.expect(true.B)
      dut.io.issueReq.bits.threadId.expect(firstThread.U)

      dut.io.issueReq.ready.poke(true.B)
      dut.clock.step()
      dut.io.issueReq.valid.expect(true.B)
      dut.io.issueReq.bits.threadId.expect((1 - firstThread).U)
      dut.clock.step()
      dut.io.issueReq.valid.expect(false.B)
    }
  }

  it should "sustain alternating FP add and multiply issue across resident threads" in {
    val program = Vector.tabulate(120) { index =>
      val op = if ((index & 1) == 0) 0 else 2
      val source = 16 + index % params.subRegBankCount
      fpRaw(op) | (BigInt(source) << 15) | (BigInt(source) << 20)
    }
    final case class PendingInst(dueCycle: Int, ptr: Int, threads: Vector[Int])

    simulate(new VecGroupCtrl(params)) { dut =>
      clearInputs(dut)
      for (_ <- 0 until params.maxThreadCount) {
        enqueueTask(dut, slotId = 0, instCount = program.length)
      }

      val pending = Array.fill(params.instQueueBank)(mutable.Queue.empty[PendingInst])
      val issueCycles = mutable.ArrayBuffer.empty[Int]
      val bankMask = params.instQueueBank - 1
      var completed = 0
      var cycle = 0

      while (completed < params.maxThreadCount) {
        assert(cycle < 10000,
          s"timed out after $cycle cycles with $completed/${params.maxThreadCount} tasks complete")
        dut.io.instResp.poke(
          0.U.asTypeOf(Vec(params.instQueueBank, new VecInstFetchResp(params))))
        val droveResponse = Array.fill(params.instQueueBank)(false)
        for (bank <- 0 until params.instQueueBank) {
          pending(bank).headOption.filter(_.dueCycle <= cycle).foreach { response =>
            response.threads.foreach(thread => dut.io.instResp(bank).dst(thread).poke(true.B))
            dut.io.instResp(bank).inst.raw.poke(program(response.ptr).U)
            droveResponse(bank) = true
          }
        }

        for (thread <- 0 until params.maxThreadCount) {
          dut.io.instReq(thread).ready.poke(false.B)
        }
        val acceptedRequests = mutable.ArrayBuffer.empty[(Int, Int, Vector[Int])]
        for (bank <- 0 until params.instQueueBank) {
          val candidates = (0 until params.maxThreadCount).filter { thread =>
            dut.io.instReq(thread).valid.peek().litToBoolean &&
              ((dut.io.instReq(thread).bits.ptr.peek().litValue.toInt & bankMask) == bank)
          }
          candidates.headOption.foreach { first =>
            val ptr = dut.io.instReq(first).bits.ptr.peek().litValue.toInt
            val merged = candidates.filter { thread =>
              dut.io.instReq(thread).bits.ptr.peek().litValue.toInt == ptr
            }.toVector
            merged.foreach(thread => dut.io.instReq(thread).ready.poke(true.B))
            acceptedRequests += ((bank, ptr, merged))
          }
        }

        dut.io.issueReq.ready.poke(true.B)
        if (dut.io.issueReq.valid.peek().litToBoolean) {
          issueCycles += cycle
        }
        if (dut.io.taskResp.valid.peek().litToBoolean) {
          dut.io.taskResp.bits.executedInsts.expect(program.length.U)
          completed += 1
        }

        dut.clock.step()

        for (bank <- 0 until params.instQueueBank) {
          if (droveResponse(bank)) {
            pending(bank).dequeue()
          }
        }
        acceptedRequests.foreach { case (bank, ptr, threads) =>
          pending(bank).enqueue(PendingInst(cycle + 1, ptr, threads))
        }
        cycle += 1
      }

      assert(issueCycles.length == params.maxThreadCount * program.length)
      val steadyIssues = issueCycles.drop(256).dropRight(128)
      val steadyCycles = steadyIssues.last - steadyIssues.head + 1
      val issueUtilization = steadyIssues.length.toDouble / steadyCycles
      println(f"[FlexVec Ctrl mixed FP] issues=${issueCycles.length} cycles=$cycle " +
        f"steadyUtilization=${issueUtilization * 100}%.2f%%")
      assert(steadyIssues.sliding(2).forall { window =>
        window(1) == window(0) + 1
      }, f"alternating FP issue utilization regressed: ${issueUtilization * 100}%.2f%%")
    }
  }
}
