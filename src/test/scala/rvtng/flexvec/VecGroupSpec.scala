package rvtng.flexvec

import chisel3.simulator.scalatest.ChiselSim
import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

class VecGroupSpec extends AnyFlatSpec with ChiselSim {
  behavior of "VecGroup"

  private val params = VecParams(
    maxInstCount = 16,
    maxInflightBlock = 16,
    maxThreadCount = 8,
    maxVecGroup = 1,
    maxVecSubCore = 4,
    laneWidth = 64,
    subRegLaneWidth = 16,
    lsuPortBytes = 64
  )

  private def raw(op6: Int, body: BigInt = 0): BigInt =
    (BigInt(op6 & 0x3f) << 26) | body

  private def dynamicTaskCmd: BigInt =
    BigInt(1) << 40

  private def laneData(base: Int): Vector[BigInt] =
    Vector.tabulate(params.laneWidth)(lane => BigInt(base + lane))

  private def clearInputs(dut: VecGroup): Unit = {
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
    dut.io.uramReq.ready.poke(false.B)
    dut.io.uramResp.valid.poke(false.B)
    dut.io.uramResp.bits.poke(0.U.asTypeOf(new VecLSUUramResp(params)))
    dut.io.sparseReq.ready.poke(false.B)
    dut.io.sparseResp.valid.poke(false.B)
    dut.io.sparseResp.bits.poke(0.U.asTypeOf(new VecLSUSparseResp(params)))
  }

  private def waitFor(dut: VecGroup, cond: => Boolean, clue: String, maxCycles: Int = 200): Unit = {
    var cycles = 0
    while (!cond) {
      assert(cycles < maxCycles, s"timeout waiting for $clue")
      dut.clock.step()
      cycles += 1
    }
  }

  private def enqueueTask(dut: VecGroup, instCount: Int, slotId: Int = 0, startSlot: Int = 0): Unit = {
    dut.io.taskIn.valid.poke(true.B)
    dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
    dut.io.taskIn.bits.slotId.poke(slotId.U)
    dut.io.taskIn.bits.startSlot.poke(startSlot.U)
    dut.io.taskIn.bits.instCount.poke(instCount.U)
    dut.io.taskIn.bits.cmd.raw.poke(dynamicTaskCmd.U)
    dut.io.taskIn.ready.expect(true.B)
    dut.clock.step()
    dut.io.taskIn.valid.poke(false.B)
  }

  private def feedInst(dut: VecGroup, thread: Int, instRaw: BigInt, instData: BigInt): Unit = {
    waitFor(dut, dut.io.instReq(thread).valid.peek().litToBoolean, s"thread $thread instReq")
    dut.io.instReq(thread).ready.poke(true.B)
    dut.clock.step()
    dut.io.instReq(thread).ready.poke(false.B)

    dut.io.instResp(0).dst(thread).poke(true.B)
    dut.io.instResp(0).inst.raw.poke(instRaw.U)
    dut.io.instResp(0).inst.data.poke(instData.U)
    dut.clock.step()
    dut.io.instResp.poke(0.U.asTypeOf(Vec(params.instQueueBank, new VecInstFetchResp(params))))
  }

  private def feedNextInst(dut: VecGroup, instRaw: BigInt, instData: BigInt, clue: String): Int = {
    waitFor(dut, (0 until params.maxThreadCount).exists(t => dut.io.instReq(t).valid.peek().litToBoolean), clue)
    val thread = (0 until params.maxThreadCount).find(t => dut.io.instReq(t).valid.peek().litToBoolean).get
    feedInst(dut, thread, instRaw, instData)
    thread
  }

  private def issueLoadResponses(dut: VecGroup, data: Vector[BigInt]): Unit = {
    dut.io.uramReq.ready.poke(true.B)
    val ids = collection.mutable.ArrayBuffer[BigInt]()
    for (beat <- 0 until params.lsuBeatCount) {
      waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean, s"load beat $beat request")
      dut.io.uramReq.bits.isWrite.expect(false.B)
      ids += dut.io.uramReq.bits.id.peek().litValue
      dut.clock.step()
    }
    dut.io.uramReq.ready.poke(false.B)

    for (beat <- 0 until params.lsuBeatCount) {
      dut.io.uramResp.valid.poke(true.B)
      dut.io.uramResp.bits.id.poke(ids(beat).U)
      for (laneInBeat <- 0 until params.lsuBeatLaneWidth) {
        val lane = beat * params.lsuBeatLaneWidth + laneInBeat
        dut.io.uramResp.bits.data(laneInBeat).poke(data(lane).U)
      }
      dut.clock.step()
    }
    dut.io.uramResp.valid.poke(false.B)
  }

  private def expectStoreRequests(dut: VecGroup, expected: Vector[BigInt], baseAddr: Int): Vector[BigInt] = {
    dut.io.uramReq.ready.poke(true.B)
    val ids = collection.mutable.ArrayBuffer[BigInt]()
    for (beat <- 0 until params.lsuBeatCount) {
      waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean, s"store beat $beat request")
      dut.io.uramReq.bits.isWrite.expect(true.B)
      ids += dut.io.uramReq.bits.id.peek().litValue
      dut.io.uramReq.bits.address.expect((baseAddr + beat * params.lsuPortBytes).U)
      dut.io.uramReq.bits.mask.expect(((BigInt(1) << params.lsuBeatLaneWidth) - 1).U)
      for (laneInBeat <- 0 until params.lsuBeatLaneWidth) {
        val lane = beat * params.lsuBeatLaneWidth + laneInBeat
        dut.io.uramReq.bits.data(laneInBeat).expect(expected(lane).U)
      }
      dut.clock.step()
    }
    dut.io.uramReq.ready.poke(false.B)
    ids.toVector
  }

  private def completeStore(dut: VecGroup, ids: Vector[BigInt]): Unit = {
    ids.foreach { id =>
      dut.io.uramResp.valid.poke(true.B)
      dut.io.uramResp.bits.id.poke(id.U)
      dut.clock.step()
    }
    dut.io.uramResp.valid.poke(false.B)
  }

  private def waitForTaskResp(dut: VecGroup, slotId: Int, executedInsts: Int): Unit = {
    waitFor(dut, dut.io.taskResp.valid.peek().litToBoolean, s"task $slotId response")
    dut.io.taskResp.bits.slotId.expect(slotId.U)
    dut.io.taskResp.bits.executedInsts.expect(executedInsts.U)
    dut.clock.step()
  }

  private def expectTaskRespSet(dut: VecGroup, expected: Set[Int], executedInsts: Int): Unit = {
    var seen = Set.empty[Int]
    while (seen.size < expected.size) {
      waitFor(dut, dut.io.taskResp.valid.peek().litToBoolean, "task response")
      val slot = dut.io.taskResp.bits.slotId.peek().litValue.toInt
      assert(expected.contains(slot), s"unexpected task response slot $slot")
      assert(!seen.contains(slot), s"duplicate task response slot $slot")
      dut.io.taskResp.bits.executedInsts.expect(executedInsts.U)
      seen += slot
      dut.clock.step()
    }
  }

  private def shuffleXorExpected(input: Vector[BigInt], amount: Int): Vector[BigInt] = {
    val mask = input.length - 1
    Vector.tabulate(input.length)(lane => input(lane ^ (amount & mask)))
  }

  private def intAddRaw: BigInt =
    raw(0x21, BigInt(0x04) << 7)

  private def vectorIntRaw(func8: Int, vrs1: Int = 0, vrs2: Int = 0, vb: Boolean = false): BigInt =
    raw(0x21,
      (if (vb) BigInt(1) << 25 else BigInt(0)) |
        (BigInt(vrs2 & 0x1f) << 20) |
        (BigInt(vrs1 & 0x1f) << 15) |
        (BigInt(func8 & 0xff) << 7))

  private def vectorShiftRaw(shiftOp: Int, vrs1: Int = 0, vb: Boolean = false, imm: Int = 1): BigInt =
    raw(0x20,
      (if (vb) BigInt(1) << 25 else BigInt(0)) |
        (BigInt(1) << 20) |
        (BigInt(shiftOp & 0x7) << 17) |
        (BigInt(imm & 0x1f) << 12) |
        (BigInt(vrs1 & 0x1f) << 7))

  private def vectorFpRaw(func8: Int, vrs1: Int = 0, vrs2: Int = 0, vb: Boolean = false): BigInt =
    raw(0x22,
      (if (vb) BigInt(1) << 25 else BigInt(0)) |
        (BigInt(vrs2 & 0x1f) << 20) |
        (BigInt(vrs1 & 0x1f) << 15) |
        (BigInt(func8 & 0xff) << 7))

  private def vectorMuxRaw(vrs1: Int = 0, vrs2: Int = 0, s2: Int = 0, vb: Boolean = false): BigInt =
    raw(0x23,
      (if (vb) BigInt(1) << 25 else BigInt(0)) |
        (BigInt(vrs2 & 0x1f) << 20) |
        (BigInt(vrs1 & 0x1f) << 15) |
        (BigInt(s2 & 0x7) << 12))

  private def vectorCmpRaw(vrs1: Int = 0, vrs2: Int = 0, sd: Int = 0, pred: Int = 0): BigInt =
    raw(0x23,
      (BigInt(vrs2 & 0x1f) << 20) |
        (BigInt(vrs1 & 0x1f) << 15) |
        (BigInt(sd & 0x7) << 12) |
        (BigInt(1) << 10) |
        (BigInt(pred & 0x7) << 7))

  private def muxExpected(a: Vector[BigInt], b: Vector[BigInt], mask: BigInt): Vector[BigInt] =
    Vector.tabulate(a.length) { lane =>
      if (mask.testBit(lane)) b(lane) else a(lane)
    }

  it should "execute LSU, shuffle, and paced multi-task paths through VecGroup" in {
    simulate(new VecGroup(params)) { dut =>
      clearInputs(dut)
      enqueueTask(dut, instCount = 2)

      val loadBase = 0x1000
      val storeBase = 0x2000
      val loaded = laneData(0x500)
      val loadRaw = raw(0x10)
      val storeRaw = raw(0x11)

      val firstThread = feedNextInst(dut, loadRaw, loadBase, "first task load instReq")
      feedInst(dut, firstThread, storeRaw, storeBase)

      issueLoadResponses(dut, loaded)
      completeStore(dut, expectStoreRequests(dut, loaded, storeBase))

      waitForTaskResp(dut, slotId = 0, executedInsts = 2)

      val shuffleLoadBase = 0x3000
      val shuffleStoreBase = 0x4000
      val shuffleInput = laneData(0x900)
      val shuffleAmount = 3
      val shuffleRaw = raw(0x1f, BigInt(0) << 12)
      val shuffled = shuffleXorExpected(shuffleInput, shuffleAmount)

      enqueueTask(dut, instCount = 3, slotId = 0)
      val shuffleThread = feedNextInst(dut, loadRaw, shuffleLoadBase, "shuffle task load instReq")
      feedInst(dut, shuffleThread, shuffleRaw, shuffleAmount)

      issueLoadResponses(dut, shuffleInput)
      feedInst(dut, shuffleThread, storeRaw, shuffleStoreBase)
      completeStore(dut, expectStoreRequests(dut, shuffled, shuffleStoreBase))

	      waitForTaskResp(dut, slotId = 0, executedInsts = 3)

      val muxLoadBase = 0x5000
      val muxLoadBaseB = 0x5800
      val muxStoreBase = 0x6000
      val muxInput = laneData(0xb00)
      val muxInputB = muxInput.map(v => (v + 1000) & ((BigInt(1) << 32) - 1))
      val muxMask = (BigInt(1) << params.laneWidth) - 1
      val muxShuffleAmount = 1
      val muxSelected = muxExpected(muxInput, muxInputB, muxMask)
      val muxShuffled = shuffleXorExpected(muxSelected, muxShuffleAmount)

      enqueueTask(dut, instCount = 6, slotId = 0)
      val muxThread = feedNextInst(dut, loadRaw, muxLoadBase, "mux task load instReq")
      issueLoadResponses(dut, muxInput)
      feedInst(dut, muxThread, raw(0x10, BigInt(1) << 25), muxLoadBaseB)
      issueLoadResponses(dut, muxInputB)
      feedInst(dut, muxThread, vectorCmpRaw(vrs1 = 0, vrs2 = 16, sd = 0, pred = 4), 0)
      feedInst(dut, muxThread, vectorMuxRaw(vrs1 = 0, vrs2 = 16, s2 = 0), 0)
      feedInst(dut, muxThread, shuffleRaw, muxShuffleAmount)
      feedInst(dut, muxThread, storeRaw, muxStoreBase)
      completeStore(dut, expectStoreRequests(dut, muxShuffled, muxStoreBase))

      waitForTaskResp(dut, slotId = 0, executedInsts = 6)

      enqueueTask(dut, instCount = 1, slotId = 0)
      enqueueTask(dut, instCount = 1, slotId = 1)

      val scalarRaw = raw(0x3e)
      val scalarThread0 = feedNextInst(dut, scalarRaw, 0, "first scalar task instReq")
      val scalarThread1 = feedNextInst(dut, scalarRaw, 0, "second scalar task instReq")
      assert(scalarThread0 != scalarThread1, "two outstanding tasks should occupy different thread controllers")

      expectTaskRespSet(dut, Set(0, 1), executedInsts = 1)
      clearInputs(dut)

      val taskCount = 10
      val program = Vector(
        raw(0x10) -> BigInt(0x1000),
        vectorIntRaw(0x04, vrs1 = 0, vrs2 = 0) -> BigInt(0),
        vectorIntRaw(0x05, vrs1 = 0, vrs2 = 1) -> BigInt(0),
        vectorShiftRaw(shiftOp = 1, vrs1 = 0, imm = 1) -> BigInt(0),
        vectorIntRaw(0x06, vrs1 = 0, vrs2 = 1) -> BigInt(0),
        vectorFpRaw(0x00, vrs1 = 0, vrs2 = 1) -> BigInt(0),
        vectorFpRaw(0x10, vrs1 = 0, vrs2 = 1) -> BigInt(0),
        raw(0x1f, BigInt(0) << 12) -> BigInt(3),
        raw(0x11) -> BigInt(0x4000)
      )
      val loadData = laneData(0x700)
      val pendingLoadResp = collection.mutable.Queue.empty[BigInt]
      val pendingStoreResp = collection.mutable.Queue.empty[BigInt]
      var acceptedTasks = 0
      var completedTasks = 0
      var storeBeatCount = 0
      var observedBackpressure = false
      var cycle = 0
      var releaseLoadResponses = false
      var seenRespSlots = Set.empty[Int]
      var pendingFetchResp = Option.empty[(Int, Int)]

      dut.io.uramReq.ready.poke(true.B)

      while (completedTasks < taskCount) {
        assert(cycle < 3000, "timeout waiting for all paced VecGroup tasks to complete")

        val groupIssueCycle = cycle % 2 == 0
        val canSendTask = acceptedTasks < taskCount && groupIssueCycle
        dut.io.taskIn.valid.poke(canSendTask.B)
        dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
        if (canSendTask) {
          dut.io.taskIn.bits.slotId.poke(acceptedTasks.U)
          dut.io.taskIn.bits.startSlot.poke(0.U)
          dut.io.taskIn.bits.instCount.poke(program.length.U)
          dut.io.taskIn.bits.cmd.raw.poke(dynamicTaskCmd.U)
        }

        dut.io.instResp.poke(0.U.asTypeOf(Vec(params.instQueueBank, new VecInstFetchResp(params))))
        pendingFetchResp.foreach { case (thread, ptr) =>
          val (instRaw, instData) = program(ptr)
          dut.io.instResp(0).dst(thread).poke(true.B)
          dut.io.instResp(0).inst.raw.poke(instRaw.U)
          dut.io.instResp(0).inst.data.poke(instData.U)
        }

        for (t <- 0 until params.maxThreadCount) {
          dut.io.instReq(t).ready.poke(false.B)
        }
        val fetchThread = (0 until params.maxThreadCount).find { t =>
          dut.io.instReq(t).valid.peek().litToBoolean
        }
        var nextFetchResp = Option.empty[(Int, Int)]
        fetchThread.foreach { t =>
          dut.io.instReq(t).ready.poke(true.B)
          val ptr = dut.io.instReq(t).bits.ptr.peek().litValue.toInt
          assert(ptr >= 0 && ptr < program.length, s"unexpected instruction ptr $ptr")
          nextFetchResp = Some(t -> ptr)
        }

        val driveLoadResp = releaseLoadResponses && pendingLoadResp.nonEmpty
        val driveStoreResp = pendingStoreResp.nonEmpty
        dut.io.uramResp.valid.poke((driveLoadResp || driveStoreResp).B)
        dut.io.uramResp.bits.poke(0.U.asTypeOf(new VecLSUUramResp(params)))
        if (driveLoadResp) {
          dut.io.uramResp.bits.id.poke(pendingLoadResp.front.U)
          val beat = (pendingLoadResp.front & BigInt(params.lsuBeatCount - 1)).toInt
          for (laneInBeat <- 0 until params.lsuBeatLaneWidth) {
            val lane = beat * params.lsuBeatLaneWidth + laneInBeat
            dut.io.uramResp.bits.data(laneInBeat).poke(loadData(lane).U)
          }
        } else if (driveStoreResp) {
          dut.io.uramResp.bits.id.poke(pendingStoreResp.front.U)
        }

        if (canSendTask && !dut.io.taskIn.ready.peek().litToBoolean && acceptedTasks >= params.maxThreadCount) {
          observedBackpressure = true
          releaseLoadResponses = true
        }

        val taskFire = canSendTask && dut.io.taskIn.ready.peek().litToBoolean
        val uramReqFire = dut.io.uramReq.valid.peek().litToBoolean && dut.io.uramReq.ready.peek().litToBoolean
        val uramRespFire = dut.io.uramResp.valid.peek().litToBoolean && dut.io.uramResp.ready.peek().litToBoolean
        val taskRespFire = dut.io.taskResp.valid.peek().litToBoolean && dut.io.taskResp.ready.peek().litToBoolean

        if (taskFire) {
          acceptedTasks += 1
        }
        if (uramReqFire) {
          val id = dut.io.uramReq.bits.id.peek().litValue
          if (dut.io.uramReq.bits.isWrite.peek().litToBoolean) {
            pendingStoreResp.enqueue(id)
            storeBeatCount += 1
          } else {
            pendingLoadResp.enqueue(id)
          }
        }
        if (uramRespFire) {
          if (driveLoadResp) {
            pendingLoadResp.dequeue()
          } else {
            pendingStoreResp.dequeue()
          }
        }
        if (taskRespFire) {
          val slot = dut.io.taskResp.bits.slotId.peek().litValue.toInt
          assert(slot >= 0 && slot < taskCount, s"unexpected completed slot $slot")
          assert(!seenRespSlots.contains(slot), s"duplicate completed slot $slot")
          dut.io.taskResp.bits.executedInsts.expect(program.length.U)
          seenRespSlots += slot
          completedTasks += 1
        }

        dut.clock.step()
        pendingFetchResp = nextFetchResp
        cycle += 1
      }

      assert(acceptedTasks == taskCount, s"accepted $acceptedTasks tasks, expected $taskCount")
      assert(completedTasks == taskCount, s"completed $completedTasks tasks, expected $taskCount")
      assert(observedBackpressure, "taskIn.ready never deasserted after eight thread slots were occupied")
      assert(storeBeatCount == taskCount * params.lsuBeatCount,
        s"observed $storeBeatCount store beats, expected ${taskCount * params.lsuBeatCount}")
      assert(seenRespSlots == (0 until taskCount).toSet, s"completed slots $seenRespSlots")
    }
  }
}
