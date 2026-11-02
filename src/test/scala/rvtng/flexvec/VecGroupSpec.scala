package rvtng.flexvec

import chisel3.simulator.scalatest.ChiselSim
import chisel3._
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.uram.{SparseMemOp, SparseMemResp}

import scala.collection.mutable.ArrayBuffer

class VecGroupSpec extends AnyFlatSpec with rvtng.ParallelChiselSim {
  behavior of "VecGroup"

  private val params = VecParams(
    maxInstCount = 16,
    maxInflightBlock = 16,
    maxThreadCount = 8,
    maxVecGroup = 1,
    maxVecSubCore = 4,
    laneWidth = 64,
    subRegLaneWidth = 16,
    lsuPortBytes = 128
  )
  private lazy val compiled = compileCached(
    cacheKey = "flexvec-vec-group-integration",
    module = new VecGroup(params, 0)
  )

  for ((offset, target) <- Seq(-4 -> "negative", 3 -> "at instCount", 4 -> "above instCount", 2 -> "in range")) {
    it should s"count dynamic branches targeting $target including the exit instruction" in {
      import FlexVecTestBuilder._
      val testParams = sharedVecGroupParams // IQ512, eight threads, 64 lanes.
      val simulation = compileCached(sharedVecGroupCacheKey, new VecGroup(testParams, 0))
      val scenarios = for {
        taken <- Seq(true, false)
        latency <- Seq(1, 17)
      } yield s"offset-$offset-taken-$taken-latency-$latency" -> { (dut: VecGroup) =>
        // Repeat without reset to check that the next task starts counting at zero.
        for (pass <- 0 until 2) {
          val value = BigInt(1) + (BigInt(pass) << 32)
          val poison = BigInt("bad0bad0deadbeef", 16)
          val builder = new ClockHandsBuilder
          builder.g2sBroadcast64("s0", dst = 0, value)
          builder.g2sBroadcast64("s1", dst = 1, if (taken) value else value + 1)
          builder.scalarStore("output", scalar = 0, address = 0x34000L, sparse = false)
          builder.scalarBranch("beq", predicate = 0, left = 0, right = 1, offset)
          builder.g2sBroadcast64("guard-value", dst = 0, poison)
          builder.scalarStore("guard-store", scalar = 0, address = 0x35000L, sparse = false)
          val exits = taken && offset != 2
          val count = if (exits) 4L else if (taken) 5L else 6L
          val kernel = builder.result().copy(expectedInstructionCount = Some(count))
          val memory = new UramModel(testParams)
          val initial = Vector.fill(testParams.laneWidth)(BigInt("a5a5a5a5", 16))
          memory.writeVector(0x34000L, initial)
          memory.writeVector(0x35000L, initial)

          val result = runWorkload(dut, testParams, kernel,
            Vector(Task(base = 0L, slotId = 0, d2 = 0, d3 = 0)), memory,
            uramResponseLatency = latency, maxCycles = 20000)
          assert(result.executedInstructions == count)
          assert(result.uramReadRequests == 0)
          assert(result.uramWriteRequests == (if (exits) 1 else 2))
          def stored(data: BigInt): Vector[BigInt] = initial
            .updated(0, data & ((BigInt(1) << 32) - 1)).updated(1, data >> 32)
          assert(memory.readVector(0x34000L) == stored(value))
          assert(memory.readVector(0x35000L) ==
            (if (exits) initial else stored(if (taken) value else poison)))
          assert(memory.writeRequests.map(_.address) ==
            (if (exits) Vector(0x34000L) else Vector(0x34000L, 0x35000L)))
          assert(memory.writeRequests.forall(_.mask == 3))
          for (_ <- 0 until 16) {
            dut.io.taskResp.valid.expect(false.B)
            dut.io.instReq.foreach(_.valid.expect(false.B))
            dut.io.uramReq.valid.expect(false.B)
            dut.clock.step()
          }
        }
      }
      simulation.runParallel(scenarios: _*)
    }
  }

  private def raw(op6: Int, body: BigInt = 0): BigInt =
    (BigInt(op6 & 0x3f) << 26) | body

  private def dynamicTaskCmd: BigInt =
    BigInt(1) << 40

  private def laneData(base: Int): Vector[BigInt] =
    Vector.tabulate(params.laneWidth)(lane => BigInt(base + lane))

  private def clearInputs(dut: VecGroup): Unit = {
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
    dut.io.sparseResp.bits.poke(
      0.U.asTypeOf(new SparseMemResp(params.sparseMemChannelParms)))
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
    dut.io.taskIn.bits.csr.uramChannelStride.foreach(_.poke(params.uramChannelBytes.U))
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

  private def completeUramScalarRead(dut: VecGroup, address: BigInt, value: BigInt): Unit = {
    dut.io.uramReq.ready.poke(true.B)
    waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean, "scalar URAM read")
    dut.io.uramReq.bits.isWrite.expect(false.B)
    dut.io.uramReq.bits.address.expect(address.U)
    dut.io.uramReq.bits.mask.expect(3.U)
    val id = dut.io.uramReq.bits.id.peek().litValue
    dut.clock.step()
    dut.io.uramReq.ready.poke(false.B)

    dut.io.uramResp.valid.poke(true.B)
    dut.io.uramResp.bits.id.poke(id.U)
    dut.io.uramResp.bits.data(0).poke(u32(value).U)
    dut.io.uramResp.bits.data(1).poke(u32(value >> 32).U)
    dut.clock.step()
    dut.io.uramResp.valid.poke(false.B)
  }

  private def completeUramScalarWrite(dut: VecGroup, address: BigInt, value: BigInt): Unit = {
    dut.io.uramReq.ready.poke(true.B)
    waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean, "scalar URAM write")
    dut.io.uramReq.bits.isWrite.expect(true.B)
    dut.io.uramReq.bits.address.expect(address.U)
    dut.io.uramReq.bits.mask.expect(3.U)
    dut.io.uramReq.bits.data(0).expect(u32(value).U)
    dut.io.uramReq.bits.data(1).expect(u32(value >> 32).U)
    val id = dut.io.uramReq.bits.id.peek().litValue
    dut.clock.step()
    dut.io.uramReq.ready.poke(false.B)

    dut.io.uramResp.valid.poke(true.B)
    dut.io.uramResp.bits.id.poke(id.U)
    dut.clock.step()
    dut.io.uramResp.valid.poke(false.B)
  }

  private def completeSparseScalar(
    dut: VecGroup,
    isWrite: Boolean,
    base: BigInt,
    value: BigInt
  ): Unit = {
    dut.io.sparseReq.ready.poke(true.B)
    waitFor(dut, dut.io.sparseReq.valid.peek().litToBoolean, "scalar SparseMem request")
    dut.io.sparseReq.bits.baseAddress.expect(base.U)
    dut.io.sparseReq.bits.op.expect(
      if (isWrite) SparseMemOp.store else SparseMemOp.load)
    dut.io.sparseReq.bits.lanes(0).valid.expect(true.B)
    dut.io.sparseReq.bits.lanes(1).valid.expect(true.B)
    dut.io.sparseReq.bits.lanes(0).bits.offset.expect(0.U)
    dut.io.sparseReq.bits.lanes(1).bits.offset
      .expect(params.sparseWordBytes.U)
    if (isWrite) {
      dut.io.sparseReq.bits.lanes(0).bits.data.expect(u32(value).U)
      dut.io.sparseReq.bits.lanes(1).bits.data
        .expect(u32(value >> 32).U)
    }
    val id = dut.io.sparseReq.bits.id.peek().litValue
    dut.clock.step()
    dut.io.sparseReq.ready.poke(false.B)

    dut.io.sparseResp.valid.poke(true.B)
    dut.io.sparseResp.bits.id.poke(id.U)
    dut.io.sparseResp.bits.data(0).poke(u32(value).U)
    dut.io.sparseResp.bits.data(1).poke(u32(value >> 32).U)
    dut.clock.step()
    dut.io.sparseResp.valid.poke(false.B)
  }

  private def completeSparseBeat(
    dut: VecGroup,
    beat: Int,
    expectedBase: BigInt,
    expectedMask: BigInt,
    expectedData: Vector[BigInt],
    expectedOffsets: Vector[BigInt],
    response: Vector[BigInt]
  ): Unit = {
    val laneBase = beat * params.sparseLaneWidth
    dut.io.sparseReq.ready.poke(true.B)
    waitFor(dut, dut.io.sparseReq.valid.peek().litToBoolean, s"sparse beat $beat request")
    dut.io.sparseReq.bits.baseAddress.expect(expectedBase.U)
    for (laneInBeat <- 0 until params.sparseLaneWidth) {
      dut.io.sparseReq.bits.lanes(laneInBeat).valid
        .expect(expectedMask.testBit(laneInBeat).B)
    }
    for (laneInBeat <- 0 until params.sparseLaneWidth) {
      val lane = laneBase + laneInBeat
      dut.io.sparseReq.bits.lanes(laneInBeat).bits.data
        .expect(expectedData(lane).U)
      dut.io.sparseReq.bits.lanes(laneInBeat).bits.offset
        .expect(expectedOffsets(lane).U)
    }
    val id = dut.io.sparseReq.bits.id.peek().litValue
    dut.clock.step()
    dut.io.sparseReq.ready.poke(false.B)

    dut.io.sparseResp.valid.poke(true.B)
    dut.io.sparseResp.bits.id.poke(id.U)
    for (laneInBeat <- 0 until params.sparseLaneWidth) {
      dut.io.sparseResp.bits.data(laneInBeat)
        .poke(response(laneBase + laneInBeat).U)
    }
    dut.clock.step()
    dut.io.sparseResp.valid.poke(false.B)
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

  private def expectTaskRespCounts(dut: VecGroup, expected: Map[Int, Int]): Unit = {
    var seen = Set.empty[Int]
    while (seen.size < expected.size) {
      waitFor(dut, dut.io.taskResp.valid.peek().litToBoolean, "task response")
      val slot = dut.io.taskResp.bits.slotId.peek().litValue.toInt
      assert(expected.contains(slot), s"unexpected task response slot $slot")
      assert(!seen.contains(slot), s"duplicate task response slot $slot")
      dut.io.taskResp.bits.executedInsts.expect(expected(slot).U)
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
        (BigInt(0b00001) << 20) |
        (BigInt(shiftOp & 0x7) << 17) |
        (BigInt(imm & 0x1f) << 12) |
        (BigInt(vrs1 & 0x1f) << 7))

  private def vectorSfuRaw(op: Int, vrs1: Int = 0, vb: Boolean = false): BigInt =
    raw(0x20,
      (if (vb) BigInt(1) << 25 else BigInt(0)) |
        (BigInt(0b00010) << 20) |
        (BigInt(op & 0x3f) << 12) |
        (BigInt(vrs1 & 0x1f) << 7))

  private def vectorConvertRaw(op: Int, rm: Int, vrs1: Int = 0, vb: Boolean = false): BigInt =
    raw(0x20,
      (if (vb) BigInt(1) << 25 else BigInt(0)) |
        (BigInt(0b00010) << 20) |
        (BigInt(0b01) << 18) |
        (BigInt(op & 0x7) << 15) |
        (BigInt(rm & 0x7) << 12) |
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

  private def scalarBitwiseRaw(dst: Int, lut: Int): BigInt = {
    val func8 = (1 << 2) | ((lut >> 2) & 0x3)
    val func2 = lut & 0x3
    raw(0x3e,
      (BigInt(dst & 0x7) << 23) |
        (BigInt(func8) << 15) |
        (BigInt(func2) << 10))
  }

  private def muxExpected(a: Vector[BigInt], b: Vector[BigInt], mask: BigInt): Vector[BigInt] =
    Vector.tabulate(a.length) { lane =>
      if (mask.testBit(lane)) b(lane) else a(lane)
    }

  private val u32Mask = (BigInt(1) << 32) - 1
  private def u32(value: BigInt): BigInt = value & u32Mask
  private def signed32(value: BigInt): BigInt = {
    val word = u32(value)
    if (word.testBit(31)) word - (BigInt(1) << 32) else word
  }

  private def sparseDynLoadRaw(vrs1: Int, vrs2: Int, s1: Int, s2: Int, vb: Boolean = false): BigInt =
    raw(0x18,
      (if (vb) BigInt(1) << 25 else BigInt(0)) |
        (BigInt(vrs2 & 0x1f) << 20) |
        (BigInt(vrs1 & 0x1f) << 15) |
        (BigInt(s2 & 0x7) << 12) |
        (BigInt(s1 & 0x7) << 7))

  private def sparseIndexedLoadRaw(vrs1: Int, vrs2: Int, s2: Int, vb: Boolean = false): BigInt =
    raw(0x12,
      (if (vb) BigInt(1) << 25 else BigInt(0)) |
        (BigInt(vrs2 & 0x1f) << 20) |
        (BigInt(vrs1 & 0x1f) << 15) |
        (BigInt(s2 & 0x7) << 12))

  it should "cover scalar, LSU, ALU, SFU, mux, shuffle, and multi-task group flows" in {
    val scenarios = ArrayBuffer.empty[(String, VecGroup => Unit)]
    def scenario(name: String)(body: VecGroup => Unit): Unit =
      scenarios += name -> { dut =>
        clearInputs(dut)
        dut.clock.step(2)
        withClue(s"$name: ")(body(dut))
      }

      scenario("scalar-register broadcast metadata timing") { dut =>
      val fallback = laneData(0x500)
      val allOnes = Vector.fill(params.laneWidth)(BigInt("ffffffff", 16))

      enqueueTask(dut, instCount = 7)
      val thread = feedNextInst(dut, raw(0x10), 0x1000, "broadcast fallback load")
      issueLoadResponses(dut, fallback)

      feedInst(dut, thread, scalarBitwiseRaw(dst = 1, lut = 1), 0)
      feedInst(dut, thread, scalarBitwiseRaw(dst = 2, lut = 0), 0)

      val maskedScalarBroadcast = raw(0x10,
        (BigInt(10) << 20) | (BigInt(2) << 12) | (BigInt(1) << 7))
      feedInst(dut, thread, maskedScalarBroadcast, 0)
      feedInst(dut, thread, raw(0x11), 0x2000)
      completeStore(dut, expectStoreRequests(dut, fallback, baseAddr = 0x2000))

      val scalarBroadcast = raw(0x10, (BigInt(4) << 12) | (BigInt(1) << 7))
      feedInst(dut, thread, scalarBroadcast, 0)
      feedInst(dut, thread, raw(0x11), 0x3000)
      completeStore(dut, expectStoreRequests(dut, allOnes, baseAddr = 0x3000))

      waitForTaskResp(dut, slotId = 0, executedInsts = 7)
      }

      scenario("URAM SparseMem and GPR broadcast32 sources") { dut =>
      clearInputs(dut)
      val uramValue = BigInt("11223344", 16)
      val sparseValue = BigInt("55667788", 16)
      val gprValue = BigInt("99aabbcc", 16)

      enqueueTask(dut, instCount = 6)
      val thread = feedNextInst(dut, raw(0x10, BigInt(2) << 12), 0x1000,
        "URAM broadcast instruction")
      dut.io.uramReq.ready.poke(true.B)
      waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean, "URAM broadcast request")
      dut.io.uramReq.bits.address.expect(0x1000.U)
      dut.io.uramReq.bits.mask.expect(1.U)
      val uramId = dut.io.uramReq.bits.id.peek().litValue
      dut.clock.step()
      dut.io.uramReq.ready.poke(false.B)
      dut.io.uramResp.valid.poke(true.B)
      dut.io.uramResp.bits.id.poke(uramId.U)
      dut.io.uramResp.bits.data(0).poke(uramValue.U)
      dut.clock.step()
      dut.io.uramResp.valid.poke(false.B)
      feedInst(dut, thread, raw(0x11), 0x2000)
      completeStore(dut, expectStoreRequests(dut,
        Vector.fill(params.laneWidth)(uramValue), baseAddr = 0x2000))

      feedInst(dut, thread, raw(0x10, BigInt(3) << 12), 0x3000)
      dut.io.sparseReq.ready.poke(true.B)
      waitFor(dut, dut.io.sparseReq.valid.peek().litToBoolean, "SparseMem broadcast request")
      dut.io.sparseReq.bits.baseAddress.expect(0x3000.U)
      dut.io.sparseReq.bits.lanes(0).valid.expect(true.B)
      for (lane <- 1 until params.sparseLaneWidth) {
        dut.io.sparseReq.bits.lanes(lane).valid.expect(false.B)
      }
      val sparseId = dut.io.sparseReq.bits.id.peek().litValue
      dut.clock.step()
      dut.io.sparseReq.ready.poke(false.B)
      dut.io.sparseResp.valid.poke(true.B)
      dut.io.sparseResp.bits.id.poke(sparseId.U)
      dut.io.sparseResp.bits.data(0).poke(sparseValue.U)
      dut.clock.step()
      dut.io.sparseResp.valid.poke(false.B)
      feedInst(dut, thread, raw(0x11), 0x4000)
      completeStore(dut, expectStoreRequests(dut,
        Vector.fill(params.laneWidth)(sparseValue), baseAddr = 0x4000))

      feedInst(dut, thread, raw(0x10, BigInt(5) << 12), gprValue)
      feedInst(dut, thread, raw(0x11), 0x5000)
      completeStore(dut, expectStoreRequests(dut,
        Vector.fill(params.laneWidth)(gprValue), baseAddr = 0x5000))

      waitForTaskResp(dut, slotId = 0, executedInsts = 6)
      }

      scenario("consecutive independent local broadcasts") { dut =>
      clearInputs(dut)
      enqueueTask(dut, instCount = 1, slotId = 0)
      enqueueTask(dut, instCount = 1, slotId = 1)

      waitFor(dut,
        dut.io.instReq(0).valid.peek().litToBoolean && dut.io.instReq(1).valid.peek().litToBoolean,
        "two local-broadcast fetch requests")
      dut.io.instReq(0).ready.poke(true.B)
      dut.io.instReq(1).ready.poke(true.B)
      dut.clock.step()
      dut.io.instReq(0).ready.poke(false.B)
      dut.io.instReq(1).ready.poke(false.B)

      val gprBroadcast = raw(0x10, BigInt(5) << 12)
      dut.io.instResp(0).dst(0).poke(true.B)
      dut.io.instResp(0).inst.raw.poke(gprBroadcast.U)
      dut.io.instResp(0).inst.data.poke(BigInt("11223344", 16).U)
      dut.io.instResp(1).dst(1).poke(true.B)
      dut.io.instResp(1).inst.raw.poke(gprBroadcast.U)
      dut.io.instResp(1).inst.data.poke(BigInt("aabbccdd", 16).U)
      dut.clock.step()
      dut.io.instResp.poke(0.U.asTypeOf(Vec(params.instQueueBank, new VecInstFetchResp(params))))

      val responseCycles = collection.mutable.ArrayBuffer[Int]()
      val responseSlots = collection.mutable.Set[BigInt]()
      var cycle = 0
      while (responseSlots.size < 2) {
        assert(cycle < 32, "timeout waiting for pipelined local-broadcast responses")
        dut.io.uramReq.valid.expect(false.B)
        dut.io.sparseReq.valid.expect(false.B)
        if (dut.io.taskResp.valid.peek().litToBoolean) {
          dut.io.taskResp.bits.executedInsts.expect(1.U)
          responseCycles += cycle
          responseSlots += dut.io.taskResp.bits.slotId.peek().litValue
        }
        dut.clock.step()
        cycle += 1
      }

      assert(responseSlots.toSet == Set(BigInt(0), BigInt(1)))
      assert(responseCycles(1) == responseCycles(0) + 1,
        s"local broadcasts retired at cycles ${responseCycles.mkString(", ")}")
      }

      scenario("regular scalar transfers through GPR URAM and SparseMem") { dut =>
      clearInputs(dut)
      val gprValue = BigInt("1122334455667788", 16)
      val uramValue = BigInt("aabbccdd10203040", 16)
      val sparseValue = BigInt("1234abcd55667788", 16)

      enqueueTask(dut, instCount = 6)
      val g2s = raw(0x10, (BigInt(1) << 23) | (BigInt(1) << 17))
      val thread = feedNextInst(dut, g2s, gprValue, "g2s")

      val s2uFromS1 = raw(0x11, (BigInt(1) << 15) | (BigInt(2) << 12))
      feedInst(dut, thread, s2uFromS1, 0x1000)
      completeUramScalarWrite(dut, address = 0x1000, value = gprValue)

      val u2s = raw(0x10, (BigInt(2) << 23) | (BigInt(6) << 12))
      feedInst(dut, thread, u2s, 0x2000)
      completeUramScalarRead(dut, address = 0x2000, value = uramValue)

      val s2smFromS2 = raw(0x11, (BigInt(2) << 15) | (BigInt(3) << 12))
      feedInst(dut, thread, s2smFromS2, 0x3000)
      completeSparseScalar(dut, isWrite = true, base = 0x3000, value = uramValue)

      val sm2s = raw(0x10, (BigInt(3) << 23) | (BigInt(7) << 12))
      feedInst(dut, thread, sm2s, 0x4000)
      completeSparseScalar(dut, isWrite = false, base = 0x4000, value = sparseValue)

      val s2uFromS3 = raw(0x11, (BigInt(3) << 15) | (BigInt(2) << 12))
      feedInst(dut, thread, s2uFromS3, 0x5000)
      completeUramScalarWrite(dut, address = 0x5000, value = sparseValue)

      waitForTaskResp(dut, slotId = 0, executedInsts = 6)
      }

      scenario("regular SparseMem vectors with byte offsets") { dut =>
      clearInputs(dut)
      val zeros = Vector.fill(params.laneWidth)(BigInt(0))
      val loaded = laneData(0x700)
      val offsets = Vector.tabulate(params.laneWidth)(lane => BigInt(lane * params.sparseWordBytes))
      val fullMask = (BigInt(1) << params.sparseLaneWidth) - 1

      enqueueTask(dut, instCount = 2)
      val thread = feedNextInst(dut, raw(0x10, BigInt(1) << 12), 0x6000, "sm2v")
      for (beat <- 0 until params.sparseBeatCount) {
        completeSparseBeat(dut, beat, expectedBase = 0x6000, expectedMask = fullMask,
          expectedData = zeros, expectedOffsets = offsets, response = loaded)
      }

      feedInst(dut, thread, raw(0x11, BigInt(1) << 12), 0x7000)
      for (beat <- 0 until params.sparseBeatCount) {
        completeSparseBeat(dut, beat, expectedBase = 0x7000, expectedMask = fullMask,
          expectedData = loaded, expectedOffsets = offsets, response = zeros)
      }

      waitForTaskResp(dut, slotId = 0, executedInsts = 2)
      }

      scenario("s6 and s7 masks for regular URAM and SparseMem stores") { dut =>
      clearInputs(dut)
      val input = laneData(0x800)
      val fullSparseMask = (BigInt(1) << params.sparseLaneWidth) - 1
      val offsets = Vector.tabulate(params.laneWidth)(lane => BigInt(lane * params.sparseWordBytes))

      enqueueTask(dut, instCount = 5)
      val thread = feedNextInst(dut, raw(0x10), 0x8000, "masked store source")
      issueLoadResponses(dut, input)

      feedInst(dut, thread, scalarBitwiseRaw(dst = 6, lut = 0xf), 0)
      val v2uMaskS6 = raw(0x11,
        (BigInt(1) << 22) | (BigInt(6) << 12))
      feedInst(dut, thread, v2uMaskS6, 0x9000)
      completeStore(dut, expectStoreRequests(dut, input, baseAddr = 0x9000))

      feedInst(dut, thread, scalarBitwiseRaw(dst = 7, lut = 0xf), 0)
      val v2smMaskS7 = raw(0x11,
        (BigInt(2) << 22) | (BigInt(7) << 12))
      feedInst(dut, thread, v2smMaskS7, 0xa000)
      for (beat <- 0 until params.sparseBeatCount) {
        completeSparseBeat(dut, beat, expectedBase = 0xa000, expectedMask = fullSparseMask,
          expectedData = input, expectedOffsets = offsets, response = input)
      }

      waitForTaskResp(dut, slotId = 0, executedInsts = 5)
      }

      scenario("sparse dynamic base and masks from scalar registers") { dut =>
      clearInputs(dut)

      val offsets = Vector.tabulate(params.laneWidth)(lane => BigInt(lane * 4))
      val selected = Vector.tabulate(params.laneWidth)(lane => lane % 5 == 1 || lane % 7 == 3)
      val fallback = offsets.zip(selected).map { case (offset, take) =>
        if (take) offset + 1 else offset
      }
      val scalarMask = selected.zipWithIndex.foldLeft(BigInt(0)) {
        case (mask, (true, lane)) => mask.setBit(lane)
        case (mask, _) => mask
      }
      val sparseLoaded = laneData(0x900)
      val sparseResult = Vector.tabulate(params.laneWidth) { lane =>
        if (selected(lane)) sparseLoaded(lane) else fallback(lane)
      }
      val sparseBase = (BigInt(1) << params.sparsememAddrBits) - 1
      val beatMask = (BigInt(1) << params.sparseLaneWidth) - 1

      enqueueTask(dut, instCount = 8)
      val thread = feedNextInst(dut, scalarBitwiseRaw(dst = 1, lut = 1), 0, "set sparse base")
      feedInst(dut, thread, raw(0x10), 0x1000)
      issueLoadResponses(dut, fallback)
      feedInst(dut, thread, raw(0x10, BigInt(1) << 25), 0x2000)
      issueLoadResponses(dut, offsets)
      feedInst(dut, thread, vectorCmpRaw(vrs1 = 0, vrs2 = 16, sd = 2, pred = 1), 0)

      // Dynamic sparse uses s1 as the base and s2 as the lane predicate.
      feedInst(dut, thread, sparseDynLoadRaw(vrs1 = 0, vrs2 = 16, s1 = 1, s2 = 2), 0)
      feedInst(dut, thread, scalarBitwiseRaw(dst = 2, lut = 0), 0)
      feedInst(dut, thread, sparseIndexedLoadRaw(vrs1 = 0, vrs2 = 16, s2 = 2, vb = true), 0x12345678)
      for (beat <- 0 until params.sparseBeatCount) {
        completeSparseBeat(
          dut,
          beat,
          expectedBase = sparseBase,
          expectedMask = (scalarMask >> (beat * params.sparseLaneWidth)) & beatMask,
          expectedData = fallback,
          expectedOffsets = offsets,
          response = sparseResult
        )
      }

      // The following indexed request sees the newly written zero predicate.
      // SparseMem returns vrs1 unchanged for masked-off lanes.
      feedInst(dut, thread, raw(0x11, BigInt(16) << 15), 0x3000)
      for (beat <- 0 until params.sparseBeatCount) {
        completeSparseBeat(
          dut,
          beat,
          expectedBase = BigInt("12345678", 16),
          expectedMask = 0,
          expectedData = sparseResult,
          expectedOffsets = offsets,
          response = sparseResult
        )
      }

      completeStore(dut, expectStoreRequests(dut, sparseResult, baseAddr = 0x3000))
      waitForTaskResp(dut, slotId = 0, executedInsts = 8)
      }

      scenario("continuous dependency chain across both vector queues") { dut =>
      clearInputs(dut)

      val loadQ0 = raw(0x10)
      val loadQ1 = raw(0x10, BigInt(1) << 25)
      val storeQ1 = raw(0x11, BigInt(16) << 15)
      val inputA = Vector.tabulate(params.laneWidth)(lane => BigInt(lane + 1))
      val inputB = Vector.tabulate(params.laneWidth)(lane => BigInt(lane + 3))

      // q0/q1 after each instruction:
      //   A/B -> C=A+B -> D=C-B=A -> M=C*D -> R=M+C
      //   -> S=R<<1 -> T=S+M. The final add reads q0 offsets 0 and 1,
      // so this also checks that distinct in-flight versions are addressed correctly.
      val expected = inputA.zip(inputB).map { case (a, b) =>
        val c = u32(a + b)
        val d = u32(c - b)
        val m = u32(c * d)
        val r = u32(m + c)
        val s = u32(r << 1)
        u32(s + m)
      }

      enqueueTask(dut, instCount = 9)
      val thread = feedNextInst(dut, loadQ0, 0x1000, "dependency-chain q0 load")
      feedInst(dut, thread, loadQ1, 0x2000)
      feedInst(dut, thread, vectorIntRaw(0x04, vrs1 = 0, vrs2 = 16), 0)

      issueLoadResponses(dut, inputA)
      issueLoadResponses(dut, inputB)

      feedInst(dut, thread, vectorIntRaw(0x05, vrs1 = 0, vrs2 = 16, vb = true), 0)
      feedInst(dut, thread, vectorIntRaw(0x06, vrs1 = 0, vrs2 = 16), 0)
      feedInst(dut, thread, vectorIntRaw(0x04, vrs1 = 0, vrs2 = 1, vb = true), 0)
      feedInst(dut, thread, vectorShiftRaw(shiftOp = 1, vrs1 = 16, imm = 1), 0)
      feedInst(dut, thread, vectorIntRaw(0x04, vrs1 = 0, vrs2 = 1, vb = true), 0)
      feedInst(dut, thread, storeQ1, 0x3000)

      completeStore(dut, expectStoreRequests(dut, expected, baseAddr = 0x3000))
      waitForTaskResp(dut, slotId = 0, executedInsts = 9)
      }

      scenario("unsigned and signed int32 max and min encodings") { dut =>
      clearInputs(dut)

      val loadQ0 = raw(0x10)
      val loadQ1 = raw(0x10, BigInt(1) << 25)
      val inputA = Vector.tabulate(params.laneWidth) { lane =>
        Seq[BigInt](0xffffffffL, 0x80000000L, 7, 0x7fffffffL)(lane & 3)
      }
      val inputB = Vector.tabulate(params.laneWidth) { lane =>
        Seq[BigInt](0, 0x7fffffffL, 0xfffffffeL, 0x80000001L)(lane & 3)
      }
      val expectedMax = inputA.zip(inputB).map { case (a, b) =>
        if (signed32(a) > signed32(b)) u32(a) else u32(b)
      }
      val expectedMin = inputA.zip(inputB).map { case (a, b) =>
        if (signed32(a) < signed32(b)) u32(a) else u32(b)
      }
      val expectedMaxU = inputA.zip(inputB).map { case (a, b) =>
        if (u32(a) > u32(b)) u32(a) else u32(b)
      }
      val expectedMinU = inputA.zip(inputB).map { case (a, b) =>
        if (u32(a) < u32(b)) u32(a) else u32(b)
      }

      enqueueTask(dut, instCount = 10)
      val thread = feedNextInst(dut, loadQ0, 0x1000, "int32 max/min q0 load")
      feedInst(dut, thread, loadQ1, 0x2000)
      feedInst(dut, thread, vectorIntRaw(0x08, vrs1 = 0, vrs2 = 16), 0)

      issueLoadResponses(dut, inputA)
      issueLoadResponses(dut, inputB)

      feedInst(dut, thread, vectorIntRaw(0x09, vrs1 = 1, vrs2 = 16, vb = true), 0)
      feedInst(dut, thread, vectorIntRaw(0x0a, vrs1 = 1, vrs2 = 17), 0)
      feedInst(dut, thread, vectorIntRaw(0x0b, vrs1 = 2, vrs2 = 17, vb = true), 0)

      Seq(
        (1, 0x3000, expectedMaxU),
        (17, 0x4000, expectedMinU),
        (0, 0x5000, expectedMax),
        (16, 0x6000, expectedMin)
      ).foreach { case (vrs1, address, expected) =>
        feedInst(dut, thread, raw(0x11, BigInt(vrs1) << 15), address)
        completeStore(dut, expectStoreRequests(dut, expected, baseAddr = address))
      }

      waitForTaskResp(dut, slotId = 0, executedInsts = 10)
      }

      scenario("exp2 and reciprocal dependency chain through the SFU") { dut =>
      clearInputs(dut)

      val input = Vector.fill(params.laneWidth)(BigInt(0))
      val expected = Vector.fill(params.laneWidth)(BigInt("3f800000", 16))
      val loadRaw = raw(0x10)
      val storeRaw = raw(0x11)

      enqueueTask(dut, instCount = 4)
      val thread = feedNextInst(dut, loadRaw, 0x1000, "SFU task load")
      issueLoadResponses(dut, input)
      feedInst(dut, thread, vectorSfuRaw(op = 1, vrs1 = 0, vb = true), 0)
      feedInst(dut, thread, vectorSfuRaw(op = 5, vrs1 = 16), 0)
      feedInst(dut, thread, storeRaw, 0x2000)

      completeStore(dut, expectStoreRequests(dut, expected, baseAddr = 0x2000))
      waitForTaskResp(dut, slotId = 0, executedInsts = 4)
      }

      scenario("Convert through register-file writeback and task retirement") { dut =>
      clearInputs(dut)

      val cases = Vector(
        BigInt("01000001", 16) -> BigInt("4b800001", 16),
        BigInt("feffffff", 16) -> BigInt("cb800000", 16),
        BigInt(1) -> BigInt("3f800000", 16),
        BigInt("ffffffff", 16) -> BigInt("bf800000", 16)
      )
      val input = Vector.tabulate(params.laneWidth)(lane => cases(lane % cases.length)._1)
      val expected = Vector.tabulate(params.laneWidth)(lane => cases(lane % cases.length)._2)
      val loadRaw = raw(0x10)
      val storeQueue1Raw = raw(0x11, BigInt(16) << 15)

      enqueueTask(dut, instCount = 3)
      val thread = feedNextInst(dut, loadRaw, 0x1000, "Convert task load")
      issueLoadResponses(dut, input)
      feedInst(dut, thread, vectorConvertRaw(op = 0, rm = 3, vrs1 = 0, vb = true), 0)
      feedInst(dut, thread, storeQueue1Raw, 0x2000)

      completeStore(dut, expectStoreRequests(dut, expected, baseAddr = 0x2000))
      waitForTaskResp(dut, slotId = 0, executedInsts = 3)
      }

      scenario("held mux request and scalar mask across thread arbitration") { dut =>
      clearInputs(dut)
      dut.io.taskResp.ready.poke(false.B)

      val inputA = laneData(0x1100)
      val inputB = laneData(0x2200)
      val otherThreadInput = laneData(0x3300)
      val loadRaw = raw(0x10)
      val loadQueue1Raw = raw(0x10, BigInt(1) << 25)
      val storeRaw = raw(0x11)
      val muxRaw = vectorMuxRaw(vrs1 = 0, vrs2 = 16, s2 = 0)

      enqueueTask(dut, instCount = 5, slotId = 0)
      enqueueTask(dut, instCount = 1, slotId = 1)

      // Prepare two known vector versions and an all-one scalar predicate in thread 0.
      feedInst(dut, thread = 0, instRaw = loadRaw, instData = 0x1000)
      issueLoadResponses(dut, inputA)
      feedInst(dut, thread = 0, instRaw = loadQueue1Raw, instData = 0x2000)
      issueLoadResponses(dut, inputB)
      feedInst(dut, thread = 0, scalarBitwiseRaw(dst = 0, lut = 0xf), instData = 0)

      // Make thread 0's mux and thread 1's load contend at the vector issue arbiter.
      // Their pointers use different instruction banks, so both fetches complete together.
      waitFor(dut,
        dut.io.instReq(0).valid.peek().litToBoolean && dut.io.instReq(1).valid.peek().litToBoolean,
        "mux and competing load fetches")
      dut.io.instReq(0).bits.ptr.expect(3.U)
      dut.io.instReq(1).bits.ptr.expect(0.U)
      dut.io.instReq(0).ready.poke(true.B)
      dut.io.instReq(1).ready.poke(true.B)
      dut.clock.step()
      dut.io.instReq(0).ready.poke(false.B)
      dut.io.instReq(1).ready.poke(false.B)

      dut.io.instResp(1).dst(0).poke(true.B)
      dut.io.instResp(1).inst.raw.poke(muxRaw.U)
      dut.io.instResp(0).dst(1).poke(true.B)
      dut.io.instResp(0).inst.raw.poke(loadRaw.U)
      dut.io.instResp(0).inst.data.poke(0x3000.U)
      dut.clock.step()
      dut.io.instResp.poke(0.U.asTypeOf(Vec(params.instQueueBank, new VecInstFetchResp(params))))

      // Both requests must survive arbitration while the mux also spends a scalar-read cycle.
      issueLoadResponses(dut, otherThreadInput)

      // An all-one mask selects inputB. Observing it at the later store also proves
      // that the mux kept thread 0's request metadata while thread 1 was at the head.
      feedInst(dut, thread = 0, instRaw = storeRaw, instData = 0x4000)
      completeStore(dut, expectStoreRequests(dut, inputB, baseAddr = 0x4000))

      dut.io.taskResp.ready.poke(true.B)
      expectTaskRespCounts(dut, Map(0 -> 5, 1 -> 1))
      }

      scenario("LSU shuffle and paced multi-task paths") { dut =>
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
          dut.io.taskIn.bits.csr.uramChannelStride.foreach(_.poke(params.uramChannelBytes.U))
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
    compiled.runParallel(scenarios.toSeq: _*)
  }
}
