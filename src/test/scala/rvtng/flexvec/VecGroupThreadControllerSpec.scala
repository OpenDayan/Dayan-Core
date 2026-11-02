package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecGroupThreadControllerSpec extends AnyFlatSpec with rvtng.ParallelChiselSim {
  behavior of "VecGroupThreadController"

  private val params = VecParams(
    maxInstCount = 16,
    maxInflightBlock = 2,
    maxThreadCount = 4,
    maxVecGroup = 1,
    maxVecSubCore = 4
  )
  private lazy val compiled = compileCached(
    "flexvec-thread-controller", new VecGroupThreadController(params))

  private def vforkPayload(pro0: Int, pro1: Int, loop: Int, epi1: Int, epi0: Int): BigInt =
    BigInt(epi0 & 0xff) << 32 |
      BigInt(epi1 & 0xff) << 24 |
      BigInt(loop & 0xff) << 16 |
      BigInt(pro1 & 0xff) << 8 |
      BigInt(pro0 & 0xff)

  private def clearInputs(
    dut: VecGroupThreadController,
    testParams: VecParams = params
  ): Unit = {
    dut.io.groupId.poke(0.U)
    dut.io.threadId.poke(0.U)
    dut.io.taskIn.valid.poke(false.B)
    dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(testParams)))
    dut.io.taskResp.ready.poke(true.B)
    dut.io.instReq.ready.poke(true.B)
    dut.io.instResp.poke(0.U.asTypeOf(Vec(testParams.instQueueBank, new VecInstFetchResp(testParams))))
    dut.io.issueReq.ready.poke(true.B)
    dut.io.issueResp.valid.poke(false.B)
    dut.io.issueResp.bits.poke(0.U.asTypeOf(new VecGroupIssueResp(testParams)))
    dut.io.writeSchedule.valid.poke(false.B)
    dut.io.writeSchedule.bits.poke(0.U.asTypeOf(new VecGroupWriteSchedule(testParams)))
    dut.io.scalarIssueReq.ready.poke(true.B)
    dut.io.scalarIssueResp.valid.poke(false.B)
    dut.io.scalarIssueResp.bits.poke(0.U.asTypeOf(new VecGroupScalarIssueResp(testParams)))
    dut.io.vectorScalarResp.valid.poke(false.B)
    dut.io.vectorScalarResp.bits.poke(0.U)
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
    enqueueDynamicTask(dut, instCount = 1)
  }

  private def enqueueDynamicTask(
    dut: VecGroupThreadController,
    instCount: Int,
    slotId: Int = 0,
    coords: Seq[Int] = Seq.fill(4)(0),
    testParams: VecParams = params
  ): Unit = {
    require(coords.size == 4)
    dut.io.taskIn.valid.poke(true.B)
    dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(testParams)))
    dut.io.taskIn.bits.slotId.poke(slotId.U)
    dut.io.taskIn.bits.startSlot.poke(0.U)
    dut.io.taskIn.bits.instCount.poke(instCount.U)
    dut.io.taskIn.bits.cmd.raw.poke((BigInt(1) << 40).U)
    dut.io.taskIn.bits.coord.d2.poke(coords(0).U)
    dut.io.taskIn.bits.coord.d3.poke(coords(1).U)
    dut.io.taskIn.bits.coord.d4.poke(coords(2).U)
    dut.io.taskIn.bits.coord.d5.poke(coords(3).U)
    dut.io.taskIn.ready.expect(true.B)
    dut.clock.step()
    dut.io.taskIn.valid.poke(false.B)
  }

  private def vectorLoadRaw: BigInt =
    BigInt("010000", 2) << 26

  private def vectorStoreFromScalarRaw: BigInt =
    (BigInt("010001", 2) << 26) | (BigInt("010", 2) << 12)

  private def vectorMaskedStoreRaw(vrs1: Int, mask: Int): BigInt =
    (BigInt("010001", 2) << 26) |
      (BigInt(1) << 22) |
      (BigInt(vrs1 & 0x1f) << 15) |
      (BigInt(mask & 0x7) << 12)

  private def vectorIntRaw(func8: Int = 0x04, vrs1: Int = 0, vrs2: Int = 0): BigInt =
    (BigInt("100001", 2) << 26) |
      (BigInt(vrs2 & 0x1f) << 20) |
      (BigInt(vrs1 & 0x1f) << 15) |
      (BigInt(func8 & 0xff) << 7)

  private def vectorFpAddRaw(rm: Int, vrs1: Int, vrs2: Int): BigInt =
    (BigInt("100010", 2) << 26) |
      (BigInt(vrs2 & 0x1f) << 20) |
      (BigInt(vrs1 & 0x1f) << 15) |
      (BigInt(rm & 0x7) << 7)

  private def vectorShiftRaw(op: Int, amount: Int, vrs1: Int): BigInt =
    (BigInt("100000", 2) << 26) |
      (BigInt("00001", 2) << 20) |
      (BigInt(op & 0x7) << 17) |
      (BigInt(amount & 0x1f) << 12) |
      (BigInt(vrs1 & 0x1f) << 7)

  private def vectorSfuRaw(
    op: Int,
    vrs1: Int,
    vb: Boolean = false,
    fast: Boolean = false
  ): BigInt =
    (BigInt("100000", 2) << 26) |
      (if (vb) BigInt(1) << 25 else BigInt(0)) |
      (BigInt("00010", 2) << 20) |
      (if (fast) BigInt(1) << 17 else BigInt(0)) |
      (BigInt(op & 0x1f) << 12) |
      (BigInt(vrs1 & 0x1f) << 7)

  private def vectorConvertRaw(op: Int, rm: Int, vrs1: Int, vb: Boolean = false): BigInt =
    (BigInt("100000", 2) << 26) |
      (if (vb) BigInt(1) << 25 else BigInt(0)) |
      (BigInt("00010", 2) << 20) |
      (BigInt("01", 2) << 18) |
      (BigInt(op & 0x7) << 15) |
      (BigInt(rm & 0x7) << 12) |
      (BigInt(vrs1 & 0x1f) << 7)

  private def vectorSparseRaw(op6: Int, vrs1: Int = 4, vrs2: Int = 4): BigInt =
    (BigInt(op6 & 0x3f) << 26) |
      (BigInt(vrs2 & 0x1f) << 20) |
      (BigInt(vrs1 & 0x1f) << 15)

  private def vectorCmpRaw(vrs1: Int = 0, vrs2: Int = 0, sd: Int = 0): BigInt =
    (BigInt("100011", 2) << 26) |
      (BigInt(vrs2 & 0x1f) << 20) |
      (BigInt(vrs1 & 0x1f) << 15) |
      (BigInt(sd & 0x7) << 12) |
      (BigInt(1) << 10)

  private def scalarIteratorRaw(vector: Boolean, selector: Int, dst: Int = 0): BigInt =
    (BigInt("111110", 2) << 26) |
      (BigInt(dst & 0x7) << 23) |
      (BigInt(if (vector) 3 else 2) << 15) |
      (BigInt(selector & 0x3) << 10)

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
    dut.clock.step()

    dut.io.instResp(0).dst(0).poke(true.B)
    dut.io.instResp(0).inst.raw.poke((BigInt(0x84000000L) | BigInt(pc)).U)
    dut.io.instResp(0).inst.data.poke(pc.U)
    dut.clock.step()
    dut.io.instResp.poke(0.U.asTypeOf(Vec(params.instQueueBank, new VecInstFetchResp(params))))

    waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
    dut.io.issueReq.valid.expect(true.B)
    dut.io.issueReq.bits.threadId.expect(0.U)
    dut.io.issueReq.bits.writesVec.expect(true.B)
    dut.io.issueReq.bits.variableLatency.expect(false.B)
    dut.clock.step()
  }

  private def supplyDynamicInst(
    dut: VecGroupThreadController,
    pc: Int,
    instRaw: BigInt,
    instData: BigInt = 0,
    testParams: VecParams = params
  ): Unit = {
    waitFor(dut.io.instReq.valid.peek().litToBoolean, dut)
    dut.io.instReq.bits.ptr.expect(pc.U)
    dut.clock.step()

    dut.io.instResp(0).dst(0).poke(true.B)
    dut.io.instResp(0).inst.raw.poke(instRaw.U)
    dut.io.instResp(0).inst.data.poke(instData.U)
    dut.clock.step()
    dut.io.instResp.poke(0.U.asTypeOf(Vec(testParams.instQueueBank, new VecInstFetchResp(testParams))))
  }

  it should "issue static vFork ranges in task order and complete the task" in {
    simulate(new VecGroupThreadController(params)) { dut =>
      clearInputs(dut)
      enqueueTask(dut)

      driveInst(dut, pc = 0, ptr = 4)
      driveInst(dut, pc = 1, ptr = 5)
      driveInst(dut, pc = 2, ptr = 6)
      driveInst(dut, pc = 3, ptr = 7)
      driveInst(dut, pc = 4, ptr = 8)

      // The final fixed-latency write remains tracked after the last issue.
      // Completion must wait for that writeback, not merely for PC exhaustion.
      dut.clock.step(2)
      dut.io.taskResp.valid.expect(false.B)
      waitFor(dut.io.taskResp.valid.peek().litToBoolean, dut)
      dut.io.taskResp.valid.expect(true.B)
      dut.io.taskResp.bits.slotId.expect(1.U)
      dut.io.taskResp.bits.executedInsts.expect(5.U)
      dut.clock.step()
      dut.io.taskResp.valid.expect(false.B)
    }
  }

  it should "advance all hardware iterators through loop and epilogue coordinates" in {
    val iteratorCases = Seq(
      (false, 2, 0x1000, 7, 11),
      (true, 3, 0x2000, 13, 17)
    )
    val expected = Seq(
      (0, 0, 0),
      (1, 0, 0),
      (2, 0, 0),
      (2, 1, 0),
      (2, 2, 0),
      (3, 0, 0),
      (1, 0, 1),
      (2, 0, 1),
      (2, 1, 1),
      (2, 2, 1),
      (3, 0, 1),
      (4, 0, 0)
    )

    iteratorCases.foreach { case (vector, selector, base, dim0Stride, dim1Stride) =>
      simulate(new VecGroupThreadController(params)) { dut =>
        clearInputs(dut)
        dut.io.taskIn.valid.poke(true.B)
        dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
        dut.io.taskIn.bits.instCount.poke(5.U)
        dut.io.taskIn.bits.cmd.raw.poke(
          vforkPayload(pro0 = 1, pro1 = 2, loop = 3, epi1 = 4, epi0 = 5).U)
        dut.io.taskIn.bits.csr.dim0.poke(2.U)
        dut.io.taskIn.bits.csr.dim1.poke(1.U)
        if (vector) {
          dut.io.taskIn.bits.vBase(selector).poke(base.U)
          dut.io.taskIn.bits.csr.v(selector).dim0Stride.poke(dim0Stride.U)
          dut.io.taskIn.bits.csr.v(selector).dim1Stride.poke(dim1Stride.U)
        } else {
          dut.io.taskIn.bits.sBase(selector).poke(base.U)
          dut.io.taskIn.bits.csr.s(selector).dim0Stride.poke(dim0Stride.U)
          dut.io.taskIn.bits.csr.s(selector).dim1Stride.poke(dim1Stride.U)
        }
        dut.io.taskIn.ready.expect(true.B)
        dut.clock.step()
        dut.io.taskIn.valid.poke(false.B)

        expected.foreach { case (pc, d0, d1) =>
          supplyDynamicInst(dut, pc = pc,
            instRaw = scalarIteratorRaw(vector, selector))
          waitFor(dut.io.scalarIssueReq.valid.peek().litToBoolean, dut)
          dut.io.scalarIssueReq.bits.pc.expect(pc.U)
          dut.io.scalarIssueReq.bits.op.expect(
            if (vector) VecGroupScalarOp.getV else VecGroupScalarOp.getS)
          dut.io.scalarIssueReq.bits.iterValue.expect(
            (base + d0 * dim0Stride + d1 * dim1Stride).U)
          dut.clock.step()

          dut.io.scalarIssueResp.valid.poke(true.B)
          dut.io.scalarIssueResp.bits.threadId.poke(0.U)
          dut.clock.step()
          dut.io.scalarIssueResp.valid.poke(false.B)
        }

        waitFor(dut.io.taskResp.valid.peek().litToBoolean, dut, maxCycles = 32)
        dut.io.taskResp.bits.executedInsts.expect(expected.size.U)
      }
    }
  }

  it should "select every scalar and vector hardware iterator" in {
    simulate(new VecGroupThreadController(params)) { dut =>
      clearInputs(dut)
      val scalarBases = Seq(0x100, 0x200, 0x300, 0x400)
      val vectorBases = Seq(0x1000, 0x2000, 0x3000, 0x4000)

      dut.io.taskIn.valid.poke(true.B)
      dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
      dut.io.taskIn.bits.instCount.poke(8.U)
      dut.io.taskIn.bits.cmd.raw.poke((BigInt(1) << 40).U)
      for (i <- 0 until 4) {
        dut.io.taskIn.bits.sBase(i).poke(scalarBases(i).U)
        dut.io.taskIn.bits.vBase(i).poke(vectorBases(i).U)
      }
      dut.io.taskIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.taskIn.valid.poke(false.B)

      (0 until 8).foreach { pc =>
        val vector = pc >= 4
        val selector = pc & 3
        val expected = if (vector) vectorBases(selector) else scalarBases(selector)
        supplyDynamicInst(dut, pc,
          scalarIteratorRaw(vector, selector))
        waitFor(dut.io.scalarIssueReq.valid.peek().litToBoolean, dut)
        dut.io.scalarIssueReq.bits.iterValue.expect(expected.U)
        dut.clock.step()

        dut.io.scalarIssueResp.valid.poke(true.B)
        dut.io.scalarIssueResp.bits.threadId.poke(0.U)
        dut.clock.step()
        dut.io.scalarIssueResp.valid.poke(false.B)
      }

      waitFor(dut.io.taskResp.valid.peek().litToBoolean, dut, maxCycles = 32)
      dut.io.taskResp.bits.executedInsts.expect(8.U)
    }
  }

  it should "restore epilogue iterator scopes across empty phases and backpressure" in {
    val scenarios = for {
      consumer <- Seq("gets", "getv", "load", "store")
      (dim0, dim1) <- Seq((0, 0), (0, 2), (2, 0), (1, 2))
    } yield s"$consumer-d0-$dim0-d1-$dim1" -> { (dut: VecGroupThreadController) =>
      clearInputs(dut)
      dut.io.taskResp.ready.poke(false.B)
      // All 31 nonempty combinations of the five segments, without resetting
      // between tasks. Selectors and full-width prefolded bases change each time.
      for (segments <- 1 until 32) {
        val lengths = (0 until 5).map(i => (segments >> i) & 1)
        val starts = lengths.scanLeft(0)(_ + _)
        val expected = collection.mutable.ArrayBuffer.empty[(Int, Int, Int)]
        def append(segment: Int, d0: Int, d1: Int): Unit =
          if (lengths(segment) != 0) expected += ((starts(segment), d0, d1))
        append(0, 0, 0)
        for (d1 <- 0 to dim1) {
          append(1, 0, d1)
          for (d0 <- 0 to dim0) append(2, d0, d1)
          append(3, 0, d1)
        }
        append(4, 0, 0)

        val selector = segments & 3
        val mask64 = (BigInt(1) << 64) - 1
        val base = if ((segments & 1) == 0) (BigInt(1) << 40) + segments
          else mask64 - segments
        val stride0 = 0x100 + selector * 7
        val stride1 = 0x10 + selector * 3
        val immediate = mask64 - 7
        val scalar = consumer == "gets" || consumer == "getv"
        val vector = consumer != "gets"
        val store = consumer == "store"

        dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
        dut.io.taskIn.bits.instCount.poke(starts.last.U)
        dut.io.taskIn.bits.cmd.raw.poke(
          vforkPayload(starts(1), starts(2), starts(3), starts(4), starts(5)).U)
        dut.io.taskIn.bits.csr.dim0.poke(dim0.U)
        dut.io.taskIn.bits.csr.dim1.poke(dim1.U)
        val bases = if (vector) dut.io.taskIn.bits.vBase else dut.io.taskIn.bits.sBase
        val configs = if (vector) dut.io.taskIn.bits.csr.v else dut.io.taskIn.bits.csr.s
        bases(selector).poke(base.U)
        configs(selector).dim0Stride.poke(stride0.U)
        configs(selector).dim1Stride.poke(stride1.U)
        dut.io.taskIn.valid.poke(true.B)
        dut.io.taskIn.ready.expect(true.B)
        dut.clock.step()
        dut.io.taskIn.valid.poke(false.B)

        withClue(s"$consumer dim0=$dim0 dim1=$dim1 segments=$segments: ") {
          for ((pc, d0, d1) <- expected) {
            // Hold both fetch and issue at segment boundaries to catch updates
            // caused by valid alone, including across an empty inner loop.
            dut.io.instReq.ready.poke(false.B)
            waitFor(dut.io.instReq.valid.peek().litToBoolean, dut, maxCycles = 64)
            dut.io.instReq.bits.ptr.expect(pc.U)
            dut.clock.step(2)
            dut.io.instReq.bits.ptr.expect(pc.U)
            dut.io.instReq.ready.poke(true.B)
            dut.io.issueReq.ready.poke(false.B)
            dut.io.scalarIssueReq.ready.poke(false.B)
            val raw = if (scalar) scalarIteratorRaw(vector, selector)
              else if (store) vectorStoreFromScalarRaw | (BigInt(selector) << 20)
              else vectorLoadRaw | (BigInt(selector) << 15)
            supplyDynamicInst(dut, pc, raw, immediate)
            val address = (base + d0 * stride0 + d1 * stride1) & mask64
            if (scalar) {
              waitFor(dut.io.scalarIssueReq.valid.peek().litToBoolean, dut)
              for (_ <- 0 until 3) {
                dut.io.scalarIssueReq.valid.expect(true.B)
                dut.io.scalarIssueReq.bits.iterValue.expect(address.U)
                dut.clock.step()
              }
              dut.io.scalarIssueReq.ready.poke(true.B)
              dut.clock.step()
              dut.io.scalarIssueResp.valid.poke(true.B)
              dut.clock.step()
              dut.io.scalarIssueResp.valid.poke(false.B)
            } else {
              waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
              for (_ <- 0 until 3) {
                dut.io.issueReq.valid.expect(true.B)
                dut.io.issueReq.bits.inst.data.expect(((address + immediate) & mask64).U)
                dut.clock.step()
              }
              val id = dut.io.issueReq.bits.variableId.peek().litValue
              dut.io.issueReq.ready.poke(true.B)
              dut.io.instReq.ready.poke(false.B)
              dut.clock.step(3)
              dut.io.taskResp.valid.expect(false.B)
              dut.io.issueResp.valid.poke(true.B)
              dut.io.issueResp.bits.variableId.poke(id.U)
              dut.io.issueResp.bits.isStore.poke(store.B)
              dut.clock.step()
              dut.io.issueResp.valid.poke(false.B)
            }
          }
          waitFor(dut.io.taskResp.valid.peek().litToBoolean, dut, maxCycles = 64)
          dut.io.taskResp.bits.executedInsts.expect(expected.size.U)
          dut.clock.step(2)
          dut.io.taskResp.valid.expect(true.B)
          dut.io.taskResp.bits.executedInsts.expect(expected.size.U)
          dut.io.taskResp.ready.poke(true.B)
          dut.clock.step()
          dut.io.taskResp.ready.poke(false.B)
        }
      }
    }
    compiled.runParallel(scenarios: _*)
  }

  it should "select getdim coordinates with s1 without adding a control state" in {
    simulate(new VecGroupThreadController(params)) { dut =>
      clearInputs(dut)
      val coords = Seq(11, 22, 33, 44)
      enqueueDynamicTask(dut, instCount = coords.size, coords = coords)

      coords.indices.foreach { selector =>
        val getDimRaw =
          (BigInt("111110", 2) << 26) |
            (BigInt(1) << 15) |
            (BigInt(3) << 10) |
            (BigInt(selector) << 7)
        supplyDynamicInst(dut, pc = selector, instRaw = getDimRaw)
        waitFor(dut.io.scalarIssueReq.valid.peek().litToBoolean, dut)
        dut.io.scalarIssueReq.bits.op.expect(VecGroupScalarOp.getDim)
        dut.io.scalarIssueReq.bits.coord.expect(coords(selector).U)
        dut.clock.step()

        dut.io.scalarIssueResp.valid.poke(true.B)
        dut.io.scalarIssueResp.bits.threadId.poke(0.U)
        dut.clock.step()
        dut.io.scalarIssueResp.valid.poke(false.B)
      }

      waitFor(dut.io.taskResp.valid.peek().litToBoolean, dut, maxCycles = 32)
      dut.io.taskResp.bits.executedInsts.expect(coords.size.U)
    }
  }

  it should "forward generated FP rounding mode and integer bitwise LUT fields" in {
    simulate(new VecGroupThreadController(params)) { dut =>
      clearInputs(dut)
      enqueueDynamicTask(dut, instCount = 2)

      supplyDynamicInst(dut, pc = 0, instRaw = vectorFpAddRaw(rm = 5, vrs1 = 2, vrs2 = 4))
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.aluGroup.expect(VecGroupAluGroup.fpAddSub)
      dut.io.issueReq.bits.aluOp.expect(FPAddSubGroupOp.Add)
      dut.io.issueReq.bits.rm.expect(5.U)
      dut.clock.step()

      supplyDynamicInst(dut, pc = 1, instRaw = vectorIntRaw(func8 = 0x1a, vrs1 = 4, vrs2 = 4))
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.aluGroup.expect(VecGroupAluGroup.integer)
      dut.io.issueReq.bits.aluOp.expect(IntegerGroupOp.VvBitwise)
      dut.io.issueReq.bits.imm.expect(0xa.U)
    }
  }

  it should "add the VFork-prefolded vector iterator base to regular LSU addresses" in {
    simulate(new VecGroupThreadController(params)) { dut =>
      clearInputs(dut)

      dut.io.taskIn.valid.poke(true.B)
      dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
      dut.io.taskIn.bits.instCount.poke(2.U)
      dut.io.taskIn.bits.cmd.raw.poke((BigInt(1) << 40).U)
      dut.io.taskIn.bits.vBase(2).poke(0x300.U)
      dut.io.taskIn.bits.vBase(3).poke(0x500.U)
      dut.io.taskIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.taskIn.valid.poke(false.B)

      val loadSel2 = vectorLoadRaw | (BigInt(2) << 15)
      supplyDynamicInst(dut, pc = 0, instRaw = loadSel2, instData = 0x1000)
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.subOp.expect(VecGroupSubOp.lsuRegularLoad)
      dut.io.issueReq.bits.inst.data.expect(0x1300.U)
      val loadId = dut.io.issueReq.bits.variableId.peek().litValue
      // Keep the next fetch request pending while completing the variable-latency load.
      dut.io.instReq.ready.poke(false.B)
      dut.clock.step()

      dut.io.issueResp.valid.poke(true.B)
      dut.io.issueResp.bits.threadId.poke(0.U)
      dut.io.issueResp.bits.variableId.poke(loadId.U)
      dut.io.issueResp.bits.isStore.poke(false.B)
      dut.clock.step()
      dut.io.issueResp.valid.poke(false.B)

      val storeSel3 = (BigInt("010001", 2) << 26) | (BigInt(3) << 20)
      dut.io.instReq.ready.poke(true.B)
      supplyDynamicInst(dut, pc = 1, instRaw = storeSel3, instData = 0x2000)
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.subOp.expect(VecGroupSubOp.lsuRegularStore)
      dut.io.issueReq.bits.inst.data.expect(0x2500.U)
    }
  }

  it should "apply prefetched iterator strides at nonzero loop coordinates" in {
    simulate(new VecGroupThreadController(params)) { dut =>
      clearInputs(dut)

      dut.io.taskIn.valid.poke(true.B)
      dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
      dut.io.taskIn.bits.instCount.poke(1.U)
      dut.io.taskIn.bits.cmd.raw.poke(
        vforkPayload(pro0 = 0, pro1 = 0, loop = 1, epi1 = 1, epi0 = 1).U)
      dut.io.taskIn.bits.csr.dim0.poke(2.U)
      dut.io.taskIn.bits.csr.dim1.poke(1.U)
      dut.io.taskIn.bits.csr.v(2).dim0Stride.poke(0x20.U)
      dut.io.taskIn.bits.csr.v(2).dim1Stride.poke(0x4.U)
      dut.io.taskIn.bits.vBase(2).poke(0x1000.U)
      dut.io.taskIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.taskIn.valid.poke(false.B)

      val loadSel2 = vectorLoadRaw | (BigInt(2) << 15)
      val coordinates = Seq((0, 0), (1, 0), (2, 0), (0, 1), (1, 1), (2, 1))
      for ((d0, d1) <- coordinates) {
        supplyDynamicInst(dut, pc = 0, instRaw = loadSel2, instData = 0x80)
        waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
        val expectedAddress = 0x80 + 0x1000 + d0 * 0x20 + d1 * 0x4
        dut.io.issueReq.bits.inst.data.expect(expectedAddress.U)
        val loadId = dut.io.issueReq.bits.variableId.peek().litValue

        dut.io.instReq.ready.poke(false.B)
        dut.clock.step()
        dut.io.issueResp.valid.poke(true.B)
        dut.io.issueResp.bits.threadId.poke(0.U)
        dut.io.issueResp.bits.variableId.poke(loadId.U)
        dut.io.issueResp.bits.isStore.poke(false.B)
        dut.clock.step()
        dut.io.issueResp.valid.poke(false.B)
        dut.io.instReq.ready.poke(true.B)
      }

      waitFor(dut.io.taskResp.valid.peek().litToBoolean, dut, maxCycles = 16)
      dut.io.taskResp.bits.executedInsts.expect(coordinates.size.U)
    }
  }

  it should "track iterator offsets across prologue loop and epilogue phases" in {
    simulate(new VecGroupThreadController(params)) { dut =>
      clearInputs(dut)

      dut.io.taskIn.valid.poke(true.B)
      dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
      dut.io.taskIn.bits.instCount.poke(5.U)
      dut.io.taskIn.bits.cmd.raw.poke(
        vforkPayload(pro0 = 1, pro1 = 2, loop = 3, epi1 = 4, epi0 = 5).U)
      dut.io.taskIn.bits.csr.dim0.poke(2.U)
      dut.io.taskIn.bits.csr.dim1.poke(1.U)
      dut.io.taskIn.bits.csr.v(2).dim0Stride.poke(0x20.U)
      dut.io.taskIn.bits.csr.v(2).dim1Stride.poke(0x4.U)
      dut.io.taskIn.bits.vBase(2).poke(0x1000.U)
      dut.io.taskIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.taskIn.valid.poke(false.B)

      val loadSel2 = vectorLoadRaw | (BigInt(2) << 15)
      val expected = Seq(
        (0, 0, 0),
        (1, 0, 0),
        (2, 0, 0),
        (2, 1, 0),
        (2, 2, 0),
        (3, 0, 0),
        (1, 0, 1),
        (2, 0, 1),
        (2, 1, 1),
        (2, 2, 1),
        (3, 0, 1),
        (4, 0, 0)
      )

      for ((pc, d0, d1) <- expected) {
        supplyDynamicInst(dut, pc = pc, instRaw = loadSel2, instData = 0x80)
        waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
        val expectedAddress = 0x80 + 0x1000 + d0 * 0x20 + d1 * 0x4
        dut.io.issueReq.bits.inst.data.expect(expectedAddress.U)
        val loadId = dut.io.issueReq.bits.variableId.peek().litValue

        dut.io.instReq.ready.poke(false.B)
        dut.clock.step()
        dut.io.issueResp.valid.poke(true.B)
        dut.io.issueResp.bits.threadId.poke(0.U)
        dut.io.issueResp.bits.variableId.poke(loadId.U)
        dut.io.issueResp.bits.isStore.poke(false.B)
        dut.clock.step()
        dut.io.issueResp.valid.poke(false.B)
        dut.io.instReq.ready.poke(true.B)
      }

      waitFor(dut.io.taskResp.valid.peek().litToBoolean, dut, maxCycles = 32)
      dut.io.taskResp.bits.executedInsts.expect(expected.size.U)
    }
  }

  it should "forward the complete shift immediate and precise/fast SFU fields" in {
    simulate(new VecGroupThreadController(params)) { dut =>
      clearInputs(dut)
      enqueueDynamicTask(dut, instCount = 3)

      supplyDynamicInst(dut, pc = 0, instRaw = vectorShiftRaw(op = 2, amount = 31, vrs1 = 16))
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.aluGroup.expect(VecGroupAluGroup.integer)
      dut.io.issueReq.bits.aluOp.expect(IntegerGroupOp.VSra)
      dut.io.issueReq.bits.imm.expect(31.U)
      dut.clock.step()

      supplyDynamicInst(dut, pc = 1, instRaw = vectorSfuRaw(op = 5, vrs1 = 16, vb = true))
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.aluGroup.expect(VecGroupAluGroup.sfu)
      dut.io.issueReq.bits.aluOp.expect(SFUGroupOp.Rcp)
      dut.io.issueReq.bits.fixedLatency.expect(
        FlexVecTiming.sfuResultLatency(params.sfuRatio).U)
      dut.clock.step()

      supplyDynamicInst(dut, pc = 2,
        instRaw = vectorSfuRaw(op = 1, vrs1 = 7, fast = true))
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.aluGroup.expect(VecGroupAluGroup.eru)
      dut.io.issueReq.bits.aluOp.expect(ERUGroupOp.Rcp)
      dut.io.issueReq.bits.fixedLatency.expect(
        FlexVecTiming.eruResultLatency(params.eruRatio).U)
    }
  }

  it should "forward the Convert operation and its independent rounding field" in {
    simulate(new VecGroupThreadController(params)) { dut =>
      clearInputs(dut)
      enqueueDynamicTask(dut, instCount = 1)

      // vrs1 low bits are 3 while rm is 4: this catches accidental reuse of raw[9:7].
      supplyDynamicInst(dut, pc = 0,
        instRaw = vectorConvertRaw(op = 4, rm = 4, vrs1 = 3, vb = true))
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.aluGroup.expect(VecGroupAluGroup.convert)
      dut.io.issueReq.bits.aluOp.expect(ConvertGroupOp.FP32ToFP16)
      dut.io.issueReq.bits.rm.expect(4.U)
      dut.io.issueReq.bits.src1Valid.expect(true.B)
      dut.io.issueReq.bits.src2Valid.expect(false.B)
      dut.io.issueReq.bits.fixedLatency.expect(
        FlexVecTiming.convertResultLatency(params.convertRatio).U)
    }
  }

  it should "publish operand-preparation delays for vector requests" in {
    simulate(new VecGroupThreadController(params)) { dut =>
      clearInputs(dut)
      enqueueDynamicTask(dut, instCount = 5)

      supplyDynamicInst(dut, pc = 0, instRaw = vectorSparseRaw(op6 = 0x12))
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.subOp.expect(VecGroupSubOp.lsuSparseIndexed)
      dut.io.issueReq.bits.issueDelay.expect(0.U)
      dut.clock.step()

      supplyDynamicInst(dut, pc = 1, instRaw = vectorSparseRaw(op6 = 0x18))
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.subOp.expect(VecGroupSubOp.lsuSparseDyn)
      dut.io.issueReq.bits.issueDelay.expect(0.U)
      dut.clock.step()

      val scalarBroadcast = vectorLoadRaw | (BigInt(4) << 12) | (BigInt(1) << 7)
      supplyDynamicInst(dut, pc = 2, instRaw = scalarBroadcast)
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.unit.expect(VecGroupIssueUnit.shuffle)
      dut.io.issueReq.bits.subOp.expect(36.U)
      dut.io.issueReq.bits.issueDelay.expect(0.U)
      dut.io.issueReq.bits.variableLatency.expect(false.B)
      dut.io.issueReq.bits.fixedLatency.expect(params.vecShuffleLatency.U)
      dut.clock.step()

      supplyDynamicInst(dut, pc = 3, instRaw = vectorMaskedStoreRaw(vrs1 = 3, mask = 6))
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.subOp.expect(VecGroupSubOp.lsuRegularStore)
      dut.io.issueReq.bits.src1Valid.expect(true.B)
      dut.io.issueReq.bits.issueDelay.expect(0.U)
      dut.clock.step()

      val maskedScalarBroadcast = vectorLoadRaw |
        (BigInt(10) << 20) | (BigInt(4) << 15) | (BigInt(2) << 12) | (BigInt(1) << 7)
      supplyDynamicInst(dut, pc = 4, instRaw = maskedScalarBroadcast)
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.unit.expect(VecGroupIssueUnit.shuffle)
      dut.io.issueReq.bits.subOp.expect(36.U)
      dut.io.issueReq.bits.issueDelay.expect(0.U)
      dut.io.issueReq.bits.variableLatency.expect(false.B)
      dut.io.issueReq.bits.fixedLatency.expect(params.vecShuffleLatency.U)
    }
  }

  it should "hold the task response until the last fixed-latency vector write completes" in {
    simulate(new VecGroupThreadController(params)) { dut =>
      clearInputs(dut)
      enqueueDynamicTask(dut, instCount = 1)
      supplyDynamicInst(dut, pc = 0, instRaw = vectorIntRaw())

      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.writesVec.expect(true.B)
      dut.io.issueReq.bits.variableLatency.expect(false.B)
      dut.io.issueReq.bits.fixedLatency.expect(params.vecIntLatency.U)
      dut.io.issueReq.bits.issueDelay.expect(0.U)
      dut.clock.step()

      // The controller inserts fixedLatency + (RF read latency - 1) ticks.
      // taskResp must remain low through the cycle in which that count reaches zero.
      val trackedWriteCycles =
        params.vecIntLatency + FlexVecTiming.subCoreRfReadLatency - 1
      for (_ <- 0 until trackedWriteCycles) {
        dut.io.taskResp.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.taskResp.valid.expect(false.B)

      dut.clock.step()
      dut.io.taskResp.valid.expect(true.B)
      dut.io.taskResp.bits.slotId.expect(0.U)
      dut.io.taskResp.bits.executedInsts.expect(1.U)
    }
  }

  it should "wait for the actual vector compare scalar writeback" in {
    simulate(new VecGroupThreadController(params)) { dut =>
      clearInputs(dut)
      enqueueDynamicTask(dut, instCount = 1)
      supplyDynamicInst(dut, pc = 0, instRaw = vectorCmpRaw())

      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.writesVec.expect(false.B)
      dut.io.issueReq.bits.writesScalar.expect(true.B)
      dut.clock.step()

      // Completion is data-driven: an arbitrary ALU delay must not let the
      // controller fetch past the compare, and another thread cannot release it.
      dut.clock.step(12)
      dut.io.instReq.valid.expect(false.B)
      dut.io.taskResp.valid.expect(false.B)

      dut.io.vectorScalarResp.valid.poke(true.B)
      dut.io.vectorScalarResp.bits.poke(1.U)
      dut.clock.step()
      dut.io.vectorScalarResp.valid.poke(false.B)
      dut.clock.step()
      dut.io.taskResp.valid.expect(false.B)

      dut.io.vectorScalarResp.valid.poke(true.B)
      dut.io.vectorScalarResp.bits.poke(0.U)
      dut.clock.step()
      dut.io.vectorScalarResp.valid.poke(false.B)

      waitFor(dut.io.taskResp.valid.peek().litToBoolean, dut)
      dut.io.taskResp.bits.executedInsts.expect(1.U)
    }
  }

  it should "complete non-branch scalar instructions only after the scaler response" in {
    simulate(new VecGroupThreadController(params)) { dut =>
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
      dut.io.scalarIssueReq.bits.pc.expect(0.U)
      dut.clock.step()

      for (_ <- 0 until 2) {
        dut.io.taskResp.valid.expect(false.B)
        dut.clock.step()
      }

      dut.io.scalarIssueResp.valid.poke(true.B)
      dut.io.scalarIssueResp.bits.threadId.poke(0.U)
      dut.clock.step()
      dut.io.scalarIssueResp.valid.poke(false.B)
      dut.clock.step()
      dut.io.taskResp.valid.expect(true.B)
      dut.io.taskResp.bits.slotId.expect(0.U)
      dut.io.taskResp.bits.executedInsts.expect(1.U)
    }
  }

  it should "count completed scalar exit branches once under backpressure" in {
    import FlexVecTestBuilder.ClockHandsBuilder
    val scenarios = for {
      exits <- Seq(true, false)
      delay <- Seq(0, 5)
    } yield s"branch-exit-$exits-response-delay-$delay" -> { (dut: VecGroupThreadController) =>
      clearInputs(dut)
      dut.io.taskResp.ready.poke(false.B)
      val builder = new ClockHandsBuilder
      builder.g2sBroadcast64("s0", dst = 0, 1)
      builder.g2sBroadcast64("s1", dst = 1, if (exits) 1 else 2)
      builder.scalarStore("output", scalar = 0, address = 0x34000L, sparse = false)
      builder.scalarBranch("beq-exit", predicate = 0, left = 0, right = 1, offset = -4)
      builder.g2sBroadcast64("guard-value", dst = 0, 0xdeadbeefL)
      builder.scalarStore("guard-store", scalar = 0, address = 0x35000L, sparse = false)
      val program = builder.result().program
      for (_ <- 0 until 2) {
        enqueueDynamicTask(dut, instCount = program.length)
        var issued = 0
        var stores = 0
        for (pc <- 0 until (if (exits) 4 else 6)) {
          dut.io.instReq.ready.poke(true.B)
          dut.io.scalarIssueReq.ready.poke(false.B)
          dut.io.issueReq.ready.poke(false.B)
          supplyDynamicInst(dut, pc, program(pc).raw, program(pc).data)
          dut.io.instReq.ready.poke(false.B)
          if (pc == 2 || pc == 5) {
            waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
            for (_ <- 0 until 3) {
              dut.io.issueReq.valid.expect(true.B)
              dut.io.issueReq.bits.inst.data.expect(program(pc).data.U)
              dut.clock.step()
            }
            dut.io.issueReq.ready.poke(true.B)
            dut.clock.step() // Count the accepted vector/LSU request once.
            issued += 1
            stores += 1
          } else {
            waitFor(dut.io.scalarIssueReq.valid.peek().litToBoolean, dut)
            for (_ <- 0 until 3) {
              dut.io.scalarIssueReq.valid.expect(true.B)
              dut.io.scalarIssueReq.bits.pc.expect(pc.U)
              dut.io.taskResp.valid.expect(false.B)
              dut.clock.step()
            }
            dut.io.scalarIssueReq.ready.poke(true.B)
            dut.clock.step() // Count the accepted scalar request once.
            issued += 1
            dut.io.scalarIssueReq.valid.expect(false.B)

            // Another thread's response must not retire or count this instruction.
            dut.io.scalarIssueResp.valid.poke(true.B)
            dut.io.scalarIssueResp.bits.threadId.poke(1.U)
            dut.io.scalarIssueResp.bits.branchExit.poke((pc == 3 && exits).B)
            dut.clock.step()
            dut.io.scalarIssueResp.valid.poke(false.B)
            dut.io.instReq.valid.expect(false.B)
            dut.io.taskResp.valid.expect(false.B)
            dut.clock.step(delay)
            dut.io.scalarIssueResp.valid.poke(true.B)
            dut.io.scalarIssueResp.bits.threadId.poke(0.U)
            dut.clock.step()
            dut.io.scalarIssueResp.valid.poke(false.B)
          }
        }
        assert(issued == (if (exits) 4 else 6))
        dut.clock.step(4)
        dut.io.instReq.valid.expect(false.B)
        dut.io.taskResp.valid.expect(false.B)
        // An exit branch still has to drain earlier stores before completion.
        for (_ <- 0 until stores) {
          dut.io.issueResp.valid.poke(true.B)
          dut.io.issueResp.bits.isStore.poke(true.B)
          dut.clock.step()
        }
        dut.io.issueResp.valid.poke(false.B)

        waitFor(dut.io.taskResp.valid.peek().litToBoolean, dut)
        for (_ <- 0 until 4) {
          dut.io.taskResp.valid.expect(true.B)
          dut.io.taskResp.bits.executedInsts.expect(issued.U)
          dut.clock.step()
        }
        dut.io.taskResp.ready.poke(true.B)
        dut.clock.step()
        dut.io.taskResp.ready.poke(false.B)
        for (_ <- 0 until 16) {
          dut.io.taskResp.valid.expect(false.B)
          dut.io.scalarIssueReq.valid.expect(false.B)
          dut.io.instReq.valid.expect(false.B)
          dut.clock.step()
        }
      }
    }
    compiled.runParallel(scenarios: _*)
  }

  it should "wait for variable-latency vector completion before task response" in {
    simulate(new VecGroupThreadController(params)) { dut =>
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

  it should "limit variable writes independently of the fixed tracking depth" in {
    val splitParams = params.copy(
      vecFixedWriteTrackDepth = 4,
      vecVariableWriteTrackDepth = 2)
    simulate(new VecGroupThreadController(splitParams)) { dut =>
      clearInputs(dut, splitParams)
      enqueueDynamicTask(dut, instCount = 3, testParams = splitParams)

      for (pc <- 0 until 2) {
        supplyDynamicInst(dut, pc, vectorLoadRaw, testParams = splitParams)
        waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
        dut.io.issueReq.bits.variableLatency.expect(true.B)
        dut.io.issueReq.bits.variableId.expect(pc.U)
        dut.clock.step()
      }

      supplyDynamicInst(dut, pc = 2, vectorLoadRaw, testParams = splitParams)
      dut.io.issueReq.valid.expect(false.B)
      dut.io.scheduleStatus.variableId.expect(true.B)

      dut.io.issueResp.valid.poke(true.B)
      dut.io.issueResp.bits.threadId.poke(0.U)
      dut.io.issueResp.bits.variableId.poke(0.U)
      dut.io.issueResp.bits.isStore.poke(false.B)
      dut.clock.step()
      dut.io.issueResp.valid.poke(false.B)

      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut, maxCycles = 4)
      dut.io.issueReq.bits.variableId.expect(0.U)
    }
  }

  it should "move scheduled variable dependencies from the CAM to the fixed table" in {
    val splitParams = params.copy(
      vecFixedWriteTrackDepth = 4,
      vecVariableWriteTrackDepth = 1)
    simulate(new VecGroupThreadController(splitParams)) { dut =>
      clearInputs(dut, splitParams)
      enqueueDynamicTask(dut, instCount = 3, testParams = splitParams)

      supplyDynamicInst(dut, pc = 0, vectorLoadRaw, testParams = splitParams)
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.variableId.expect(0.U)
      dut.clock.step()

      // A fixed write to the same queue ages the load dependency to offset 1.
      supplyDynamicInst(
        dut,
        pc = 1,
        instRaw = vectorIntRaw(vrs1 = 16, vrs2 = 16),
        testParams = splitParams)
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.variableLatency.expect(false.B)
      dut.clock.step()

      // The CAM must still find the older load by queue and relative offset.
      supplyDynamicInst(
        dut,
        pc = 2,
        instRaw = vectorIntRaw(vrs1 = 1, vrs2 = 1),
        testParams = splitParams)
      dut.io.issueReq.valid.expect(false.B)
      dut.io.scheduleStatus.sourceDependency.expect(true.B)

      dut.io.writeSchedule.valid.poke(true.B)
      dut.io.writeSchedule.bits.threadId.poke(0.U)
      dut.io.writeSchedule.bits.variableId.poke(0.U)
      dut.io.writeSchedule.bits.remaining.poke(3.U)
      dut.clock.step()
      dut.io.writeSchedule.valid.poke(false.B)

      // Scheduling releases the CAM slot, but RAW remains blocked until the
      // fixed writeback countdown reaches zero.
      dut.io.scheduleStatus.variableId.expect(false.B)
      dut.io.issueReq.valid.expect(false.B)
      dut.io.scheduleStatus.sourceDependency.expect(true.B)
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut, maxCycles = 8)
    }
  }

  it should "retire sparse atomics as no-writeback store completions" in {
    simulate(new VecGroupThreadController(params)) { dut =>
      clearInputs(dut)
      enqueueDynamicTask(dut, instCount = 1)

      supplyDynamicInst(dut, pc = 0, instRaw = vectorSparseRaw(op6 = 0x14))
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.subOp.expect(VecGroupSubOp.lsuSparseIndexed)
      dut.io.issueReq.bits.writesVec.expect(false.B)
      dut.io.issueReq.bits.variableLatency.expect(false.B)
      dut.clock.step()

      dut.clock.step(3)
      dut.io.taskResp.valid.expect(false.B)

      dut.io.issueResp.valid.poke(true.B)
      dut.io.issueResp.bits.threadId.poke(0.U)
      dut.io.issueResp.bits.isStore.poke(true.B)
      dut.clock.step()
      dut.io.issueResp.valid.poke(false.B)

      dut.clock.step()
      dut.io.taskResp.valid.expect(true.B)
      dut.io.taskResp.bits.executedInsts.expect(1.U)
    }
  }

  it should "not let a store response clear a same-ID load dependency" in {
    simulate(new VecGroupThreadController(params)) { dut =>
      clearInputs(dut)
      enqueueDynamicTask(dut, instCount = 3)

      // A store does not reserve a variable ID. Keep its ID-0 completion pending.
      supplyDynamicInst(dut, pc = 0, instRaw = vectorStoreFromScalarRaw)
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.subOp.expect(VecGroupSubOp.lsuRegularStore)
      dut.io.issueReq.bits.writesVec.expect(false.B)
      dut.io.issueReq.bits.variableId.expect(0.U)
      dut.clock.step()

      // The following load legitimately reuses ID 0 and produces queue-0 offset 0.
      supplyDynamicInst(dut, pc = 1, instRaw = vectorLoadRaw)
      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
      dut.io.issueReq.bits.variableLatency.expect(true.B)
      dut.io.issueReq.bits.variableId.expect(0.U)
      dut.clock.step()

      // This ALU reads the newest queue-0 value, so it must wait on that load.
      supplyDynamicInst(dut, pc = 2, instRaw = vectorIntRaw(vrs1 = 0, vrs2 = 0))
      dut.io.issueReq.valid.expect(false.B)
      dut.io.taskResp.valid.expect(false.B)

      // The older store completes with the same (thread, variableId). It only
      // retires the store count and must not satisfy the load's scoreboard entry.
      dut.io.issueResp.valid.poke(true.B)
      dut.io.issueResp.bits.threadId.poke(0.U)
      dut.io.issueResp.bits.variableId.poke(0.U)
      dut.io.issueResp.bits.isStore.poke(true.B)
      dut.clock.step()
      dut.io.issueResp.valid.poke(false.B)

      for (_ <- 0 until 2) {
        dut.io.issueReq.valid.expect(false.B)
        dut.io.taskResp.valid.expect(false.B)
        dut.clock.step()
      }

      // Only the real load response may release the dependent ALU.
      dut.io.issueResp.valid.poke(true.B)
      dut.io.issueResp.bits.threadId.poke(0.U)
      dut.io.issueResp.bits.variableId.poke(0.U)
      dut.io.issueResp.bits.isStore.poke(false.B)
      dut.clock.step()
      dut.io.issueResp.valid.poke(false.B)

      waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut, maxCycles = 4)
      dut.io.issueReq.bits.src1Valid.expect(true.B)
      dut.io.issueReq.bits.src2Valid.expect(true.B)
      dut.io.issueReq.bits.variableLatency.expect(false.B)
      dut.clock.step()

      waitFor(dut.io.taskResp.valid.peek().litToBoolean, dut)
      dut.io.taskResp.bits.executedInsts.expect(3.U)
    }
  }

  it should "count the full VecLSU store capacity when track depth is one" in {
    val shallowParams = params.copy(vecFixedWriteTrackDepth = 1)
    simulate(new VecGroupThreadController(shallowParams)) { dut =>
      clearInputs(dut, shallowParams)
      enqueueDynamicTask(dut, instCount = 4, testParams = shallowParams)

      for (pc <- 0 until 4) {
        supplyDynamicInst(
          dut,
          pc = pc,
          instRaw = vectorStoreFromScalarRaw,
          testParams = shallowParams)
        waitFor(dut.io.issueReq.valid.peek().litToBoolean, dut)
        dut.io.issueReq.bits.subOp.expect(VecGroupSubOp.lsuRegularStore)
        dut.clock.step()
      }

      // A fixed-track-depth-derived two-bit counter used to wrap to zero here.
      dut.clock.step()
      dut.io.taskResp.valid.expect(false.B)

      for (_ <- 0 until 4) {
        dut.io.issueResp.valid.poke(true.B)
        dut.io.issueResp.bits.threadId.poke(0.U)
        dut.io.issueResp.bits.variableId.poke(0.U)
        dut.io.issueResp.bits.isStore.poke(true.B)
        dut.clock.step()
        dut.io.issueResp.valid.poke(false.B)
      }

      dut.io.taskResp.valid.expect(false.B)
      dut.clock.step()
      dut.io.taskResp.valid.expect(true.B)
      dut.io.taskResp.bits.executedInsts.expect(4.U)
    }
  }
}
