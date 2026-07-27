package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable

class FlashAttentionVecFlowSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "FlashAttention FlexVec instruction flow"

  private val params = VecParams(
    maxInstCount = 128,
    maxInflightBlock = 4,
    maxThreadCount = 8,
    maxVecGroup = 1,
    maxVecSubCore = 4,
    laneWidth = 64,
    subRegLaneWidth = 16,
    lsuPortBytes = 128
  )

  private case class KernelInst(name: String, raw: BigInt, data: BigInt = 0)
  private case class UramResponse(id: BigInt, data: Vector[BigInt])

  private val opcodeCustom32 = BigInt(0x0b)
  private val u32Mask = (BigInt(1) << 32) - 1
  private val fullLaneMask = (BigInt(1) << params.lsuBeatLaneWidth) - 1

  private val ctxScore = 0x08000L
  private val ctxPV = 0x0e000L
  private val ctxO = 0x1e000L
  private val ctxM = 0x2e000L
  private val ctxL = 0x32000L
  private val ctxNewM = 0x36000L
  private val ctxTileSum = 0x3a000L
  private val ctxAlpha = 0x3e000L
  private val ctxThreshold = 0x42000L
  private val uramLane = 0xf2000L
  private val uramScale = 0xf2100L
  private val uramFloor = 0xf2200L
  private val uramZero = 0xf2300L

  private def raw(op6: Int, body: BigInt = 0): BigInt =
    (BigInt(op6 & 0x3f) << 26) | body | opcodeCustom32

  private def load(name: String, vb: Int, sel: Int, address: Long): KernelInst =
    KernelInst(name, raw(0x10, (BigInt(vb & 1) << 25) | (BigInt(sel & 3) << 15)), address)

  private def store(name: String, sel: Int, vrs1: Int, address: Long): KernelInst =
    KernelInst(name, raw(0x11, (BigInt(sel & 3) << 20) | (BigInt(vrs1 & 0x1f) << 15)), address)

  private def shuffleXor(name: String, vb: Int, vrs1: Int, amount: Int): KernelInst =
    KernelInst(name, raw(0x1f, (BigInt(vb & 1) << 25) | (BigInt(vrs1 & 0x1f) << 15)), amount)

  private def fp(name: String, op: Int, vb: Int, vrs2: Int, vrs1: Int): KernelInst =
    KernelInst(name, raw(0x22,
      (BigInt(vb & 1) << 25) |
        (BigInt(vrs2 & 0x1f) << 20) |
        (BigInt(vrs1 & 0x1f) << 15) |
        (BigInt(op & 3) << 10)))

  private def cmp(
    name: String,
    isFp: Boolean,
    vrs2: Int,
    vrs1: Int,
    sd: Int,
    pred: Int
  ): KernelInst =
    KernelInst(name, raw(0x23,
      (BigInt(vrs2 & 0x1f) << 20) |
        (BigInt(vrs1 & 0x1f) << 15) |
        (BigInt(sd & 7) << 12) |
        (BigInt(if (isFp) 2 else 1) << 10) |
        (BigInt(pred & 7) << 7)))

  private def mux(name: String, vb: Int, vrs2: Int, vrs1: Int, s2: Int): KernelInst =
    KernelInst(name, raw(0x23,
      (BigInt(vb & 1) << 25) |
        (BigInt(vrs2 & 0x1f) << 20) |
        (BigInt(vrs1 & 0x1f) << 15) |
        (BigInt(s2 & 7) << 12)))

  private def sfu(name: String, vb: Int, op: Int, vrs1: Int): KernelInst =
    KernelInst(name, raw(0x20,
      (BigInt(vb & 1) << 25) |
        (BigInt(0x02) << 20) |
        (BigInt(op & 0x3f) << 12) |
        (BigInt(vrs1 & 0x1f) << 7)))

  private def maxStage(mask: Int): Vector[KernelInst] = Vector(
    shuffleXor(s"max.shuffle.$mask", vb = 1, vrs1 = 0, mask),
    cmp(s"max.cmp.$mask", isFp = true, vrs2 = 16, vrs1 = 0, sd = 0, pred = 0x4),
    mux(s"max.mux.$mask", vb = 0, vrs2 = 16, vrs1 = 0, s2 = 0)
  )

  private def sumStage(mask: Int): Vector[KernelInst] = Vector(
    shuffleXor(s"sum.shuffle.$mask", vb = 1, vrs1 = 0, mask),
    fp(s"sum.add.$mask", op = 0, vb = 0, vrs2 = 16, vrs1 = 0)
  )

  private val onlineSoftmax: Vector[KernelInst] = {
    val prefix = Vector(
      load("score", vb = 0, sel = 0, ctxScore),
      load("scale", vb = 1, sel = 1, uramScale),
      fp("score*scale", op = 2, vb = 0, vrs2 = 16, vrs1 = 0),
      load("lane", vb = 1, sel = 1, uramLane),
      load("threshold", vb = 1, sel = 2, ctxThreshold),
      cmp("lane<=threshold", isFp = false, vrs2 = 16, vrs1 = 17, sd = 0, pred = 0x6),
      load("mask.floor", vb = 1, sel = 1, uramFloor),
      mux("mask.score", vb = 0, vrs2 = 0, vrs1 = 16, s2 = 0),
      store("spill.masked.score", sel = 0, vrs1 = 0, ctxScore)
    )
    val rowMax = Vector(32, 16, 8, 4, 2, 1).flatMap(maxStage)
    val probability = Vector(
      load("old.m", vb = 1, sel = 3, ctxM),
      cmp("max(rowmax,m)", isFp = true, vrs2 = 16, vrs1 = 0, sd = 0, pred = 0x4),
      mux("new.m", vb = 0, vrs2 = 16, vrs1 = 0, s2 = 0),
      store("spill.new.m", sel = 3, vrs1 = 0, ctxNewM),
      load("masked.score", vb = 0, sel = 0, ctxScore),
      load("reload.new.m", vb = 1, sel = 3, ctxNewM),
      fp("score-new.m", op = 1, vb = 0, vrs2 = 16, vrs1 = 0),
      load("exp.floor", vb = 1, sel = 1, uramFloor),
      cmp("clamp.exp.input", isFp = true, vrs2 = 16, vrs1 = 0, sd = 0, pred = 0x4),
      mux("clamped.exp.input", vb = 0, vrs2 = 16, vrs1 = 0, s2 = 0),
      sfu("exp2.probability", vb = 0, op = 1, vrs1 = 0),
      load("remask.lane", vb = 1, sel = 1, uramLane),
      load("remask.threshold", vb = 1, sel = 2, ctxThreshold),
      cmp("remask.valid", isFp = false, vrs2 = 16, vrs1 = 17, sd = 0, pred = 0x6),
      load("zero", vb = 1, sel = 1, uramZero),
      mux("clear.invalid.p", vb = 0, vrs2 = 0, vrs1 = 16, s2 = 0),
      store("spill.p", sel = 0, vrs1 = 0, ctxScore)
    )
    val rowSum = Vector(32, 16, 8, 4, 2, 1).flatMap(sumStage) ++ Vector(
      store("spill.tile.sum", sel = 3, vrs1 = 0, ctxTileSum)
    )
    val stateUpdate = Vector(
      load("alpha.old.m", vb = 0, sel = 3, ctxM),
      load("alpha.new.m", vb = 1, sel = 3, ctxNewM),
      fp("old.m-new.m", op = 1, vb = 0, vrs2 = 16, vrs1 = 0),
      load("alpha.floor", vb = 1, sel = 1, uramFloor),
      cmp("clamp.alpha.input", isFp = true, vrs2 = 16, vrs1 = 0, sd = 0, pred = 0x4),
      mux("clamped.alpha.input", vb = 0, vrs2 = 16, vrs1 = 0, s2 = 0),
      sfu("exp2.alpha", vb = 0, op = 1, vrs1 = 0),
      store("spill.alpha", sel = 3, vrs1 = 0, ctxAlpha),
      load("alpha", vb = 0, sel = 3, ctxAlpha),
      load("old.l", vb = 1, sel = 3, ctxL),
      fp("alpha*old.l", op = 2, vb = 0, vrs2 = 16, vrs1 = 0),
      load("tile.sum", vb = 1, sel = 3, ctxTileSum),
      fp("new.l", op = 0, vb = 0, vrs2 = 16, vrs1 = 0),
      store("spill.new.l", sel = 3, vrs1 = 0, ctxL),
      load("commit.new.m", vb = 0, sel = 3, ctxNewM),
      store("spill.m", sel = 3, vrs1 = 0, ctxM)
    )
    prefix ++ rowMax ++ probability ++ rowSum ++ stateUpdate
  }

  private val updateO = Vector(
    load("o", vb = 0, sel = 0, ctxO),
    load("pv", vb = 1, sel = 0, ctxPV),
    load("o.alpha", vb = 1, sel = 1, ctxAlpha),
    fp("alpha*o", op = 2, vb = 0, vrs2 = 16, vrs1 = 0),
    fp("alpha*o+pv", op = 0, vb = 0, vrs2 = 17, vrs1 = 0),
    store("spill.o", sel = 0, vrs1 = 0, ctxO)
  )

  private val normalizeO = Vector(
    load("updated.o", vb = 0, sel = 0, ctxO),
    load("normalizer.l", vb = 1, sel = 1, ctxL),
    sfu("reciprocal.l", vb = 1, op = 5, vrs1 = 16),
    fp("o/l", op = 2, vb = 0, vrs2 = 16, vrs1 = 0),
    store("spill.normalized.o", sel = 0, vrs1 = 0, ctxO)
  )

  private final class UramModel {
    private val words = mutable.Map.empty[Long, BigInt].withDefaultValue(BigInt(0))

    def writeVector(base: Long, values: Seq[BigInt]): Unit =
      values.zipWithIndex.foreach { case (value, lane) =>
        words(base + lane * 4L) = value & u32Mask
      }

    def readVector(base: Long): Vector[BigInt] =
      Vector.tabulate(params.laneWidth)(lane => words(base + lane * 4L))

    def accept(address: Long, isWrite: Boolean, mask: BigInt, data: Vector[BigInt]): Vector[BigInt] = {
      if (isWrite) {
        data.zipWithIndex.foreach { case (value, lane) =>
          if (mask.testBit(lane)) words(address + lane * 4L) = value & u32Mask
        }
        Vector.fill(params.lsuBeatLaneWidth)(BigInt(0))
      } else {
        Vector.tabulate(params.lsuBeatLaneWidth)(lane => words(address + lane * 4L))
      }
    }
  }

  private def clearInputs(dut: VecGroup): Unit = {
    dut.io.taskIn.valid.poke(false.B)
    dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
    dut.io.taskResp.ready.poke(true.B)
    for (thread <- 0 until params.maxThreadCount) dut.io.instReq(thread).ready.poke(false.B)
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

  private def enqueueTask(dut: VecGroup, count: Int, slotId: Int): Unit = {
    dut.io.taskIn.valid.poke(true.B)
    dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
    dut.io.taskIn.bits.slotId.poke(slotId.U)
    dut.io.taskIn.bits.instCount.poke(count.U)
    dut.io.taskIn.bits.cmd.raw.poke((BigInt(1) << 40).U)
    dut.io.taskIn.ready.expect(true.B)
    dut.clock.step()
    dut.io.taskIn.valid.poke(false.B)
  }

  private def runTask(
    dut: VecGroup,
    memory: UramModel,
    program: Vector[KernelInst],
    slotId: Int
  ): Unit = {
    enqueueTask(dut, program.length, slotId)

    var pendingFetch = Option.empty[(Int, Int, KernelInst)]
    val uramResponses = mutable.Queue.empty[UramResponse]
    var retired = false
    var cycle = 0

    while (!retired) {
      assert(cycle < 20000, s"timeout in slot $slotId after ${program.length} instructions")

      dut.io.instResp.poke(0.U.asTypeOf(Vec(params.instQueueBank, new VecInstFetchResp(params))))
      pendingFetch.foreach { case (bank, thread, inst) =>
        dut.io.instResp(bank).dst(thread).poke(true.B)
        dut.io.instResp(bank).inst.raw.poke(inst.raw.U)
        dut.io.instResp(bank).inst.data.poke(inst.data.U)
      }
      for (thread <- 0 until params.maxThreadCount) dut.io.instReq(thread).ready.poke(true.B)

      dut.io.uramReq.ready.poke(true.B)
      dut.io.uramResp.valid.poke(uramResponses.nonEmpty.B)
      if (uramResponses.nonEmpty) {
        val response = uramResponses.front
        dut.io.uramResp.bits.id.poke(response.id.U)
        response.data.zipWithIndex.foreach { case (word, lane) =>
          dut.io.uramResp.bits.data(lane).poke(word.U)
        }
      }

      dut.io.issueReq.ready.poke(true.B)
      dut.io.issueResp.valid.poke(false.B)
      dut.io.sparseReq.ready.poke(false.B)
      dut.io.sparseResp.valid.poke(false.B)

      val fetching = (0 until params.maxThreadCount).filter { thread =>
        dut.io.instReq(thread).valid.peek().litToBoolean
      }
      assert(fetching.size <= 1, s"one task unexpectedly fetched from ${fetching.size} threads")
      val nextFetch = fetching.headOption.map { thread =>
        val ptr = dut.io.instReq(thread).bits.ptr.peek().litValue.toInt
        assert(ptr < program.length, s"instruction pointer $ptr is outside ${program.length}-instruction block")
        val bank = ptr & (params.instQueueBank - 1)
        (bank, thread, program(ptr))
      }

      val acceptedUram = if (dut.io.uramReq.valid.peek().litToBoolean) {
        val request = dut.io.uramReq.bits
        val address = request.address.peek().litValue.toLong
        val isWrite = request.isWrite.peek().litToBoolean
        val mask = request.mask.peek().litValue
        if (isWrite) assert(mask == fullLaneMask, s"unexpected partial store mask 0x${mask.toString(16)}")
        val data = Vector.tabulate(params.lsuBeatLaneWidth)(lane => request.data(lane).peek().litValue)
        Some(UramResponse(request.id.peek().litValue, memory.accept(address, isWrite, mask, data)))
      } else None

      val responseAccepted = uramResponses.nonEmpty && dut.io.uramResp.ready.peek().litToBoolean
      assert(!dut.io.issueReq.valid.peek().litToBoolean,
        "a FlashAttention instruction escaped the implemented internal VecGroup units")

      val taskRetired = dut.io.taskResp.valid.peek().litToBoolean
      if (taskRetired) {
        dut.io.taskResp.bits.slotId.expect(slotId.U)
        dut.io.taskResp.bits.executedInsts.expect(program.length.U)
      }

      dut.clock.step()

      pendingFetch = nextFetch
      if (responseAccepted) uramResponses.dequeue()
      acceptedUram.foreach(uramResponses.enqueue(_))
      retired = taskRetired
      cycle += 1
    }

    assert(uramResponses.isEmpty, s"slot $slotId retired with pending URAM responses")
  }

  private def floatBits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL)

  private def bitsFloat(bits: BigInt): Float =
    java.lang.Float.intBitsToFloat((bits & u32Mask).toInt)

  private def expectNear(actual: Seq[BigInt], expected: Float, tolerance: Float, clue: String): Unit =
    actual.zipWithIndex.foreach { case (bits, lane) =>
      val value = bitsFloat(bits)
      assert(java.lang.Float.isFinite(value), s"$clue lane $lane is not finite: $value")
      assert(math.abs(value - expected) <= tolerance,
        s"$clue lane $lane: got $value, expected $expected +/- $tolerance")
    }

  it should "execute the extracted online-softmax, O-update, and normalization dependency chains" in {
    assert(onlineSoftmax.length == 73)
    assert(updateO.length == 6)
    assert(normalizeO.length == 5)

    simulate(new VecGroup(params, groupId = 0)) { dut =>
      clearInputs(dut)
      val memory = new UramModel
      val validLanes = 48
      val expectedTileSum = 12.0f * (1.0f + 0.5f + 0.25f + 0.125f)

      memory.writeVector(ctxScore,
        Vector.tabulate(params.laneWidth)(lane => floatBits(-(lane % 4).toFloat)))
      memory.writeVector(uramScale, Vector.fill(params.laneWidth)(floatBits(1.0f)))
      memory.writeVector(uramLane, Vector.tabulate(params.laneWidth)(BigInt(_)))
      memory.writeVector(ctxThreshold, Vector.fill(params.laneWidth)(BigInt(validLanes - 1)))
      memory.writeVector(uramFloor, Vector.fill(params.laneWidth)(BigInt("ff7fffff", 16)))
      memory.writeVector(uramZero, Vector.fill(params.laneWidth)(BigInt(0)))
      memory.writeVector(ctxM, Vector.fill(params.laneWidth)(floatBits(0.0f)))
      memory.writeVector(ctxL, Vector.fill(params.laneWidth)(floatBits(0.0f)))

      runTask(dut, memory, onlineSoftmax, slotId = 0)

      memory.readVector(ctxScore).zipWithIndex.foreach { case (bits, lane) =>
        if (lane < validLanes) {
          val expected = math.pow(2.0, -(lane % 4).toDouble).toFloat
          assert(math.abs(bitsFloat(bits) - expected) <= 0.03f,
            s"probability lane $lane is ${bitsFloat(bits)}, expected $expected")
        } else {
          assert(bits == 0, s"masked probability lane $lane is not exactly zero")
        }
      }
      expectNear(memory.readVector(ctxNewM), 0.0f, 0.0f, "new m")
      expectNear(memory.readVector(ctxM), 0.0f, 0.0f, "committed m")
      expectNear(memory.readVector(ctxAlpha), 1.0f, 0.03f, "alpha")
      expectNear(memory.readVector(ctxTileSum), expectedTileSum, 0.15f, "tile sum")
      expectNear(memory.readVector(ctxL), expectedTileSum, 0.15f, "new l")

      memory.writeVector(ctxO, Vector.fill(params.laneWidth)(floatBits(1.0f)))
      memory.writeVector(ctxPV, Vector.fill(params.laneWidth)(floatBits(2.0f)))
      runTask(dut, memory, updateO, slotId = 1)
      expectNear(memory.readVector(ctxO), 3.0f, 0.08f, "updated O")

      runTask(dut, memory, normalizeO, slotId = 2)
      expectNear(memory.readVector(ctxO), 3.0f / expectedTileSum, 0.01f, "normalized O")
    }
  }
}
