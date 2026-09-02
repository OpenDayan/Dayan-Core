package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.uram.{SparseMemAtomicOp, SparseMemOp, SparseMemResp}

class VecLSUSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecLSU"

  private val params = VecParams(
    maxInstCount = 16,
    maxInflightBlock = 2,
    maxThreadCount = 4,
    maxVecSubCore = 4,
    laneWidth = 64,
    subRegLaneWidth = 16,
    vecVariableWriteTrackDepth = 4,
    lsuPortBytes = 128
  )

  private val threadId = 1
  private val variableId = 2
  private val rfWriteAddr = 5
  private val scalarWriteAddr = 3
  private val baseAddr = 0x1000
  private val fullMask = (BigInt(1) << params.laneWidth) - 1
  private val variableIdWidth = params.vecVariableIdWidth

  private def u32(value: BigInt): BigInt =
    value & ((BigInt(1) << 32) - 1)

  private def reqId(beat: Int): BigInt =
    (BigInt(threadId) << (variableIdWidth + params.lsuBeatIdWidth)) |
      (BigInt(variableId) << params.lsuBeatIdWidth) |
      BigInt(beat)

  private def laneData(base: Int): Vector[BigInt] =
    Vector.tabulate(params.laneWidth)(lane => u32(base + lane))

  private def expectSparseMask(dut: VecLSU, expected: BigInt): Unit = {
    for (lane <- 0 until params.sparseLaneWidth) {
      dut.io.sparseReq.bits.lanes(lane).valid
        .expect(expected.testBit(lane).B)
    }
  }

  private def pokeRfData(dut: VecLSU, vrs1: Vector[BigInt], vrs2: Vector[BigInt]): Unit = {
    require(vrs1.length == params.laneWidth)
    require(vrs2.length == params.laneWidth)
    for (s <- 0 until params.maxVecSubCore) {
      for (l <- 0 until params.subRegLaneWidth) {
        val lane = s * params.subRegLaneWidth + l
        dut.io.cmd.bits.rfData(s).vrs1Data(l).poke(vrs1(lane).U)
        dut.io.cmd.bits.rfData(s).vrs2Data(l).poke(vrs2(lane).U)
      }
    }
  }

  private def waitFor(dut: VecLSU, cond: => Boolean, clue: String): Unit = {
    var cycles = 0
    while (!cond) {
      assert(cycles < 100, s"timeout waiting for $clue")
      dut.clock.step()
      cycles += 1
    }
  }

  private def clearInputs(dut: VecLSU): Unit = {
    dut.io.cmd.valid.poke(false.B)
    dut.io.cmd.bits.poke(0.U.asTypeOf(new VecLSUInput(params)))
    for (i <- 0 until params.maxVecSubCore) {
      dut.io.rfWriteReq(i).ready.poke(false.B)
    }
    dut.io.scalarWriteReq.ready.poke(false.B)
    dut.io.uramReq.ready.poke(false.B)
    dut.io.uramResp.valid.poke(false.B)
    dut.io.uramResp.bits.poke(0.U.asTypeOf(new VecLSUUramResp(params)))
    dut.io.sparseReq.ready.poke(false.B)
    dut.io.sparseResp.valid.poke(false.B)
    dut.io.sparseResp.bits.poke(
      0.U.asTypeOf(new SparseMemResp(params.sparseMemChannelParms)))
  }

  private def issueCmd(
    dut: VecLSU,
    op: VecLSUOp.Type,
    vrs1: Vector[BigInt] = laneData(1000),
    vrs2: Vector[BigInt] = laneData(2000),
    mask: BigInt = fullMask,
    scalar: BigInt = baseAddr,
    base: BigInt = baseAddr,
    channelStride: BigInt = params.uramChannelBytes
  ): Unit = {
    dut.io.cmd.valid.poke(true.B)
    dut.io.cmd.bits.cmd.threadId.poke(threadId.U)
    dut.io.cmd.bits.cmd.variableId.poke(variableId.U)
    dut.io.cmd.bits.cmd.op.poke(op)
    dut.io.cmd.bits.cmd.rfWriteAddr.poke(rfWriteAddr.U)
    dut.io.cmd.bits.cmd.scalarWriteAddr.poke(scalarWriteAddr.U)
    dut.io.cmd.bits.cmd.base.poke(base.U)
    dut.io.cmd.bits.cmd.scalar.poke(scalar.U)
    dut.io.cmd.bits.cmd.uramChannelStride.poke(channelStride.U)
    dut.io.cmd.bits.cmd.mask.poke(mask.U)
    pokeRfData(dut, vrs1, vrs2)
    dut.clock.step()
    dut.io.cmd.valid.poke(false.B)
  }

  private def expectRfWrite(dut: VecLSU, expected: Vector[BigInt], clue: String): Unit = {
    for (s <- 0 until params.maxVecSubCore) {
      dut.io.rfWriteReq(s).ready.poke(true.B)
    }
    waitFor(dut, dut.io.rfWriteReq.map(_.valid.peek().litToBoolean).forall(identity), clue)
    for (s <- 0 until params.maxVecSubCore) {
      dut.io.rfWriteReq(s).bits.addr.expect(rfWriteAddr.U)
      for (l <- 0 until params.subRegLaneWidth) {
        val lane = s * params.subRegLaneWidth + l
        dut.io.rfWriteReq(s).bits.data(l).expect(expected(lane).U)
      }
    }
    dut.clock.step()
  }

  private def expectIssueResp(dut: VecLSU, isStore: Boolean): Unit = {
    waitFor(dut, dut.io.issueResp.valid.peek().litToBoolean, "issueResp.valid")
    dut.io.issueResp.bits.threadId.expect(threadId.U)
    dut.io.issueResp.bits.variableId.expect(variableId.U)
    dut.io.issueResp.bits.isStore.expect(isStore.B)
    dut.clock.step()
  }

  private def expectScalarWrite(dut: VecLSU, expected: BigInt): Unit = {
    dut.io.scalarWriteReq.ready.poke(true.B)
    waitFor(dut, dut.io.scalarWriteReq.valid.peek().litToBoolean, "scalarWriteReq.valid")
    dut.io.scalarWriteReq.bits.threadId.expect(threadId.U)
    dut.io.scalarWriteReq.bits.addr.expect(scalarWriteAddr.U)
    dut.io.scalarWriteReq.bits.data.expect(expected.U)
    dut.clock.step()
    dut.io.scalarWriteReq.ready.poke(false.B)
  }

  it should "elaborate the new LSU credit interface skeleton" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)

      dut.io.cmdCredit.expect(params.lsuOutstandingDepth.U)
      assert(params.lsuPortBytes == 128)
      assert(params.lsuBeatLaneWidth == 32)
      assert(params.lsuBeatCount == 2)
      assert(params.sparseLaneWidth == 32)
      assert(params.sparseBeatCount == 2)
      dut.io.uramReq.valid.expect(false.B)
      dut.io.sparseReq.valid.expect(false.B)
      dut.io.issueResp.valid.expect(false.B)
      dut.io.scalarWriteReq.valid.expect(false.B)
      for (i <- 0 until params.maxVecSubCore) {
        dut.io.rfWriteReq(i).valid.expect(false.B)
      }
    }
  }

  it should "split URAM stores into LSU-width beats and complete after all write responses" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val storeData = laneData(1000)
      val storeMask = (0 until params.laneWidth)
        .filter(lane => lane % 3 != 1)
        .foldLeft(BigInt(0))((bits, lane) => bits.setBit(lane))
      val beatMask = (BigInt(1) << params.lsuBeatLaneWidth) - 1
      issueCmd(dut, VecLSUOp.uramStore, vrs1 = storeData, mask = storeMask)

      dut.io.uramReq.ready.poke(true.B)
      for (beat <- 0 until params.lsuBeatCount) {
        waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean, s"uram store beat $beat")
        dut.io.uramReq.bits.id.expect(0.U)
        dut.io.uramReq.bits.isWrite.expect(true.B)
        dut.io.uramReq.bits.address.expect((baseAddr + beat * params.lsuPortBytes).U)
        dut.io.uramReq.bits.channelStride.expect(params.uramChannelBytes.U)
        dut.io.uramReq.bits.mask.expect(
          ((storeMask >> (beat * params.lsuBeatLaneWidth)) & beatMask).U)
        for (laneInBeat <- 0 until params.lsuBeatLaneWidth) {
          val lane = beat * params.lsuBeatLaneWidth + laneInBeat
          dut.io.uramReq.bits.data(laneInBeat).expect(storeData(lane).U)
        }
        dut.clock.step()
      }
      dut.io.uramReq.ready.poke(false.B)

      for (beat <- 0 until params.lsuBeatCount) {
        dut.io.uramResp.valid.poke(true.B)
        dut.io.uramResp.bits.id.poke(0.U)
        dut.clock.step()
      }
      dut.io.uramResp.valid.poke(false.B)

      expectIssueResp(dut, isStore = true)
    }
  }

  it should "reassemble ordered LSU-width URAM load responses for RF writeback" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      issueCmd(dut, VecLSUOp.uramLoad)

      dut.io.uramReq.ready.poke(true.B)
      for (beat <- 0 until params.lsuBeatCount) {
        waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean, s"uram load beat $beat")
        dut.io.uramReq.bits.id.expect(0.U)
        dut.io.uramReq.bits.isWrite.expect(false.B)
        dut.io.uramReq.bits.address.expect((baseAddr + beat * params.lsuPortBytes).U)
        dut.io.uramReq.bits.channelStride.expect(params.uramChannelBytes.U)
        dut.clock.step()
      }
      dut.io.uramReq.ready.poke(false.B)

      val loadData = laneData(3000)
      for (beat <- 0 until params.lsuBeatCount) {
        dut.io.uramResp.valid.poke(true.B)
        dut.io.uramResp.bits.id.poke(0.U)
        for (laneInBeat <- 0 until params.lsuBeatLaneWidth) {
          val lane = beat * params.lsuBeatLaneWidth + laneInBeat
          dut.io.uramResp.bits.data(laneInBeat).poke(loadData(lane).U)
        }
        dut.clock.step()
      }
      dut.io.uramResp.valid.poke(false.B)

      for (s <- 0 until params.maxVecSubCore) {
        dut.io.rfWriteReq(s).ready.poke(true.B)
      }
      waitFor(dut, dut.io.rfWriteReq.map(_.valid.peek().litToBoolean).forall(identity), "all RF write requests")
      for (s <- 0 until params.maxVecSubCore) {
        dut.io.rfWriteReq(s).bits.addr.expect(rfWriteAddr.U)
        for (l <- 0 until params.subRegLaneWidth) {
          val lane = s * params.subRegLaneWidth + l
          dut.io.rfWriteReq(s).bits.data(l).expect(loadData(lane).U)
        }
      }
      dut.clock.step()

      expectIssueResp(dut, isStore = false)
    }
  }

  it should "receive the first URAM response while sending the second beat" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      issueCmd(dut, VecLSUOp.uramLoad)

      dut.io.uramReq.ready.poke(true.B)
      waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean, "first URAM load beat")
      dut.io.uramReq.bits.id.expect(0.U)
      dut.clock.step()

      val loadData = laneData(3500)
      dut.io.uramResp.valid.poke(true.B)
      dut.io.uramResp.bits.id.poke(0.U)
      for (lane <- 0 until params.lsuBeatLaneWidth) {
        dut.io.uramResp.bits.data(lane).poke(loadData(lane).U)
      }
      dut.io.uramResp.ready.expect(true.B)
      dut.io.uramReq.valid.expect(true.B)
      dut.io.uramReq.bits.id.expect(0.U)
      dut.clock.step()

      dut.io.uramResp.bits.id.poke(0.U)
      for (lane <- 0 until params.lsuBeatLaneWidth) {
        dut.io.uramResp.bits.data(lane).poke(loadData(params.lsuBeatLaneWidth + lane).U)
      }
      dut.clock.step()
      dut.io.uramResp.valid.poke(false.B)
      dut.io.uramReq.ready.poke(false.B)

      expectRfWrite(dut, loadData, "overlapped URAM load RF write")
      expectIssueResp(dut, isStore = false)
    }
  }

  it should "pipeline queued URAM commands without waiting for responses" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val nextBase = baseAddr + 0x1000
      issueCmd(dut, VecLSUOp.uramStore, base = baseAddr)
      issueCmd(dut, VecLSUOp.uramStore, base = nextBase)

      dut.io.uramReq.ready.poke(true.B)
      for (request <- 0 until 2; beat <- 0 until params.lsuBeatCount) {
        waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean,
          s"queued store $request beat $beat")
        val commandBase = if (request == 0) baseAddr else nextBase
        dut.io.uramReq.bits.address.expect((commandBase + beat * params.lsuPortBytes).U)
        dut.io.uramReq.bits.id.expect(0.U)
        dut.clock.step()
      }

      dut.io.cmdCredit.expect((params.lsuOutstandingDepth - 2).U)
      dut.io.uramReq.valid.expect(false.B)
      var completions = 0
      for (_ <- 0 until 2 * params.lsuBeatCount) {
        dut.io.uramResp.valid.poke(true.B)
        dut.io.uramResp.bits.id.poke(0.U)
        if (dut.io.issueResp.valid.peek().litToBoolean) {
          dut.io.issueResp.bits.isStore.expect(true.B)
          completions += 1
        }
        dut.clock.step()
      }
      dut.io.uramResp.valid.poke(false.B)
      while (completions < 2) {
        waitFor(dut, dut.io.issueResp.valid.peek().litToBoolean,
          s"queued store completion $completions")
        dut.io.issueResp.bits.isStore.expect(true.B)
        completions += 1
        dut.clock.step()
      }
    }
  }

  it should "accept mixed backend commands and collect their responses in order" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      issueCmd(dut, VecLSUOp.uramStore)
      issueCmd(dut, VecLSUOp.sparseStore)

      dut.io.uramReq.ready.poke(true.B)
      dut.io.sparseReq.ready.poke(true.B)
      for (beat <- 0 until params.lsuBeatCount) {
        waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean,
          s"mixed URAM beat $beat")
        dut.clock.step()
      }
      for (beat <- 0 until params.sparseBeatCount) {
        waitFor(dut, dut.io.sparseReq.valid.peek().litToBoolean,
          s"mixed SparseMem beat $beat")
        dut.io.sparseReq.bits.id.expect(reqId(beat).U)
        dut.clock.step()
      }
      dut.io.uramReq.ready.poke(false.B)
      dut.io.sparseReq.ready.poke(false.B)

      dut.io.sparseResp.valid.poke(true.B)
      dut.io.sparseResp.bits.id.poke(reqId(0).U)
      dut.io.sparseResp.ready.expect(false.B)

      for (_ <- 0 until params.lsuBeatCount) {
        dut.io.uramResp.valid.poke(true.B)
        dut.io.uramResp.bits.id.poke(0.U)
        dut.clock.step()
      }
      dut.io.uramResp.valid.poke(false.B)
      dut.io.sparseResp.ready.expect(true.B)

      var completions = 0
      for (beat <- 0 until params.sparseBeatCount) {
        dut.io.sparseResp.bits.id.poke(reqId(beat).U)
        if (dut.io.issueResp.valid.peek().litToBoolean) {
          dut.io.issueResp.bits.isStore.expect(true.B)
          completions += 1
        }
        dut.clock.step()
      }
      dut.io.sparseResp.valid.poke(false.B)
      while (completions < 2) {
        waitFor(dut, dut.io.issueResp.valid.peek().litToBoolean,
          s"mixed backend completion $completions")
        dut.io.issueResp.bits.isStore.expect(true.B)
        completions += 1
        dut.clock.step()
      }
    }
  }

  it should "space URAM beats by four programmable channel strides" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val channelStride = 512
      issueCmd(dut, VecLSUOp.uramLoad, channelStride = channelStride)

      dut.io.uramReq.ready.poke(true.B)
      val ids = collection.mutable.ArrayBuffer.empty[BigInt]
      for (beat <- 0 until params.lsuBeatCount) {
        waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean,
          s"strided URAM load beat $beat")
        dut.io.uramReq.bits.address.expect(
          (baseAddr + beat * params.uramChannelsPerGroup * channelStride).U)
        dut.io.uramReq.bits.channelStride.expect(channelStride.U)
        ids += dut.io.uramReq.bits.id.peek().litValue
        dut.clock.step()
      }
      dut.io.uramReq.ready.poke(false.B)

      ids.foreach { id =>
        dut.io.uramResp.valid.poke(true.B)
        dut.io.uramResp.bits.id.poke(id.U)
        dut.clock.step()
      }
      dut.io.uramResp.valid.poke(false.B)
      expectRfWrite(dut, Vector.fill(params.laneWidth)(BigInt(0)), "strided load RF write")
      expectIssueResp(dut, isStore = false)
    }
  }

  it should "read one URAM word and broadcast it to selected lanes" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val fallback = laneData(9000)
      val scalar = BigInt("deadbeef", 16)
      val mask = (0 until params.laneWidth)
        .filter(lane => (lane & 1) == 0)
        .foldLeft(BigInt(0))((bits, lane) => bits.setBit(lane))
      val expected = fallback.indices.map { lane =>
        if (mask.testBit(lane)) scalar else fallback(lane)
      }.toVector
      issueCmd(dut, VecLSUOp.uramBroadcast, vrs1 = fallback, mask = mask)

      dut.io.uramReq.ready.poke(true.B)
      waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean, "URAM broadcast request")
      dut.io.uramReq.bits.id.expect(0.U)
      dut.io.uramReq.bits.isWrite.expect(false.B)
      dut.io.uramReq.bits.address.expect(baseAddr.U)
      dut.io.uramReq.bits.mask.expect(1.U)
      dut.clock.step()
      dut.io.uramReq.ready.poke(false.B)
      dut.io.uramReq.valid.expect(false.B)

      dut.io.uramResp.valid.poke(true.B)
      dut.io.uramResp.bits.id.poke(0.U)
      dut.io.uramResp.bits.data(0).poke(scalar.U)
      for (lane <- 1 until params.lsuBeatLaneWidth) {
        dut.io.uramResp.bits.data(lane).poke((scalar + lane).U)
      }
      dut.clock.step()
      dut.io.uramResp.valid.poke(false.B)

      expectRfWrite(dut, expected, "URAM broadcast RF write")
      expectIssueResp(dut, isStore = false)
    }
  }

  it should "read one SparseMem word and broadcast it to selected lanes" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val fallback = laneData(10000)
      val scalar = BigInt("13579bdf", 16)
      val mask = (0 until params.laneWidth)
        .filter(lane => lane % 4 < 2)
        .foldLeft(BigInt(0))((bits, lane) => bits.setBit(lane))
      val expected = fallback.indices.map { lane =>
        if (mask.testBit(lane)) scalar else fallback(lane)
      }.toVector
      issueCmd(dut, VecLSUOp.sparseBroadcast, vrs1 = fallback, mask = mask)

      dut.io.sparseReq.ready.poke(true.B)
      waitFor(dut, dut.io.sparseReq.valid.peek().litToBoolean, "SparseMem broadcast request")
      dut.io.sparseReq.bits.id.expect(reqId(0).U)
      dut.io.sparseReq.bits.baseAddress.expect(baseAddr.U)
      dut.io.sparseReq.bits.op.expect(SparseMemOp.load)
      expectSparseMask(dut, 1)
      for (lane <- 0 until params.sparseLaneWidth) {
        dut.io.sparseReq.bits.lanes(lane).bits.offset.expect(0.U)
      }
      dut.clock.step()
      dut.io.sparseReq.ready.poke(false.B)
      dut.io.sparseReq.valid.expect(false.B)

      dut.io.sparseResp.valid.poke(true.B)
      dut.io.sparseResp.bits.id.poke(reqId(0).U)
      dut.io.sparseResp.bits.data(0).poke(scalar.U)
      for (lane <- 1 until params.sparseLaneWidth) {
        dut.io.sparseResp.bits.data(lane).poke((scalar + lane).U)
      }
      dut.clock.step()
      dut.io.sparseResp.valid.poke(false.B)

      expectRfWrite(dut, expected, "SparseMem broadcast RF write")
      expectIssueResp(dut, isStore = false)
    }
  }

  it should "transfer scalar values between memory and the scalar RF" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val loaded = BigInt("0123456789abcdef", 16)
      issueCmd(dut, VecLSUOp.uramScalarLoad)
      dut.io.uramReq.ready.poke(true.B)
      waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean, "URAM scalar load")
      dut.io.uramReq.bits.address.expect(baseAddr.U)
      dut.io.uramReq.bits.mask.expect(3.U)
      val id = dut.io.uramReq.bits.id.peek().litValue
      dut.clock.step()
      dut.io.uramReq.ready.poke(false.B)
      dut.io.uramResp.valid.poke(true.B)
      dut.io.uramResp.bits.id.poke(id.U)
      dut.io.uramResp.bits.data(0).poke((loaded & 0xffffffffL).U)
      dut.io.uramResp.bits.data(1).poke((loaded >> 32).U)
      dut.clock.step()
      dut.io.uramResp.valid.poke(false.B)
      expectScalarWrite(dut, loaded)
      expectIssueResp(dut, isStore = false)
    }

    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val scalar = BigInt("feedface89abcdef", 16)
      issueCmd(dut, VecLSUOp.uramScalarStore, scalar = scalar)
      dut.io.uramReq.ready.poke(true.B)
      waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean, "URAM scalar store")
      dut.io.uramReq.bits.isWrite.expect(true.B)
      dut.io.uramReq.bits.mask.expect(3.U)
      dut.io.uramReq.bits.data(0).expect(BigInt("89abcdef", 16).U)
      dut.io.uramReq.bits.data(1).expect(BigInt("feedface", 16).U)
      val id = dut.io.uramReq.bits.id.peek().litValue
      dut.clock.step()
      dut.io.uramReq.ready.poke(false.B)
      dut.io.uramResp.valid.poke(true.B)
      dut.io.uramResp.bits.id.poke(id.U)
      dut.clock.step()
      dut.io.uramResp.valid.poke(false.B)
      expectIssueResp(dut, isStore = true)
    }

    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val loaded = BigInt("fedcba9876543210", 16)
      issueCmd(dut, VecLSUOp.sparseScalarLoad)
      dut.io.sparseReq.ready.poke(true.B)
      waitFor(dut, dut.io.sparseReq.valid.peek().litToBoolean, "SparseMem scalar load")
      dut.io.sparseReq.bits.op.expect(SparseMemOp.load)
      expectSparseMask(dut, 3)
      dut.io.sparseReq.bits.lanes(0).bits.offset.expect(0.U)
      dut.io.sparseReq.bits.lanes(1).bits.offset.expect(4.U)
      val id = dut.io.sparseReq.bits.id.peek().litValue
      dut.clock.step()
      dut.io.sparseReq.ready.poke(false.B)
      dut.io.sparseResp.valid.poke(true.B)
      dut.io.sparseResp.bits.id.poke(id.U)
      dut.io.sparseResp.bits.data(0).poke((loaded & 0xffffffffL).U)
      dut.io.sparseResp.bits.data(1).poke((loaded >> 32).U)
      dut.clock.step()
      dut.io.sparseResp.valid.poke(false.B)
      expectScalarWrite(dut, loaded)
      expectIssueResp(dut, isStore = false)
    }

    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val scalar = BigInt("1122334455667788", 16)
      issueCmd(dut, VecLSUOp.sparseScalarStore, scalar = scalar)
      dut.io.sparseReq.ready.poke(true.B)
      waitFor(dut, dut.io.sparseReq.valid.peek().litToBoolean, "SparseMem scalar store")
      dut.io.sparseReq.bits.op.expect(SparseMemOp.store)
      expectSparseMask(dut, 3)
      dut.io.sparseReq.bits.lanes(0).bits.data
        .expect(BigInt("55667788", 16).U)
      dut.io.sparseReq.bits.lanes(1).bits.data
        .expect(BigInt("11223344", 16).U)
      dut.io.sparseReq.bits.lanes(0).bits.offset.expect(0.U)
      dut.io.sparseReq.bits.lanes(1).bits.offset.expect(4.U)
      val id = dut.io.sparseReq.bits.id.peek().litValue
      dut.clock.step()
      dut.io.sparseReq.ready.poke(false.B)
      dut.io.sparseResp.valid.poke(true.B)
      dut.io.sparseResp.bits.id.poke(id.U)
      dut.clock.step()
      dut.io.sparseResp.valid.poke(false.B)
      expectIssueResp(dut, isStore = true)
    }
  }

  it should "generate byte offsets for regular SparseMem vector transfers" in {
    val mask = (0 until params.laneWidth)
      .filter(lane => lane % 3 != 0)
      .foldLeft(BigInt(0))((bits, lane) => bits.setBit(lane))
    val beatMask = (BigInt(1) << params.sparseLaneWidth) - 1

    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val fallback = laneData(11000)
      val loaded = laneData(12000)
      issueCmd(dut, VecLSUOp.sparseLinearLoad, vrs1 = fallback, mask = mask)
      dut.io.sparseReq.ready.poke(true.B)
      val ids = collection.mutable.ArrayBuffer.empty[BigInt]
      for (beat <- 0 until params.sparseBeatCount) {
        waitFor(dut, dut.io.sparseReq.valid.peek().litToBoolean, s"linear load beat $beat")
        dut.io.sparseReq.bits.op.expect(SparseMemOp.load)
        expectSparseMask(dut,
          (mask >> (beat * params.sparseLaneWidth)) & beatMask)
        for (laneInBeat <- 0 until params.sparseLaneWidth) {
          val lane = beat * params.sparseLaneWidth + laneInBeat
          dut.io.sparseReq.bits.lanes(laneInBeat).bits.offset
            .expect((lane * 4).U)
        }
        ids += dut.io.sparseReq.bits.id.peek().litValue
        dut.clock.step()
      }
      dut.io.sparseReq.ready.poke(false.B)
      for (beat <- 0 until params.sparseBeatCount) {
        dut.io.sparseResp.valid.poke(true.B)
        dut.io.sparseResp.bits.id.poke(ids(beat).U)
        for (laneInBeat <- 0 until params.sparseLaneWidth) {
          val lane = beat * params.sparseLaneWidth + laneInBeat
          dut.io.sparseResp.bits.data(laneInBeat).poke(loaded(lane).U)
        }
        dut.clock.step()
        dut.io.sparseResp.valid.poke(false.B)
      }
      dut.io.sparseReq.ready.poke(false.B)
      expectRfWrite(dut, loaded, "linear SparseMem load RF write")
      expectIssueResp(dut, isStore = false)
    }

    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val data = laneData(13000)
      issueCmd(dut, VecLSUOp.sparseLinearStore, vrs1 = data, mask = mask)
      dut.io.sparseReq.ready.poke(true.B)
      val ids = collection.mutable.ArrayBuffer.empty[BigInt]
      for (beat <- 0 until params.sparseBeatCount) {
        waitFor(dut, dut.io.sparseReq.valid.peek().litToBoolean, s"linear store beat $beat")
        dut.io.sparseReq.bits.op.expect(SparseMemOp.store)
        expectSparseMask(dut,
          (mask >> (beat * params.sparseLaneWidth)) & beatMask)
        for (laneInBeat <- 0 until params.sparseLaneWidth) {
          val lane = beat * params.sparseLaneWidth + laneInBeat
          dut.io.sparseReq.bits.lanes(laneInBeat).bits.offset
            .expect((lane * 4).U)
          dut.io.sparseReq.bits.lanes(laneInBeat).bits.data
            .expect(data(lane).U)
        }
        ids += dut.io.sparseReq.bits.id.peek().litValue
        dut.clock.step()
      }
      dut.io.sparseReq.ready.poke(false.B)
      for (beat <- 0 until params.sparseBeatCount) {
        dut.io.sparseResp.valid.poke(true.B)
        dut.io.sparseResp.bits.id.poke(ids(beat).U)
        dut.clock.step()
        dut.io.sparseResp.valid.poke(false.B)
      }
      dut.io.sparseReq.ready.poke(false.B)
      expectIssueResp(dut, isStore = true)
    }
  }

  it should "pipeline two ordered SparseMem store beats before their responses" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val data = laneData(4000)
      val offsets = laneData(32)
      val mask = (0 until params.laneWidth)
        .filter(lane => lane % 3 != 1)
        .foldLeft(BigInt(0))((bits, lane) => bits.setBit(lane))
      val beatMask = (BigInt(1) << params.sparseLaneWidth) - 1
      issueCmd(dut, VecLSUOp.sparseStore, vrs1 = data, vrs2 = offsets, mask = mask)

      dut.io.sparseReq.ready.poke(true.B)
      for (beat <- 0 until params.sparseBeatCount) {
        waitFor(dut, dut.io.sparseReq.valid.peek().litToBoolean, s"sparse store beat $beat")
        dut.io.sparseReq.bits.id.expect(reqId(beat).U)
        dut.io.sparseReq.bits.baseAddress.expect(baseAddr.U)
        dut.io.sparseReq.bits.op.expect(SparseMemOp.store)
        expectSparseMask(dut,
          (mask >> (beat * params.sparseLaneWidth)) & beatMask)
        for (laneInBeat <- 0 until params.sparseLaneWidth) {
          val lane = beat * params.sparseLaneWidth + laneInBeat
          dut.io.sparseReq.bits.lanes(laneInBeat).bits.data
            .expect(data(lane).U)
          dut.io.sparseReq.bits.lanes(laneInBeat).bits.offset
            .expect(offsets(lane).U)
        }
        dut.clock.step()

      }
      dut.io.sparseReq.ready.poke(false.B)
      for (beat <- 0 until params.sparseBeatCount) {
        dut.io.sparseResp.valid.poke(true.B)
        dut.io.sparseResp.bits.id.poke(reqId(beat).U)
        dut.clock.step()
        dut.io.sparseResp.valid.poke(false.B)
      }
      for (s <- 0 until params.maxVecSubCore) {
        dut.io.rfWriteReq(s).valid.expect(false.B)
      }
      expectIssueResp(dut, isStore = true)
    }
  }

  it should "reassemble sparse load response beats before RF writeback" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val input = laneData(5000)
      val offsets = laneData(64)
      val sparseOut = laneData(6000)
      issueCmd(dut, VecLSUOp.sparseLoad, vrs1 = input, vrs2 = offsets)

      dut.io.sparseReq.ready.poke(true.B)
      for (beat <- 0 until params.sparseBeatCount) {
        waitFor(dut, dut.io.sparseReq.valid.peek().litToBoolean, s"sparse load beat $beat")
        dut.io.sparseReq.bits.id.expect(reqId(beat).U)
        dut.io.sparseReq.bits.op.expect(SparseMemOp.load)
        for (laneInBeat <- 0 until params.sparseLaneWidth) {
          val lane = beat * params.sparseLaneWidth + laneInBeat
          dut.io.sparseReq.bits.lanes(laneInBeat).bits.data
            .expect(input(lane).U)
          dut.io.sparseReq.bits.lanes(laneInBeat).bits.offset
            .expect(offsets(lane).U)
        }
        dut.clock.step()
      }
      dut.io.sparseReq.ready.poke(false.B)
      for (beat <- 0 until params.sparseBeatCount) {
        dut.io.sparseResp.valid.poke(true.B)
        dut.io.sparseResp.bits.id.poke(reqId(beat).U)
        for (laneInBeat <- 0 until params.sparseLaneWidth) {
          val lane = beat * params.sparseLaneWidth + laneInBeat
          dut.io.sparseResp.bits.data(laneInBeat).poke(sparseOut(lane).U)
        }
        dut.clock.step()
        dut.io.sparseResp.valid.poke(false.B)
      }
      expectRfWrite(dut, sparseOut, "sparse load RF write requests")
      expectIssueResp(dut, isStore = false)
    }
  }

  it should "complete sparse atomics without writing the vector RF" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val input = laneData(5000)
      val offsets = laneData(64)
      issueCmd(dut, VecLSUOp.sparseIntAdd, vrs1 = input, vrs2 = offsets)

      dut.io.sparseReq.ready.poke(true.B)
      for (beat <- 0 until params.sparseBeatCount) {
        waitFor(dut, dut.io.sparseReq.valid.peek().litToBoolean, s"sparse atomic beat $beat")
        dut.io.sparseReq.bits.id.expect(reqId(beat).U)
        dut.io.sparseReq.bits.op.expect(SparseMemOp.atomic)
        dut.io.sparseReq.bits.atomicOp.expect(SparseMemAtomicOp.add)
        dut.clock.step()
      }
      dut.io.sparseReq.ready.poke(false.B)
      for (beat <- 0 until params.sparseBeatCount) {
        dut.io.sparseResp.valid.poke(true.B)
        dut.io.sparseResp.bits.id.poke(reqId(beat).U)
        dut.clock.step()
        dut.io.sparseResp.valid.poke(false.B)
        for (subCore <- 0 until params.maxVecSubCore) {
          dut.io.rfWriteReq(subCore).valid.expect(false.B)
        }
      }
      expectIssueResp(dut, isStore = true)
    }
  }

  it should "send empty sparse atomic beats and wait for their responses" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      issueCmd(dut, VecLSUOp.sparseIntAdd, mask = 0)

      dut.io.sparseReq.ready.poke(true.B)
      for (beat <- 0 until params.sparseBeatCount) {
        waitFor(dut, dut.io.sparseReq.valid.peek().litToBoolean,
          s"empty sparse atomic beat $beat")
        dut.io.sparseReq.bits.id.expect(reqId(beat).U)
        expectSparseMask(dut, 0)
        dut.clock.step()
      }
      dut.io.sparseReq.ready.poke(false.B)
      for (beat <- 0 until params.sparseBeatCount) {
        dut.io.sparseResp.valid.poke(true.B)
        dut.io.sparseResp.bits.id.poke(reqId(beat).U)
        dut.clock.step()
      }
      dut.io.sparseResp.valid.poke(false.B)
      expectIssueResp(dut, isStore = true)
      for (subCore <- 0 until params.maxVecSubCore) {
        dut.io.rfWriteReq(subCore).valid.expect(false.B)
      }
    }
  }

  it should "send both sparse atomic beats when one mask is empty" in {
    val halfMask = (BigInt(1) << params.sparseLaneWidth) - 1

    for (mask <- Seq(halfMask, halfMask << params.sparseLaneWidth)) {
      simulate(new VecLSU(params)) { dut =>
        clearInputs(dut)
        issueCmd(dut, VecLSUOp.sparseIntAdd, mask = mask)
        dut.io.sparseReq.ready.poke(true.B)

        for (beat <- 0 until params.sparseBeatCount) {
          waitFor(dut, dut.io.sparseReq.valid.peek().litToBoolean,
            s"partially masked sparse atomic beat $beat")
          dut.io.sparseReq.bits.id.expect(reqId(beat).U)
          val expectedMask = (mask >> (beat * params.sparseLaneWidth)) & halfMask
          expectSparseMask(dut, expectedMask)
          dut.clock.step()
        }
        dut.io.sparseReq.ready.poke(false.B)
        for (beat <- 0 until params.sparseBeatCount) {
          dut.io.sparseResp.valid.poke(true.B)
          dut.io.sparseResp.bits.id.poke(reqId(beat).U)
          dut.clock.step()
        }
        dut.io.sparseResp.valid.poke(false.B)
        expectIssueResp(dut, isStore = true)
      }
    }
  }
}
