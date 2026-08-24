package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecLSUSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecLSU"

  private val params = VecParams(
    maxInstCount = 16,
    maxInflightBlock = 2,
    maxThreadCount = 4,
    maxVecSubCore = 4,
    laneWidth = 64,
    subRegLaneWidth = 16,
    vecWriteQueueTrackDepth = 4,
    lsuPortBytes = 128
  )

  private val threadId = 1
  private val variableId = 2
  private val rfWriteAddr = 5
  private val baseAddr = 0x1000
  private val fullMask = (BigInt(1) << params.laneWidth) - 1
  private val variableIdWidth = math.max(1, chisel3.util.log2Ceil(params.vecWriteQueueTrackDepth))

  private def u32(value: BigInt): BigInt =
    value & ((BigInt(1) << 32) - 1)

  private def reqId(beat: Int): BigInt =
    (BigInt(threadId) << (variableIdWidth + params.lsuBeatIdWidth)) |
      (BigInt(variableId) << params.lsuBeatIdWidth) |
      BigInt(beat)

  private def laneData(base: Int): Vector[BigInt] =
    Vector.tabulate(params.laneWidth)(lane => u32(base + lane))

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
    dut.io.uramReq.ready.poke(false.B)
    dut.io.uramResp.valid.poke(false.B)
    dut.io.uramResp.bits.poke(0.U.asTypeOf(new VecLSUUramResp(params)))
    dut.io.sparseReq.ready.poke(false.B)
    dut.io.sparseResp.valid.poke(false.B)
    dut.io.sparseResp.bits.poke(0.U.asTypeOf(new VecLSUSparseResp(params)))
  }

  private def issueCmd(
    dut: VecLSU,
    op: VecLSUOp.Type,
    vrs1: Vector[BigInt] = laneData(1000),
    vrs2: Vector[BigInt] = laneData(2000),
    mask: BigInt = fullMask,
    scalar: BigInt = baseAddr
  ): Unit = {
    dut.io.cmd.valid.poke(true.B)
    dut.io.cmd.bits.cmd.threadId.poke(threadId.U)
    dut.io.cmd.bits.cmd.variableId.poke(variableId.U)
    dut.io.cmd.bits.cmd.op.poke(op)
    dut.io.cmd.bits.cmd.rfWriteAddr.poke(rfWriteAddr.U)
    dut.io.cmd.bits.cmd.scalar.poke(scalar.U)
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

  it should "elaborate the new LSU credit interface skeleton" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)

      dut.io.cmdCredit.expect(4.U)
      assert(params.lsuPortBytes == 128)
      assert(params.lsuBeatCount == 2)
      assert(params.sparseLaneWidth == 32)
      assert(params.sparseBeatCount == 2)
      dut.io.uramReq.valid.expect(false.B)
      dut.io.sparseReq.valid.expect(false.B)
      dut.io.issueResp.valid.expect(false.B)
      for (i <- 0 until params.maxVecSubCore) {
        dut.io.rfWriteReq(i).valid.expect(false.B)
      }
    }
  }

  it should "split URAM stores into LSU-width beats and complete after write responses" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val storeData = laneData(1000)
      issueCmd(dut, VecLSUOp.uramStore, vrs1 = storeData)

      dut.io.uramReq.ready.poke(true.B)
      for (beat <- 0 until params.lsuBeatCount) {
        waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean, s"uram store beat $beat")
        dut.io.uramReq.bits.id.expect(reqId(beat).U)
        dut.io.uramReq.bits.isWrite.expect(true.B)
        dut.io.uramReq.bits.address.expect((baseAddr + beat * params.lsuPortBytes).U)
        dut.io.uramReq.bits.mask.expect(((BigInt(1) << params.lsuBeatLaneWidth) - 1).U)
        for (laneInBeat <- 0 until params.lsuBeatLaneWidth) {
          val lane = beat * params.lsuBeatLaneWidth + laneInBeat
          dut.io.uramReq.bits.data(laneInBeat).expect(storeData(lane).U)
        }
        dut.clock.step()
      }
      dut.io.uramReq.ready.poke(false.B)

      for (beat <- 0 until params.lsuBeatCount) {
        dut.io.uramResp.valid.poke(true.B)
        dut.io.uramResp.bits.id.poke(reqId(beat).U)
        dut.clock.step()
      }
      dut.io.uramResp.valid.poke(false.B)

      expectIssueResp(dut, isStore = true)
    }
  }

  it should "write URAM load responses back through the RF write ports" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      issueCmd(dut, VecLSUOp.uramLoad)

      dut.io.uramReq.ready.poke(true.B)
      for (beat <- 0 until params.lsuBeatCount) {
        waitFor(dut, dut.io.uramReq.valid.peek().litToBoolean, s"uram load beat $beat")
        dut.io.uramReq.bits.id.expect(reqId(beat).U)
        dut.io.uramReq.bits.isWrite.expect(false.B)
        dut.io.uramReq.bits.address.expect((baseAddr + beat * params.lsuPortBytes).U)
        dut.clock.step()
      }
      dut.io.uramReq.ready.poke(false.B)

      val loadData = laneData(3000)
      for (beat <- 0 until params.lsuBeatCount) {
        dut.io.uramResp.valid.poke(true.B)
        dut.io.uramResp.bits.id.poke(reqId(beat).U)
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

  it should "broadcast a direct scalar and preserve masked-off RF lanes" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)
      val fallback = laneData(8000)
      val scalar = BigInt("89abcdef", 16)
      val mask = (0 until params.laneWidth)
        .filter(lane => lane % 3 != 1)
        .foldLeft(BigInt(0))((bits, lane) => bits.setBit(lane))
      val expected = fallback.indices.map { lane =>
        if (mask.testBit(lane)) scalar else fallback(lane)
      }.toVector

      issueCmd(dut, VecLSUOp.scalarBroadcast, vrs1 = fallback, mask = mask, scalar = scalar)
      dut.io.uramReq.valid.expect(false.B)
      dut.io.sparseReq.valid.expect(false.B)
      expectRfWrite(dut, expected, "direct broadcast RF write")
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
      dut.io.uramReq.bits.id.expect(reqId(0).U)
      dut.io.uramReq.bits.isWrite.expect(false.B)
      dut.io.uramReq.bits.address.expect(baseAddr.U)
      dut.io.uramReq.bits.mask.expect(1.U)
      dut.clock.step()
      dut.io.uramReq.ready.poke(false.B)
      dut.io.uramReq.valid.expect(false.B)

      dut.io.uramResp.valid.poke(true.B)
      dut.io.uramResp.bits.id.poke(reqId(0).U)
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
      dut.io.sparseReq.bits.req.baseAddr.expect(baseAddr.U)
      dut.io.sparseReq.bits.req.op.expect(SparseMemOp.sm2v)
      dut.io.sparseReq.bits.req.mask.expect(1.U)
      for (lane <- 0 until params.sparseLaneWidth) {
        dut.io.sparseReq.bits.req.offset(lane).expect(0.U)
      }
      dut.clock.step()
      dut.io.sparseReq.ready.poke(false.B)
      dut.io.sparseReq.valid.expect(false.B)

      dut.io.sparseResp.valid.poke(true.B)
      dut.io.sparseResp.bits.id.poke(reqId(0).U)
      dut.io.sparseResp.bits.outData(0).poke(scalar.U)
      for (lane <- 1 until params.sparseLaneWidth) {
        dut.io.sparseResp.bits.outData(lane).poke((scalar + lane).U)
      }
      dut.clock.step()
      dut.io.sparseResp.valid.poke(false.B)

      expectRfWrite(dut, expected, "SparseMem broadcast RF write")
      expectIssueResp(dut, isStore = false)
    }
  }

  it should "split sparse stores into two ordered 32-lane request-response beats" in {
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
        dut.io.sparseReq.bits.req.baseAddr.expect(baseAddr.U)
        dut.io.sparseReq.bits.req.op.expect(SparseMemOp.v2sm)
        dut.io.sparseReq.bits.req.mask.expect(((mask >> (beat * params.sparseLaneWidth)) & beatMask).U)
        for (laneInBeat <- 0 until params.sparseLaneWidth) {
          val lane = beat * params.sparseLaneWidth + laneInBeat
          dut.io.sparseReq.bits.req.inData(laneInBeat).expect(data(lane).U)
          dut.io.sparseReq.bits.req.offset(laneInBeat).expect(offsets(lane).U)
        }
        dut.clock.step()

        // SparseMem only accepts the next half after returning this half.
        dut.io.sparseReq.valid.expect(false.B)
        dut.io.sparseResp.valid.poke(true.B)
        dut.io.sparseResp.bits.id.poke(reqId(beat).U)
        dut.clock.step()
        dut.io.sparseResp.valid.poke(false.B)
      }
      dut.io.sparseReq.ready.poke(false.B)

      for (s <- 0 until params.maxVecSubCore) {
        dut.io.rfWriteReq(s).valid.expect(false.B)
      }
      expectIssueResp(dut, isStore = true)
    }
  }

  it should "reassemble both sparse load and atomic response beats before RF writeback" in {
    val cases = Seq(
      (VecLSUOp.sparseLoad, SparseMemOp.sm2v, 6000),
      (VecLSUOp.sparseIntAdd, SparseMemOp.intAdd, 7000)
    )

    cases.foreach { case (lsuOp, sparseOp, outputBase) =>
      simulate(new VecLSU(params)) { dut =>
        clearInputs(dut)
        val input = laneData(5000)
        val offsets = laneData(64)
        val sparseOut = laneData(outputBase)
        issueCmd(dut, lsuOp, vrs1 = input, vrs2 = offsets)

        dut.io.sparseReq.ready.poke(true.B)
        for (beat <- 0 until params.sparseBeatCount) {
          waitFor(dut, dut.io.sparseReq.valid.peek().litToBoolean, s"sparse writeback beat $beat")
          dut.io.sparseReq.bits.id.expect(reqId(beat).U)
          dut.io.sparseReq.bits.req.op.expect(sparseOp)
          for (laneInBeat <- 0 until params.sparseLaneWidth) {
            val lane = beat * params.sparseLaneWidth + laneInBeat
            dut.io.sparseReq.bits.req.inData(laneInBeat).expect(input(lane).U)
            dut.io.sparseReq.bits.req.offset(laneInBeat).expect(offsets(lane).U)
          }
          dut.clock.step()

          dut.io.sparseReq.valid.expect(false.B)
          dut.io.sparseResp.valid.poke(true.B)
          dut.io.sparseResp.bits.id.poke(reqId(beat).U)
          for (laneInBeat <- 0 until params.sparseLaneWidth) {
            val lane = beat * params.sparseLaneWidth + laneInBeat
            dut.io.sparseResp.bits.outData(laneInBeat).poke(sparseOut(lane).U)
          }
          dut.clock.step()
          dut.io.sparseResp.valid.poke(false.B)
        }
        dut.io.sparseReq.ready.poke(false.B)

        for (s <- 0 until params.maxVecSubCore) {
          dut.io.rfWriteReq(s).ready.poke(true.B)
        }
        waitFor(dut, dut.io.rfWriteReq.map(_.valid.peek().litToBoolean).forall(identity),
          "sparse RF write requests")
        for (s <- 0 until params.maxVecSubCore) {
          dut.io.rfWriteReq(s).bits.addr.expect(rfWriteAddr.U)
          for (l <- 0 until params.subRegLaneWidth) {
            val lane = s * params.subRegLaneWidth + l
            dut.io.rfWriteReq(s).bits.data(l).expect(sparseOut(lane).U)
          }
        }
        dut.clock.step()

        expectIssueResp(dut, isStore = false)
      }
    }
  }
}
