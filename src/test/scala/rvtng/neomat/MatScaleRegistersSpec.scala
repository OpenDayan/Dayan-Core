/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: slot-scale admission, physical-slot isolation/reuse, affine starts, padding identity, and MXFP4 groups.
 * Notes: Generation/stale-response ownership is isolated in MatScaleRegistersFlushRaceSpec.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

class MatScaleRegistersSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    addrWidth = 12,
    MNKWidth = 8,
    sM = 2,
    sN = 1,
    sK = 2,
    cM = 4,
    cN = 2,
    cK = 1,
    busChannel = 2,
    channelWidth = 8
  )
  private val lanes = params.cM
  private val log2CountXTile = 2
  private val fullMask = (BigInt(1) << params.cM) - 1

  private final case class IssuedReq(
    regId: Int,
    position: BigInt,
    addr: BigInt,
    portMask: BigInt,
    last: Boolean,
    dataType: BigInt,
    wideK: Boolean
  )

  private def e8m0Exp(raw: Int): Int = raw - 127

  private def initIO(dut: MatScaleRegisters): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdIn.bits.regId.poke(0.U)
    dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.mxfp8E4M3)
    dut.io.cmdIn.bits.wideK.poke(false.B)
    dut.io.cmdIn.bits.addr.poke(0.U)
    dut.io.cmdIn.bits.stride.poke(0.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
    dut.io.cmdIn.bits.zeroPad.wiValidMask.poke(fullMask.U)
    dut.io.cmdIn.bits.scale.enable.poke(false.B)
    dut.io.cmdIn.bits.scale.addr.poke(0.U)
    dut.io.cmdIn.bits.scale.stride.poke(0.U)
    dut.io.cmdIn.bits.scale.zeroPad.hiValid.poke(true.B)
    dut.io.cmdIn.bits.scale.zeroPad.wiValidMask.poke(fullMask.U)
    dut.io.busReq.ready.poke(true.B)
    dut.io.busResp.foreach { resp =>
      resp.valid.poke(false.B)
      resp.regId.poke(0.U)
      resp.position.poke(0.U)
      resp.dataType.poke(NeoMatDataType.mxfp8E4M3)
      resp.wideK.poke(false.B)
      resp.zeroPad.hiValid.poke(true.B)
      resp.zeroPad.wiValidMask.poke(fullMask.U)
      resp.last.poke(false.B)
      resp.data.foreach(_.poke(0.U))
    }
    dut.io.re.poke(false.B)
    dut.io.readSlot.poke(0.U)
    dut.io.flush.poke(false.B)
    dut.io.release.valid.poke(false.B)
    dut.io.release.bits.poke(0.U)
  }

  private def waitCmdReady(dut: MatScaleRegisters): Unit = {
    var guard = 0
    while (!dut.io.cmdIn.ready.peek().litToBoolean && guard < 100) {
      dut.clock.step()
      guard += 1
    }
    assert(guard < 100, "scale command did not become ready")
  }

  /** Returns whether this command generated the immediate no-traffic ack used
    * by an entirely padded slot.
    */
  private def issueScaleSlot(
    dut: MatScaleRegisters,
    slot: Int,
    scaleAddr: Int,
    scaleStride: Int,
    dataType: UInt = NeoMatDataType.mxfp8E4M3,
    wideK: Boolean = false,
    hiValid: Boolean = true,
    wiMask: BigInt = fullMask
  ): Boolean = {
    waitCmdReady(dut)
    dut.io.cmdIn.bits.regId.poke(slot.U)
    dut.io.cmdIn.bits.dataType.poke(dataType)
    dut.io.cmdIn.bits.wideK.poke(wideK.B)
    dut.io.cmdIn.bits.scale.enable.poke(true.B)
    dut.io.cmdIn.bits.scale.addr.poke(scaleAddr.U)
    dut.io.cmdIn.bits.scale.stride.poke(scaleStride.U)
    dut.io.cmdIn.bits.scale.zeroPad.hiValid.poke(hiValid.B)
    dut.io.cmdIn.bits.scale.zeroPad.wiValidMask.poke(wiMask.U)
    dut.io.cmdIn.valid.poke(true.B)
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.ack.peek().litToBoolean
  }

  private def collectRequestsThroughLast(dut: MatScaleRegisters): Seq[IssuedReq] = {
    val requests = ArrayBuffer.empty[IssuedReq]
    var sawLast = false
    var guard = 0
    while (!sawLast && guard < 200) {
      if (dut.io.busReq.valid.peek().litToBoolean) {
        val req = IssuedReq(
          regId = dut.io.busReq.bits.regId.peek().litValue.toInt,
          position = dut.io.busReq.bits.position.peek().litValue,
          addr = dut.io.busReq.bits.addr.peek().litValue,
          portMask = dut.io.busReq.bits.portMask.peek().litValue,
          last = dut.io.busReq.bits.last.peek().litToBoolean,
          dataType = dut.io.busReq.bits.dataType.peek().litValue,
          wideK = dut.io.busReq.bits.wideK.peek().litToBoolean
        )
        requests += req
        sawLast = req.last
      }
      dut.clock.step()
      guard += 1
    }
    assert(guard < 200 && sawLast, "scale request stream did not reach last")
    requests.toSeq
  }

  private def pokeResponse(
    dut: MatScaleRegisters,
    req: IssuedReq,
    rawByActivePort: Seq[Int],
    stale: Boolean = false
  ): Unit = {
    var rawIdx = 0
    for (port <- 0 until params.busChannel) {
      val active = ((req.portMask >> port) & 1) != 0
      val resp = dut.io.busResp(port)
      resp.valid.poke(active.B)
      resp.regId.poke(req.regId.U)
      resp.position.poke(req.position.U)
      resp.dataType.poke(req.dataType.U)
      resp.wideK.poke(req.wideK.B)
      resp.zeroPad.hiValid.poke(true.B)
      resp.zeroPad.wiValidMask.poke(fullMask.U)
      resp.last.poke(req.last.B)
      resp.data.foreach(_.poke(0.U))
      if (active) {
        require(rawIdx < rawByActivePort.length)
        // MatMemLoadTaskIssue returns the selected byte in data(0) for byteMode.
        resp.data(0).poke(rawByActivePort(rawIdx).U)
        rawIdx += 1
      }
    }
    require(rawIdx == rawByActivePort.length)
    dut.io.staleResponseDrop.expect(stale.B)
  }

  private def clearResponse(dut: MatScaleRegisters): Unit = {
    dut.io.busResp.foreach(_.valid.poke(false.B))
  }

  private def driveResponse(
    dut: MatScaleRegisters,
    req: IssuedReq,
    rawByActivePort: Seq[Int],
    stale: Boolean = false
  ): Unit = {
    pokeResponse(dut, req, rawByActivePort, stale)
    dut.clock.step()
    clearResponse(dut)
  }

  private def expectAckAndClear(
    dut: MatScaleRegisters,
    expected: Boolean,
    slot: Int = 0
  ): Unit = {
    dut.io.ack.expect(expected.B)
    if (expected) {
      dut.io.ackRegId.expect(slot.U)
    }
    dut.clock.step()
    dut.io.ack.expect(false.B)
  }

  private def releaseSlot(dut: MatScaleRegisters, slot: Int): Unit = {
    dut.io.release.valid.poke(true.B)
    dut.io.release.bits.poke(slot.U)
    dut.clock.step()
    dut.io.release.valid.poke(false.B)
  }

  private def readSlot(dut: MatScaleRegisters, slot: Int): Unit = {
    dut.io.readSlot.poke(slot.U)
    dut.io.re.poke(true.B)
    dut.clock.step()
    dut.io.re.poke(false.B)
    dut.io.readReady.expect(true.B)
  }

  private def expectMxfp8Slot(dut: MatScaleRegisters, raws: Seq[Int]): Unit = {
    require(raws.length == lanes)
    for (lane <- 0 until lanes) {
      dut.io.data(lane)(0).expect(e8m0Exp(raws(lane)).S(9.W))
      for (group <- 1 until MatScaleRegisters.Mxfp4GroupsPerCalc) {
        dut.io.data(lane)(group).expect(0.S(9.W))
      }
    }
  }

  behavior of "MatScaleRegisters per-regId companion storage"

  it should "bypass disabled scale commands without bus traffic or a scale ack" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(params, log2CountXTile, lanes)) { dut =>
      initIO(dut)

      dut.io.cmdIn.bits.scale.enable.poke(false.B)
      dut.io.cmdIn.valid.poke(true.B)
      dut.io.cmdIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      dut.io.busReq.valid.expect(false.B)
      dut.io.ack.expect(false.B)
    }
  }

  it should "fill and read two MXFP8 physical slots independently" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(params, log2CountXTile, lanes)) { dut =>
      initIO(dut)

      assert(!issueScaleSlot(dut, slot = 0, scaleAddr = 0x20, scaleStride = 3))
      val slot0Reqs = collectRequestsThroughLast(dut)
      assert(slot0Reqs.map(_.regId) == Seq(0, 0))
      assert(slot0Reqs.map(_.addr) == Seq(0x20, 0x26))
      assert(slot0Reqs.map(_.portMask) == Seq(3, 3))
      assert(slot0Reqs.map(_.last) == Seq(false, true))

      assert(!issueScaleSlot(dut, slot = 1, scaleAddr = 0x50, scaleStride = 5))
      val slot1Reqs = collectRequestsThroughLast(dut)
      assert(slot1Reqs.map(_.regId) == Seq(1, 1))
      assert(slot1Reqs.map(_.addr) == Seq(0x50, 0x5a))
      assert((slot1Reqs.head.regId, slot1Reqs.head.position) !=
        (slot0Reqs.head.regId, slot0Reqs.head.position),
        "request ownership is the complete {regId, generation, transaction} token")

      // Complete the younger physical slot first. Ack and storage are tagged by
      // regId rather than credited to a whole logical window.
      driveResponse(dut, slot1Reqs(0), Seq(0x90, 0x91))
      expectAckAndClear(dut, expected = false)
      driveResponse(dut, slot1Reqs(1), Seq(0x92, 0x93))
      expectAckAndClear(dut, expected = true, slot = 1)

      driveResponse(dut, slot0Reqs(0), Seq(0x80, 0x81))
      expectAckAndClear(dut, expected = false)
      driveResponse(dut, slot0Reqs(1), Seq(0x82, 0x83))
      expectAckAndClear(dut, expected = true, slot = 0)

      readSlot(dut, slot = 0)
      expectMxfp8Slot(dut, Seq(0x80, 0x81, 0x82, 0x83))
      readSlot(dut, slot = 1)
      expectMxfp8Slot(dut, Seq(0x90, 0x91, 0x92, 0x93))
    }
  }

  it should "release and reuse one slot without changing another live slot" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(params, log2CountXTile, lanes)) { dut =>
      initIO(dut)

      assert(!issueScaleSlot(dut, slot = 0, scaleAddr = 0x10, scaleStride = 1))
      val firstSlot0 = collectRequestsThroughLast(dut)
      firstSlot0.zip(Seq(Seq(0x80, 0x81), Seq(0x82, 0x83))).zipWithIndex.foreach {
        case ((req, raw), idx) =>
          driveResponse(dut, req, raw)
          expectAckAndClear(dut, expected = idx == firstSlot0.size - 1, slot = 0)
      }

      assert(!issueScaleSlot(dut, slot = 1, scaleAddr = 0x40, scaleStride = 1))
      val slot1Reqs = collectRequestsThroughLast(dut)
      slot1Reqs.zip(Seq(Seq(0x88, 0x89), Seq(0x8a, 0x8b))).zipWithIndex.foreach {
        case ((req, raw), idx) =>
          driveResponse(dut, req, raw)
          expectAckAndClear(dut, expected = idx == slot1Reqs.size - 1, slot = 1)
      }

      releaseSlot(dut, slot = 0)
      assert(!issueScaleSlot(dut, slot = 0, scaleAddr = 0x70, scaleStride = 1))
      val secondSlot0 = collectRequestsThroughLast(dut)
      assert(secondSlot0.head.position != firstSlot0.head.position)
      secondSlot0.zip(Seq(Seq(0x98, 0x99), Seq(0x9a, 0x9b))).zipWithIndex.foreach {
        case ((req, raw), idx) =>
          driveResponse(dut, req, raw)
          expectAckAndClear(dut, expected = idx == secondSlot0.size - 1, slot = 0)
      }

      readSlot(dut, slot = 0)
      expectMxfp8Slot(dut, Seq(0x98, 0x99, 0x9a, 0x9b))
      readSlot(dut, slot = 1)
      expectMxfp8Slot(dut, Seq(0x88, 0x89, 0x8a, 0x8b))
    }
  }

  it should "return identity for padded lanes and for an entirely padded A slot" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(params, log2CountXTile, lanes)) { dut =>
      initIO(dut)

      // Seed every lane with non-identity values, then reuse this physical slot
      // with holes. The holes must not expose the previous owner's SRAM bytes.
      assert(!issueScaleSlot(dut, slot = 2, scaleAddr = 0x10, scaleStride = 1))
      val oldReqs = collectRequestsThroughLast(dut)
      oldReqs.zip(Seq(Seq(0x90, 0x91), Seq(0x92, 0x93))).zipWithIndex.foreach {
        case ((req, raw), idx) =>
          driveResponse(dut, req, raw)
          expectAckAndClear(dut, expected = idx == oldReqs.size - 1, slot = 2)
      }
      releaseSlot(dut, slot = 2)

      val sparseMask = BigInt("1001", 2)
      assert(!issueScaleSlot(
        dut, slot = 2, scaleAddr = 0x30, scaleStride = 4, wiMask = sparseMask))
      val sparseReqs = collectRequestsThroughLast(dut)
      assert(sparseReqs.map(_.addr) == Seq(0x30, 0x3c))
      assert(sparseReqs.map(_.portMask) == Seq(1, 1))
      driveResponse(dut, sparseReqs(0), Seq(0x84))
      expectAckAndClear(dut, expected = false)
      driveResponse(dut, sparseReqs(1), Seq(0x8a))
      expectAckAndClear(dut, expected = true, slot = 2)

      readSlot(dut, slot = 2)
      dut.io.data(0)(0).expect(e8m0Exp(0x84).S(9.W))
      dut.io.data(1)(0).expect(0.S(9.W))
      dut.io.data(2)(0).expect(0.S(9.W))
      dut.io.data(3)(0).expect(e8m0Exp(0x8a).S(9.W))

      // hiValid=false has no required transactions and acks the exact regId
      // immediately with all groups reading as identity.
      assert(issueScaleSlot(
        dut, slot = 3, scaleAddr = 0x90, scaleStride = 7, hiValid = false))
      dut.io.ackRegId.expect(3.U)
      dut.io.busReq.valid.expect(false.B)
      dut.clock.step()
      dut.io.ack.expect(false.B)
      readSlot(dut, slot = 3)
      for (lane <- 0 until lanes; group <- 0 until MatScaleRegisters.Mxfp4GroupsPerCalc) {
        dut.io.data(lane)(group).expect(0.S(9.W))
      }
    }
  }

  it should "offset an affine scale base to a nonzero first valid lane" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(params, log2CountXTile, lanes)) { dut =>
      initIO(dut)

      // scale.addr names physical lane zero.  With only lanes 2 and 3 valid,
      // the compact two-port request must begin at base + 2*stride, not base.
      assert(!issueScaleSlot(
        dut,
        slot = 0,
        scaleAddr = 0x30,
        scaleStride = 4,
        wiMask = BigInt("1100", 2)))
      val requests = collectRequestsThroughLast(dut)
      assert(requests.length == 1)
      assert(requests.head.addr == 0x38)
      assert(requests.head.portMask == 3)
      assert(requests.head.last)

      driveResponse(dut, requests.head, Seq(0x88, 0x89))
      expectAckAndClear(dut, expected = true, slot = 0)
      readSlot(dut, slot = 0)
      dut.io.data(0)(0).expect(0.S(9.W))
      dut.io.data(1)(0).expect(0.S(9.W))
      dut.io.data(2)(0).expect(e8m0Exp(0x88).S(9.W))
      dut.io.data(3)(0).expect(e8m0Exp(0x89).S(9.W))
    }
  }

  it should "serialize a response completion against a different all-padding command completion" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(params, log2CountXTile, lanes)) { dut =>
      initIO(dut)

      assert(!issueScaleSlot(dut, slot = 0, scaleAddr = 0x20, scaleStride = 1))
      val slot0Reqs = collectRequestsThroughLast(dut)
      assert(slot0Reqs.length == 2)

      driveResponse(dut, slot0Reqs.head, Seq(0x80, 0x81))
      dut.io.ack.expect(false.B)

      // Hold an immediately completing slot-1 command while slot 0's final
      // response completes. The single tagged ack port cannot represent both
      // completions in this cycle, so the command must not fire yet.
      dut.io.cmdIn.bits.regId.poke(1.U)
      dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.mxfp8E4M3)
      dut.io.cmdIn.bits.wideK.poke(false.B)
      dut.io.cmdIn.bits.scale.enable.poke(true.B)
      dut.io.cmdIn.bits.scale.addr.poke(0x60.U)
      dut.io.cmdIn.bits.scale.stride.poke(3.U)
      dut.io.cmdIn.bits.scale.zeroPad.hiValid.poke(false.B)
      dut.io.cmdIn.bits.scale.zeroPad.wiValidMask.poke(fullMask.U)
      dut.io.cmdIn.valid.poke(true.B)
      pokeResponse(dut, slot0Reqs.last, Seq(0x82, 0x83))

      dut.io.cmdIn.ready.expect(false.B)
      dut.clock.step()
      clearResponse(dut)

      // First report the response-owned slot. With the response removed, the
      // still-valid all-padding command is accepted on the following edge.
      dut.io.ack.expect(true.B)
      dut.io.ackRegId.expect(0.U)
      dut.io.cmdIn.valid.expect(true.B)
      dut.io.cmdIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      // The immediately completing command produces the next tagged ack; no
      // completion was overwritten, and it creates no scale-memory traffic.
      dut.io.ack.expect(true.B)
      dut.io.ackRegId.expect(1.U)
      dut.io.busReq.valid.expect(false.B)
      dut.clock.step()
      dut.io.ack.expect(false.B)
    }
  }

  it should "store four independent MXFP4 K32 scale groups per lane" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(params, log2CountXTile, lanes)) { dut =>
      initIO(dut)

      assert(!issueScaleSlot(
        dut,
        slot = 1,
        scaleAddr = 0x100,
        scaleStride = 8,
        dataType = NeoMatDataType.mxfp4,
        wideK = true
      ))
      val reqs = collectRequestsThroughLast(dut)
      assert(reqs.length == MatScaleRegisters.Mxfp4GroupsPerCalc * 2)
      assert(reqs.map(_.addr) == Seq(
        0x100, 0x110,
        0x101, 0x111,
        0x102, 0x112,
        0x103, 0x113
      ))
      assert(reqs.forall(_.portMask == 3))
      assert(reqs.dropRight(1).forall(req => !req.last) && reqs.last.last)

      val expectedRaw = Array.ofDim[Int](lanes, MatScaleRegisters.Mxfp4GroupsPerCalc)
      reqs.zipWithIndex.foreach { case (req, txn) =>
        val group = txn / 2
        val chunk = txn % 2
        val raw0 = 0x80 + group * 8 + chunk * 2
        val raw1 = raw0 + 1
        expectedRaw(chunk * 2)(group) = raw0
        expectedRaw(chunk * 2 + 1)(group) = raw1
        driveResponse(dut, req, Seq(raw0, raw1))
        expectAckAndClear(dut, expected = txn == reqs.size - 1, slot = 1)
      }

      readSlot(dut, slot = 1)
      for (lane <- 0 until lanes; group <- 0 until MatScaleRegisters.Mxfp4GroupsPerCalc) {
        dut.io.data(lane)(group).expect(e8m0Exp(expectedRaw(lane)(group)).S(9.W))
      }
    }
  }
}
