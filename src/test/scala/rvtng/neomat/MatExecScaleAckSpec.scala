/*
 * NeoMat Chisel test metadata
 * Tier: Regression
 * Covers: MatExec atomic payload/scale admission and table-based ordered join.
 */
package rvtng.neomat

import chisel3._
import chisel3.util.DecoupledIO
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatExecScaleAckSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    addrWidth = 12,
    MNKWidth = 8,
    sM = 2,
    sN = 2,
    sK = 2,
    cM = 4,
    cN = 8,
    cK = 32,
    busChannel = 8,
    channelWidth = 32
  )
  private val allRowMask = (BigInt(1) << params.cM) - 1

  private case class ScaleRequest(
    ownerId: BigInt,
    position: BigInt
  )

  private def pokeLoad(
    load: DecoupledIO[DPALoadCmd],
    regId: Int,
    dataType: UInt,
    wideK: Boolean
  ): Unit = {
    load.bits.regId.poke(regId.U)
    load.bits.dataType.poke(dataType)
    load.bits.wideK.poke(wideK.B)
    load.bits.addr.poke(0.U)
    load.bits.stride.poke(1.U)
    load.bits.swizzle.poke(0.U)
    load.bits.zeroPad.hiValid.poke(true.B)
    load.bits.zeroPad.wiValidMask.poke(allRowMask.U)
    load.bits.scale.ownerAddr.poke((0x80 + regId * 0x40).U)
    load.bits.scale.ownerId.poke(regId.U)
    load.bits.scale.groupSel.poke(0.U)
    load.bits.scale.ownerLast.poke(true.B)
  }

  private def initResp(resp: DecoupledIO[MatTileReadResp]): Unit = {
    resp.valid.poke(false.B)
    resp.bits.portMask.poke(0.U)
    resp.bits.regId.poke(0.U)
    if (resp.bits.position.getWidth > 0) {
      resp.bits.position.poke(0.U)
    }
    resp.bits.dataType.poke(NeoMatDataType.bf16)
    resp.bits.wideK.poke(false.B)
    resp.bits.zeroPad.hiValid.poke(true.B)
    resp.bits.zeroPad.wiValidMask.poke(allRowMask.U)
    resp.bits.last.poke(false.B)
    resp.bits.data.foreach(_.foreach(_.poke(0.U)))
  }

  private def initScaleResp(resp: DecoupledIO[MatScaleReadResp]): Unit = {
    resp.valid.poke(false.B)
    resp.bits.poke(0.U.asTypeOf(resp.bits))
  }

  private def initIO(dut: MatExec): Unit = {
    dut.io.ldA.valid.poke(false.B)
    dut.io.ldB.valid.poke(false.B)
    pokeLoad(dut.io.ldA, 0, NeoMatDataType.bf16, wideK = false)
    pokeLoad(dut.io.ldB, 0, NeoMatDataType.bf16, wideK = false)
    dut.io.calc.valid.poke(false.B)
    dut.io.calc.bits.dataType.poke(NeoMatDataType.bf16)
    dut.io.calc.bits.bf16.poke(true.B)
    dut.io.calc.bits.regA.poke(0.U)
    dut.io.calc.bits.regB.poke(0.U)
    dut.io.calc.bits.regC.poke(0.U)
    dut.io.calc.bits.cSlotMask.poke("b0001".U)
    dut.io.calc.bits.releaseA.poke(false.B)
    dut.io.calc.bits.releaseB.poke(false.B)
    dut.io.calc.bits.clear.poke(true.B)
    dut.io.calc.bits.writeback.poke(false.B)

    dut.io.busAReq.ready.poke(true.B)
    dut.io.busBReq.ready.poke(true.B)
    dut.io.busAScaleReq.ready.poke(false.B)
    dut.io.busBScaleReq.ready.poke(false.B)
    initResp(dut.io.busAResp)
    initResp(dut.io.busBResp)
    initScaleResp(dut.io.busAScaleResp)
    initScaleResp(dut.io.busBScaleResp)
    dut.clock.step(2)
  }

  private def issueLoad(
    load: DecoupledIO[DPALoadCmd],
    clock: Clock,
    regId: Int,
    dataType: UInt,
    wideK: Boolean
  ): Unit = {
    pokeLoad(load, regId, dataType, wideK)
    load.valid.poke(true.B)
    var guard = 0
    while (!load.ready.peek().litToBoolean && guard < 100) {
      clock.step()
      guard += 1
    }
    assert(guard < 100, s"load regId=$regId did not become ready")
    clock.step()
    load.valid.poke(false.B)
  }

  private def issueLoadWithLogicalOwner(
    load: DecoupledIO[DPALoadCmd],
    clock: Clock,
    regId: Int,
    logicalOwnerId: Int,
    dataType: UInt,
    wideK: Boolean
  ): Unit = {
    pokeLoad(load, regId, dataType, wideK)
    load.bits.scale.ownerId.poke(logicalOwnerId.U)
    load.valid.poke(true.B)
    var guard = 0
    while (!load.ready.peek().litToBoolean && guard < 100) {
      clock.step()
      guard += 1
    }
    assert(guard < 100, s"load regId=$regId did not become ready")
    clock.step()
    load.valid.poke(false.B)
  }

  private def collectScaleRequests(
    req: DecoupledIO[MatScaleReadReq],
    clock: Clock
  ): Seq[ScaleRequest] = {
    req.ready.poke(false.B)
    var guard = 0
    while (!req.valid.peek().litToBoolean && guard < 200) {
      clock.step()
      guard += 1
    }
    assert(guard < 200, "timed out waiting for a scale request")
    val captured = ScaleRequest(
      ownerId = req.bits.ownerId.peek().litValue,
      position = req.bits.position.peek().litValue)
    req.ready.poke(true.B)
    clock.step()
    req.ready.poke(false.B)
    Seq(captured)
  }

  private def driveScaleResponse(
    resp: DecoupledIO[MatScaleReadResp],
    req: ScaleRequest,
    bytes: Seq[Int],
    clock: Clock
  ): Unit = {
    assert(bytes.length <= MatScaleRegisters.LanesPerWord)
    initScaleResp(resp)
    resp.valid.poke(true.B)
    resp.bits.ownerId.poke(req.ownerId.U)
    resp.bits.position.poke(req.position.U)
    for (byte <- 0 until MatScaleRegisters.WordBytes) {
      resp.bits.data(byte).poke(0x7f.U)
    }
    bytes.zipWithIndex.foreach { case (value, lane) =>
      resp.bits.data(lane * MatScaleRegisters.GroupsPerWord).poke(value.U)
    }
    clock.step()
    initScaleResp(resp)
  }

  private def drivePayloadCompletion(
    resp: DecoupledIO[MatTileReadResp],
    regId: Int,
    dataType: UInt,
    wideK: Boolean,
    clock: Clock
  ): Unit = {
    initResp(resp)
    resp.valid.poke(true.B)
    resp.bits.portMask.poke(((BigInt(1) << params.busChannel) - 1).U)
    resp.bits.regId.poke(regId.U)
    if (resp.bits.position.getWidth > 0) {
      resp.bits.position.poke(0.U)
    }
    resp.bits.dataType.poke(dataType)
    resp.bits.wideK.poke(wideK.B)
    resp.bits.zeroPad.hiValid.poke(true.B)
    resp.bits.zeroPad.wiValidMask.poke(allRowMask.U)
    resp.bits.last.poke(true.B)
    clock.step()
    initResp(resp)
  }

  private def expectNoAckFor(ack: Bool, clock: Clock, cycles: Int): Unit = {
    for (_ <- 0 until cycles) {
      ack.expect(false.B)
      clock.step()
    }
    ack.expect(false.B)
  }

  private def waitForAck(ack: Bool, clock: Clock): Unit = {
    var guard = 0
    while (!ack.peek().litToBoolean && guard < 50) {
      clock.step()
      guard += 1
    }
    assert(guard < 50, "timed out waiting for joined load ack")
    ack.expect(true.B)
  }

  behavior of "MatExec scale ack merge"

  it should "ack A loads on payload completion only when scale is disabled" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatExec(params)) { dut =>
      initIO(dut)
      issueLoad(dut.io.ldA, dut.clock, 0, NeoMatDataType.bf16,
        wideK = false)

      drivePayloadCompletion(dut.io.busAResp, 0, NeoMatDataType.bf16,
        wideK = false, clock = dut.clock)
      waitForAck(dut.io.ldAAck, dut.clock)
      dut.clock.step()
      dut.io.ldAAck.expect(false.B)
      dut.io.busAScaleReq.valid.expect(false.B)
    }
  }

  it should "hold A ack until the matching tagged scale completion arrives" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatExec(params)) { dut =>
      initIO(dut)
      issueLoad(dut.io.ldA, dut.clock, 1, NeoMatDataType.mxfp8E4M3,
        wideK = false)
      val scaleReqs = collectScaleRequests(dut.io.busAScaleReq, dut.clock)
      assert(scaleReqs.length == 1)
      assert(scaleReqs.head.ownerId == 1)

      drivePayloadCompletion(dut.io.busAResp, 1, NeoMatDataType.mxfp8E4M3,
        wideK = false, clock = dut.clock)
      expectNoAckFor(dut.io.ldAAck, dut.clock, cycles = 4)
      driveScaleResponse(dut.io.busAScaleResp, scaleReqs.head,
        bytes = Seq(0x7f, 0x80, 0x81, 0x82), clock = dut.clock)
      waitForAck(dut.io.ldAAck, dut.clock)
      dut.clock.step()
      dut.io.ldAAck.expect(false.B)
    }
  }

  it should "hold B ack until payload completion when tagged scale completion arrives first" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatExec(params)) { dut =>
      initIO(dut)
      issueLoad(dut.io.ldB, dut.clock, 1, NeoMatDataType.mxfp8E4M3,
        wideK = false)
      val scaleReqs = collectScaleRequests(dut.io.busBScaleReq, dut.clock)
      assert(scaleReqs.length == 1)
      assert(scaleReqs.head.ownerId == 1)

      driveScaleResponse(dut.io.busBScaleResp, scaleReqs.head,
        bytes = Seq(0x7f, 0x80, 0x81, 0x82, 0x83, 0x84, 0x85, 0x86),
        clock = dut.clock)
      expectNoAckFor(dut.io.ldBAck, dut.clock, cycles = 4)
      drivePayloadCompletion(dut.io.busBResp, 1, NeoMatDataType.mxfp8E4M3,
        wideK = false, clock = dut.clock)
      waitForAck(dut.io.ldBAck, dut.clock)
      dut.clock.step()
      dut.io.ldBAck.expect(false.B)
    }
  }

  it should "retire completed loads strictly in allocation order" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatExec(params)) { dut =>
      initIO(dut)
      issueLoad(dut.io.ldA, dut.clock, 0, NeoMatDataType.mxfp8E4M3,
        wideK = false)
      val firstReqs = collectScaleRequests(dut.io.busAScaleReq, dut.clock)
      issueLoad(dut.io.ldA, dut.clock, 1, NeoMatDataType.mxfp8E4M3,
        wideK = false)
      val secondReqs = collectScaleRequests(dut.io.busAScaleReq, dut.clock)
      assert(firstReqs.length == 1 && secondReqs.length == 1)
      assert(firstReqs.head.ownerId == 0)
      assert(secondReqs.head.ownerId == 1)
      driveScaleResponse(dut.io.busAScaleResp, firstReqs.head,
        bytes = Seq(0x7f, 0x80, 0x81, 0x82), clock = dut.clock)
      driveScaleResponse(dut.io.busAScaleResp, secondReqs.head,
        bytes = Seq(0x81, 0x82, 0x83, 0x84), clock = dut.clock)

      drivePayloadCompletion(dut.io.busAResp, 1, NeoMatDataType.mxfp8E4M3,
        wideK = false, clock = dut.clock)
      expectNoAckFor(dut.io.ldAAck, dut.clock, cycles = 2)
      drivePayloadCompletion(dut.io.busAResp, 0, NeoMatDataType.mxfp8E4M3,
        wideK = false, clock = dut.clock)
      waitForAck(dut.io.ldAAck, dut.clock)
      dut.clock.step()
      dut.io.ldAAck.expect(true.B)
    }
  }

  it should "backpressure a second scaled load until the issue descriptor rolls" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatExec(params)) { dut =>
      initIO(dut)
      issueLoad(dut.io.ldA, dut.clock, 0, NeoMatDataType.mxfp8E4M3,
        wideK = false)

      pokeLoad(dut.io.ldA, 1, NeoMatDataType.mxfp8E4M3, wideK = false)
      dut.io.ldA.valid.poke(true.B)
      dut.io.busAScaleReq.ready.poke(false.B)
      dut.io.ldA.ready.expect(false.B)
      dut.clock.step(2)
      dut.io.ldA.ready.expect(false.B)

      dut.io.busAScaleReq.ready.poke(true.B)
      dut.io.busAScaleReq.valid.expect(true.B)
      dut.io.ldA.ready.expect(true.B)
      dut.clock.step()
      dut.io.ldA.valid.poke(false.B)
    }
  }

  it should "remap repeated logical A owners for MXFP8 and MXFP4" in {
    Seq(
      NeoMatDataType.mxfp8E4M3 -> false,
      NeoMatDataType.mxfp4 -> true
    ).foreach { case (dataType, wideK) =>
      NeomatSramTestUtils.resetSramProtoDefinitions()
      simulate(new MatExec(params)) { dut =>
        initIO(dut)

        issueLoadWithLogicalOwner(
          dut.io.ldA, dut.clock, regId = 0, logicalOwnerId = 0,
          dataType = dataType, wideK = wideK)
        val firstReq = collectScaleRequests(dut.io.busAScaleReq, dut.clock).head
        assert(firstReq.ownerId == 0)

        issueLoadWithLogicalOwner(
          dut.io.ldA, dut.clock, regId = 1, logicalOwnerId = 0,
          dataType = dataType, wideK = wideK)
        val secondReq = collectScaleRequests(dut.io.busAScaleReq, dut.clock).head
        assert(secondReq.ownerId == 1)
      }
    }
  }

  it should "remap repeated logical B owners while the first slot remains live" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatExec(params)) { dut =>
      initIO(dut)

      issueLoadWithLogicalOwner(
        dut.io.ldB, dut.clock, regId = 0, logicalOwnerId = 0,
        dataType = NeoMatDataType.mxfp8E4M3, wideK = false)
      val firstReq = collectScaleRequests(dut.io.busBScaleReq, dut.clock).head
      assert(firstReq.ownerId == 0)

      issueLoadWithLogicalOwner(
        dut.io.ldB, dut.clock, regId = 1, logicalOwnerId = 0,
        dataType = NeoMatDataType.mxfp8E4M3, wideK = false)
      val secondReq = collectScaleRequests(dut.io.busBScaleReq, dut.clock).head
      assert(secondReq.ownerId == 1)
    }
  }
}
