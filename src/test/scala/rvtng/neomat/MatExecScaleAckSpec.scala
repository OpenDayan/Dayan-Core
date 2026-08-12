/*
 * NeoMat Chisel test metadata
 * Tier: Regression
 * Covers: MatExec payload/scale ack pairing, flush behavior, stale-ack draining, and scale quiescence.
 * Notes: Race-specific cases should stay minimal and fold into scale-ack scenarios once generalized.
 */
package rvtng.neomat

import chisel3._
import chisel3.util.DecoupledIO
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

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
    regId: BigInt,
    position: BigInt,
    portMask: BigInt,
    dataType: BigInt,
    wideK: Boolean,
    last: Boolean
  )

  private def pokeLoad(
    load: DecoupledIO[DPALoadCmd],
    regId: Int,
    dataType: UInt,
    wideK: Boolean,
    scaleEnable: Boolean
  ): Unit = {
    load.bits.regId.poke(regId.U)
    load.bits.dataType.poke(dataType)
    load.bits.wideK.poke(wideK.B)
    load.bits.addr.poke(0.U)
    load.bits.stride.poke(1.U)
    load.bits.swizzle.poke(0.U)
    load.bits.zeroPad.hiValid.poke(true.B)
    load.bits.zeroPad.wiValidMask.poke(allRowMask.U)
    load.bits.scale.enable.poke(scaleEnable.B)
    load.bits.scale.addr.poke(0x80.U)
    load.bits.scale.stride.poke(1.U)
    load.bits.scale.zeroPad.hiValid.poke(true.B)
    load.bits.scale.zeroPad.wiValidMask.poke(allRowMask.U)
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

  private def initIO(dut: MatExec): Unit = {
    dut.io.ldA.valid.poke(false.B)
    dut.io.ldB.valid.poke(false.B)
    pokeLoad(dut.io.ldA, 0, NeoMatDataType.bf16, wideK = false, scaleEnable = false)
    pokeLoad(dut.io.ldB, 0, NeoMatDataType.bf16, wideK = false, scaleEnable = false)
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
    initResp(dut.io.busAScaleResp)
    initResp(dut.io.busBScaleResp)
    dut.clock.step(2)
  }

  private def issueLoad(
    load: DecoupledIO[DPALoadCmd],
    clock: Clock,
    regId: Int,
    dataType: UInt,
    wideK: Boolean,
    scaleEnable: Boolean
  ): Unit = {
    pokeLoad(load, regId, dataType, wideK, scaleEnable)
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
    req: DecoupledIO[MatInnerTileReadReq],
    clock: Clock
  ): Seq[ScaleRequest] = {
    req.ready.poke(false.B)
    val requests = ArrayBuffer.empty[ScaleRequest]
    var complete = false
    var guard = 0
    while (!complete && guard < 200) {
      while (!req.valid.peek().litToBoolean && guard < 200) {
        clock.step()
        guard += 1
      }
      assert(guard < 200, "timed out waiting for a scale request")
      val captured = ScaleRequest(
        regId = req.bits.regId.peek().litValue,
        position = req.bits.position.peek().litValue,
        portMask = req.bits.portMask.peek().litValue,
        dataType = req.bits.dataType.peek().litValue,
        wideK = req.bits.wideK.peek().litToBoolean,
        last = req.bits.last.peek().litToBoolean
      )
      requests += captured
      complete = captured.last
      req.ready.poke(true.B)
      clock.step()
      req.ready.poke(false.B)
      guard += 1
    }
    assert(complete, "scale request sequence did not produce a last request")
    requests.toSeq
  }

  private def driveScaleResponse(
    resp: DecoupledIO[MatTileReadResp],
    req: ScaleRequest,
    bytes: Seq[Int],
    clock: Clock
  ): Unit = {
    val activePorts = (0 until params.busChannel).filter(req.portMask.testBit)
    assert(bytes.length == activePorts.length,
      s"need ${activePorts.length} response bytes for portMask 0x${req.portMask.toString(16)}")
    initResp(resp)
    resp.valid.poke(true.B)
    resp.bits.portMask.poke(req.portMask.U)
    resp.bits.regId.poke(req.regId.U)
    resp.bits.position.poke(req.position.U)
    resp.bits.dataType.poke(req.dataType.U)
    resp.bits.wideK.poke(req.wideK.B)
    resp.bits.zeroPad.hiValid.poke(true.B)
    resp.bits.zeroPad.wiValidMask.poke(allRowMask.U)
    resp.bits.last.poke(req.last.B)
    activePorts.zip(bytes).foreach { case (port, byte) =>
      resp.bits.data(port)(0).poke(byte.U)
    }
    clock.step()
    initResp(resp)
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
        wideK = false, scaleEnable = false)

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
        wideK = false, scaleEnable = true)
      val scaleReqs = collectScaleRequests(dut.io.busAScaleReq, dut.clock)
      assert(scaleReqs.length == 1)
      assert(scaleReqs.head.regId == 1)
      assert(scaleReqs.head.dataType == NeoMatDataType.mxfp8E4M3.litValue)
      assert(scaleReqs.head.portMask == 0x0f)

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
        wideK = false, scaleEnable = true)
      val scaleReqs = collectScaleRequests(dut.io.busBScaleReq, dut.clock)
      assert(scaleReqs.length == 1)
      assert(scaleReqs.head.regId == 1)
      assert(scaleReqs.head.dataType == NeoMatDataType.mxfp8E4M3.litValue)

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

  it should "not join payload and scale completions belonging to different regIds" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatExec(params)) { dut =>
      initIO(dut)
      issueLoad(dut.io.ldA, dut.clock, 0, NeoMatDataType.mxfp8E4M3,
        wideK = false, scaleEnable = true)
      issueLoad(dut.io.ldA, dut.clock, 1, NeoMatDataType.mxfp8E4M3,
        wideK = false, scaleEnable = true)

      val firstReqs = collectScaleRequests(dut.io.busAScaleReq, dut.clock)
      val secondReqs = collectScaleRequests(dut.io.busAScaleReq, dut.clock)
      assert(firstReqs.length == 1 && secondReqs.length == 1)
      assert(firstReqs.head.regId == 0)
      assert(secondReqs.head.regId == 1)
      // Generation is per physical slot, so two first allocations may have the
      // same position. The response owner is the (regId, position) tuple.
      assert((firstReqs.head.regId, firstReqs.head.position) !=
        (secondReqs.head.regId, secondReqs.head.position))

      // The queue head is regId 0. Completing its payload and regId 1's scale
      // must not be mistaken for one completed load.
      drivePayloadCompletion(dut.io.busAResp, 0, NeoMatDataType.mxfp8E4M3,
        wideK = false, clock = dut.clock)
      expectNoAckFor(dut.io.ldAAck, dut.clock, cycles = 4)
      driveScaleResponse(dut.io.busAScaleResp, secondReqs.head,
        bytes = Seq(0x81, 0x82, 0x83, 0x84), clock = dut.clock)
      expectNoAckFor(dut.io.ldAAck, dut.clock, cycles = 4)

      driveScaleResponse(dut.io.busAScaleResp, firstReqs.head,
        bytes = Seq(0x7f, 0x80, 0x81, 0x82), clock = dut.clock)
      waitForAck(dut.io.ldAAck, dut.clock)
      dut.clock.step()
      dut.io.ldAAck.expect(false.B)

      // regId 1's early scale completion remains tagged and is joined only
      // after regId 1's own payload completes.
      drivePayloadCompletion(dut.io.busAResp, 1, NeoMatDataType.mxfp8E4M3,
        wideK = false, clock = dut.clock)
      waitForAck(dut.io.ldAAck, dut.clock)
      dut.clock.step()
      dut.io.ldAAck.expect(false.B)
    }
  }
}
