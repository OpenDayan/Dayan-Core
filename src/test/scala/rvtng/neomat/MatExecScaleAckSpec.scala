/*
 * NeoMat Chisel test metadata
 * Tier: Regression
 * Covers: MatExec payload/scale ack pairing, flush behavior, stale ack draining, and scale quiescence.
 * Notes: Race-specific cases should stay minimal and fold into scale-ack scenarios once generalized.
 */
package rvtng.neomat

import chisel3._
import chisel3.util.DecoupledIO
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatExecScaleAckSpec extends AnyFlatSpec with ChiselSim {
  private val params = MatParams(
    addrWidth = 12,
    MNKWidth = 8,
    sM = 2,
    sN = 1,
    sK = 2,
    cM = 2,
    cN = 2,
    cK = 32,
    busChannel = 2,
    channelWidth = 32
  )

  private def pokeLoad(load: DecoupledIO[DPALoadCmd], scaleEnable: Boolean): Unit = {
    load.bits.regId.poke(0.U)
    load.bits.dataType.poke(NeoMatDataType.bf16)
    load.bits.wideK.poke(false.B)
    load.bits.addr.poke(0.U)
    load.bits.stride.poke(1.U)
    load.bits.swizzle.poke(0.U)
    load.bits.zeroPad.hiValid.poke(true.B)
    load.bits.zeroPad.wiValidMask.poke("b11".U)
    load.bits.scale.enable.poke(scaleEnable.B)
    load.bits.scale.addr.poke(0x80.U)
    load.bits.scale.stride.poke(1.U)
    load.bits.scale.zeroPad.hiValid.poke(true.B)
    load.bits.scale.zeroPad.wiValidMask.poke("b11".U)
    load.bits.scale.windowStart.poke(scaleEnable.B)
    load.bits.scale.windowLast.poke(scaleEnable.B)
    load.bits.scale.windowBaseAddr.poke(0x80.U)
    load.bits.scale.rowStride.poke(params.channelWidth.U)
    load.bits.scale.activeRows.poke(params.cM.U)
    load.bits.scale.activeKGroups.poke(1.U)
    load.bits.scale.windowCmdCount.poke(1.U)
    load.bits.scale.rowValidMask.poke(((BigInt(1) << params.cM) - 1).U)
  }

  private def initResp[T <: MatInnerTileChannelReadResp](resp: Vec[T]): Unit = {
    resp.foreach { r =>
      r.valid.poke(false.B)
      r.regId.poke(0.U)
      if (r.position.getWidth > 0) {
        r.position.poke(0.U)
      }
      r.dataType.poke(NeoMatDataType.bf16)
      r.wideK.poke(false.B)
      r.zeroPad.hiValid.poke(true.B)
      r.zeroPad.wiValidMask.poke("b11".U)
      r.last.poke(false.B)
      r.data.foreach(_.poke(0.U))
    }
  }

  private def initIO(dut: MatExec): Unit = {
    dut.io.ldA.valid.poke(false.B)
    dut.io.ldB.valid.poke(false.B)
    pokeLoad(dut.io.ldA, scaleEnable = false)
    pokeLoad(dut.io.ldB, scaleEnable = false)
    dut.io.calc.valid.poke(false.B)
    dut.io.calc.bits.dataType.poke(NeoMatDataType.bf16)
    dut.io.calc.bits.bf16.poke(true.B)
    dut.io.calc.bits.regA.poke(0.U)
    dut.io.calc.bits.regB.poke(0.U)
    dut.io.calc.bits.regC.poke(0.U)
    dut.io.calc.bits.scaleASlot.poke(0.U)
    dut.io.calc.bits.scaleBSlot.poke(0.U)
    dut.io.calc.bits.releaseA.poke(false.B)
    dut.io.calc.bits.releaseB.poke(false.B)
    dut.io.calc.bits.clear.poke(true.B)
    dut.io.calc.bits.writeback.poke(false.B)

    dut.io.result.ready.poke(true.B)
    dut.io.busAReq.ready.poke(true.B)
    dut.io.busBReq.ready.poke(true.B)
    dut.io.busAScaleReq.ready.poke(false.B)
    dut.io.busBScaleReq.ready.poke(false.B)
    dut.io.busAAck.poke(false.B)
    dut.io.busBAck.poke(false.B)
    dut.io.busAScaleAck.poke(false.B)
    dut.io.busBScaleAck.poke(false.B)
    dut.io.flushScale.poke(false.B)
    initResp(dut.io.busAResp)
    initResp(dut.io.busBResp)
    initResp(dut.io.busAScaleResp)
    initResp(dut.io.busBScaleResp)
  }

  private def issueA(dut: MatExec, scaleEnable: Boolean): Unit = {
    pokeLoad(dut.io.ldA, scaleEnable)
    dut.io.ldA.valid.poke(true.B)
    while (!dut.io.ldA.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.ldA.valid.poke(false.B)
  }

  private def issueB(dut: MatExec, scaleEnable: Boolean): Unit = {
    pokeLoad(dut.io.ldB, scaleEnable)
    dut.io.ldB.valid.poke(true.B)
    while (!dut.io.ldB.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.ldB.valid.poke(false.B)
  }

  private def pokePayloadResp[T <: MatInnerTileChannelReadResp](resp: Vec[T]): Unit = {
    resp.foreach { r =>
      r.valid.poke(true.B)
      r.regId.poke(0.U)
      if (r.position.getWidth > 0) {
        r.position.poke(0.U)
      }
      r.dataType.poke(NeoMatDataType.bf16)
      r.wideK.poke(false.B)
      r.zeroPad.hiValid.poke(true.B)
      r.zeroPad.wiValidMask.poke("b11".U)
      r.last.poke(true.B)
      r.data.foreach(_.poke(0.U))
    }
  }

  private def driveARespToTileAck(dut: MatExec): Unit = {
    pokePayloadResp(dut.io.busAResp)
    dut.clock.step()
    initResp(dut.io.busAResp)
    dut.clock.step()
  }

  private def driveBRespToTileAck(dut: MatExec): Unit = {
    pokePayloadResp(dut.io.busBResp)
    dut.clock.step()
    initResp(dut.io.busBResp)
    dut.clock.step()
  }

  private def driveScaleResp[T <: MatInnerTileChannelReadResp](
    req: DecoupledIO[MatInnerTileReadReq],
    resp: Vec[T],
    clock: Clock
  ): Unit = {
    req.ready.poke(true.B)
    var waitCycles = 0
    while (!req.valid.peek().litToBoolean) {
      clock.step()
      waitCycles += 1
      assert(waitCycles < 40, "timed out waiting for static scale request")
    }
    val pos = req.bits.position.peek().litValue
    clock.step()
    req.ready.poke(false.B)
    for (c <- 0 until params.busChannel) {
      resp(c).valid.poke(true.B)
      resp(c).position.poke(pos.U)
      resp(c).last.poke(false.B)
      resp(c).data.foreach(_.poke(0x7f.U))
    }
    clock.step()
    resp.foreach(_.valid.poke(false.B))
    req.ready.poke(true.B)
  }

  private def waitForAck(signal: Bool, clock: Clock): Unit = {
    var seen = false
    var cycles = 0
    while (!seen && cycles < 20) {
      seen = signal.peek().litToBoolean
      if (!seen) {
        clock.step()
      }
      cycles += 1
    }
    assert(seen, "timed out waiting for MatExec load ack")
  }

  behavior of "MatExec scale ack merge"

  it should "ack A loads on payload ack only when scale is disabled" in {
    simulate(new MatExec(params)) { dut =>
      initIO(dut)
      issueA(dut, scaleEnable = false)

      driveARespToTileAck(dut)
      dut.io.ldAAck.expect(true.B)
      dut.clock.step()
      dut.io.ldAAck.expect(false.B)
    }
  }

  it should "hold A ack until scale ack when payload ack arrives first" in {
    simulate(new MatExec(params)) { dut =>
      initIO(dut)
      issueA(dut, scaleEnable = true)

      driveARespToTileAck(dut)
      dut.io.ldAAck.expect(false.B)
      driveScaleResp(dut.io.busAScaleReq, dut.io.busAScaleResp, dut.clock)
      waitForAck(dut.io.ldAAck, dut.clock)
      dut.io.ldAAck.expect(true.B)
      dut.clock.step()
      dut.io.ldAAck.expect(false.B)
    }
  }

  it should "drop stale A scale ack state across flush" in {
    simulate(new MatExec(params)) { dut =>
      initIO(dut)
      issueA(dut, scaleEnable = true)
      driveScaleResp(dut.io.busAScaleReq, dut.io.busAScaleResp, dut.clock)

      dut.io.flushScale.poke(true.B)
      dut.clock.step()
      dut.io.flushScale.poke(false.B)
      dut.io.busAScaleReq.ready.poke(false.B)
      driveARespToTileAck(dut)
      dut.io.ldAAck.expect(false.B)

      issueA(dut, scaleEnable = true)
      driveARespToTileAck(dut)
      dut.io.ldAAck.expect(false.B)

      driveScaleResp(dut.io.busAScaleReq, dut.io.busAScaleResp, dut.clock)
      waitForAck(dut.io.ldAAck, dut.clock)
      dut.io.ldAAck.expect(true.B)
    }
  }

  it should "drop stale B scale ack state across flush" in {
    simulate(new MatExec(params)) { dut =>
      initIO(dut)
      issueB(dut, scaleEnable = true)
      driveScaleResp(dut.io.busBScaleReq, dut.io.busBScaleResp, dut.clock)

      dut.io.flushScale.poke(true.B)
      dut.clock.step()
      dut.io.flushScale.poke(false.B)
      dut.io.busBScaleReq.ready.poke(false.B)
      driveBRespToTileAck(dut)
      dut.io.ldBAck.expect(false.B)

      issueB(dut, scaleEnable = true)
      driveBRespToTileAck(dut)
      dut.io.ldBAck.expect(false.B)

      driveScaleResp(dut.io.busBScaleReq, dut.io.busBScaleResp, dut.clock)
      waitForAck(dut.io.ldBAck, dut.clock)
      dut.io.ldBAck.expect(true.B)
    }
  }

  it should "block new A loads until stale payload ack drains after flush" in {
    simulate(new MatExec(params)) { dut =>
      initIO(dut)
      issueA(dut, scaleEnable = true)

      dut.io.flushScale.poke(true.B)
      dut.clock.step()
      dut.io.flushScale.poke(false.B)
      dut.io.ldA.valid.poke(true.B)
      pokeLoad(dut.io.ldA, scaleEnable = true)
      dut.io.ldA.ready.expect(false.B)

      driveARespToTileAck(dut)
      dut.io.ldAAck.expect(false.B)

      while (!dut.io.ldA.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.ldA.valid.poke(false.B)

      driveScaleResp(dut.io.busAScaleReq, dut.io.busAScaleResp, dut.clock)
      dut.io.ldAAck.expect(false.B)
      driveARespToTileAck(dut)
      dut.io.ldAAck.expect(true.B)
    }
  }

  it should "block new B loads until stale payload ack drains after flush" in {
    simulate(new MatExec(params)) { dut =>
      initIO(dut)
      issueB(dut, scaleEnable = true)

      dut.io.flushScale.poke(true.B)
      dut.clock.step()
      dut.io.flushScale.poke(false.B)
      dut.io.ldB.valid.poke(true.B)
      pokeLoad(dut.io.ldB, scaleEnable = true)
      dut.io.ldB.ready.expect(false.B)

      driveBRespToTileAck(dut)
      dut.io.ldBAck.expect(false.B)

      while (!dut.io.ldB.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.ldB.valid.poke(false.B)

      driveScaleResp(dut.io.busBScaleReq, dut.io.busBScaleResp, dut.clock)
      dut.io.ldBAck.expect(false.B)
      driveBRespToTileAck(dut)
      dut.io.ldBAck.expect(true.B)
    }
  }

  it should "hold B ack until payload ack when scale ack arrives first" in {
    simulate(new MatExec(params)) { dut =>
      initIO(dut)
      issueB(dut, scaleEnable = true)

      driveScaleResp(dut.io.busBScaleReq, dut.io.busBScaleResp, dut.clock)
      dut.io.ldBAck.expect(false.B)
      driveBRespToTileAck(dut)
      dut.io.ldBAck.expect(true.B)
      dut.clock.step()
      dut.io.ldBAck.expect(false.B)
    }
  }
}
