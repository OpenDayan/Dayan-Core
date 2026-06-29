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
    dut.io.calc.bits.releaseA.poke(false.B)
    dut.io.calc.bits.releaseB.poke(false.B)
    dut.io.calc.bits.clear.poke(true.B)
    dut.io.calc.bits.writeback.poke(false.B)

    dut.io.result.ready.poke(true.B)
    dut.io.busAReq.ready.poke(true.B)
    dut.io.busBReq.ready.poke(true.B)
    dut.io.busAScaleReq.ready.poke(true.B)
    dut.io.busBScaleReq.ready.poke(true.B)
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
      dut.clock.step()
      dut.io.busAScaleAck.poke(true.B)
      dut.io.ldAAck.expect(true.B)
      dut.clock.step()
      dut.io.busAScaleAck.poke(false.B)
      dut.io.ldAAck.expect(false.B)
    }
  }

  it should "hold B ack until payload ack when scale ack arrives first" in {
    simulate(new MatExec(params)) { dut =>
      initIO(dut)
      issueB(dut, scaleEnable = true)

      dut.io.busBScaleAck.poke(true.B)
      dut.io.ldBAck.expect(false.B)
      dut.clock.step()
      dut.io.busBScaleAck.poke(false.B)
      driveBRespToTileAck(dut)
      dut.io.ldBAck.expect(true.B)
      dut.clock.step()
      dut.io.ldBAck.expect(false.B)
    }
  }
}
