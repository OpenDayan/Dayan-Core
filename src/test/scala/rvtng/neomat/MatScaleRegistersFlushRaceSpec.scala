package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatScaleRegistersFlushRaceSpec extends AnyFlatSpec with ChiselSim {
  private val params = MatParams(
    addrWidth = 12,
    MNKWidth = 8,
    sM = 1,
    sN = 1,
    sK = 1,
    cM = 5,
    cN = 1,
    cK = 1,
    busChannel = 2,
    channelWidth = 8
  )
  private val lanes = 4
  private val fullMask = (BigInt(1) << params.cM) - 1

  private def initIO(dut: MatScaleRegisters): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdIn.bits.regId.poke(0.U)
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
    dut.io.busReq.ready.poke(false.B)
    dut.io.busResp.foreach { resp =>
      resp.valid.poke(false.B)
      resp.regId.poke(0.U)
      resp.position.poke(0.U)
      resp.data.foreach(_.poke(0.U))
    }
    dut.io.re.poke(false.B)
    dut.io.regId.poke(0.U)
    dut.io.flush.poke(false.B)
  }

  private def issueCmd(
    dut: MatScaleRegisters,
    regId: Int,
    scaleAddr: Int,
    scaleStride: Int
  ): Unit = {
    dut.io.cmdIn.bits.regId.poke(regId.U)
    dut.io.cmdIn.bits.addr.poke(0.U)
    dut.io.cmdIn.bits.stride.poke(0.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
    dut.io.cmdIn.bits.zeroPad.wiValidMask.poke(fullMask.U)
    dut.io.cmdIn.bits.scale.enable.poke(true.B)
    dut.io.cmdIn.bits.scale.addr.poke(scaleAddr.U)
    dut.io.cmdIn.bits.scale.stride.poke(scaleStride.U)
    dut.io.cmdIn.bits.scale.zeroPad.hiValid.poke(true.B)
    dut.io.cmdIn.bits.scale.zeroPad.wiValidMask.poke(fullMask.U)
    dut.io.cmdIn.valid.poke(true.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  behavior of "MatScaleRegisters flush/cache race"

  it should "force a new scale beat read when an old response returns after flush" in {
    if (sys.env.get("RVTNG_RUN_KNOWN_FAILING_SCALE_CACHE_RACE").isEmpty) {
      cancel("set RVTNG_RUN_KNOWN_FAILING_SCALE_CACHE_RACE=1 to run this known failing repro")
    }

    simulate(new MatScaleRegisters(params, log2CountXTile = 2, lanes = lanes)) { dut =>
      initIO(dut)
      dut.io.busReq.ready.poke(true.B)

      issueCmd(dut, regId = 0, scaleAddr = 0x03, scaleStride = 8)
      dut.io.busReq.bits.position.expect(0.U)
      dut.io.busReq.bits.portMask.expect("b11".U)
      dut.clock.step()
      dut.io.busReq.bits.position.expect(1.U)
      dut.io.busReq.bits.portMask.expect("b11".U)
      dut.io.busReq.bits.last.expect(true.B)
      dut.clock.step()
      dut.io.busReq.valid.expect(false.B)

      dut.io.flush.poke(true.B)
      dut.clock.step()
      dut.io.flush.poke(false.B)

      for (pos <- 0 until 2) {
        for (c <- 0 until params.busChannel) {
          dut.io.busResp(c).valid.poke(true.B)
          dut.io.busResp(c).regId.poke(0.U)
          dut.io.busResp(c).position.poke(pos.U)
          for (i <- 0 until params.channelWidth) {
            dut.io.busResp(c).data(i).poke((pos * 0x40 + c * 0x20 + i).U)
          }
        }
        dut.clock.step()
        dut.io.busResp.foreach(_.valid.poke(false.B))
      }

      issueCmd(dut, regId = 1, scaleAddr = 0x04, scaleStride = 8)
      dut.io.localAck.expect(false.B)
      dut.io.busReq.valid.expect(true.B)
      dut.io.busReq.bits.portMask.expect("b11".U)
    }
  }
}
