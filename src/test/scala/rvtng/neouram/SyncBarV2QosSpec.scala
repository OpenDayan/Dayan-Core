package rvtng.neouram

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class SyncBarV2QosSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val Params = URAMChannelParms(
    portCount = 1,
    portBytes = 32,
    readable = false,
    writeable = true
  )

  behavior of "SyncBarV2 QoS thresholds"

  private def driveRequest(dut: SyncBarV2, valid: Boolean, id: Int): Unit = {
    dut.io.reqIn.valid.poke(valid.B)
    dut.io.reqIn.bits.id.poke(id.U)
    dut.io.reqIn.bits.port(0).valid.poke(valid.B)
    dut.io.reqIn.bits.port(0).bits.address.poke((id * Params.portBytes).U)
    dut.io.reqIn.bits.port(0).bits.byteEnable.poke(((BigInt(1) << Params.portBytes) - 1).U)
    dut.io.reqIn.bits.port(0).bits.data.get.poke(id.U)
  }

  private def waitForThresholds(dut: SyncBarV2, expected: Int): Unit = {
    var cycles = 0
    while (dut.io.reqOutQosThresholds(0)(0).peek().litValue != expected) {
      assert(cycles < 10, s"QoS thresholds did not reach ${expected.toBinaryString}")
      dut.clock.step()
      cycles += 1
    }
  }

  it should "track post-fire queue occupancy from registers" in {
    simulate(new SyncBarV2(Params, srcId = 0, srcIdWidth = 1)) { dut =>
      driveRequest(dut, valid = false, id = 0)
      dut.io.reqOut(0)(0).ready.poke(false.B)
      dut.io.respIn(0)(0).valid.poke(false.B)
      dut.io.respIn(0)(0).bits.data.poke(0.U)
      dut.io.respIn(0)(0).bits.src.poke(0.U)
      dut.io.respOut.ready.poke(true.B)

      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      dut.io.reqOutQosThresholds(0)(0).expect(0.U)

      Seq(1, 3, 7, 7).zipWithIndex.foreach { case (expected, index) =>
        driveRequest(dut, valid = true, id = index + 1)
        while (!dut.io.reqIn.ready.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.clock.step()
        driveRequest(dut, valid = false, id = 0)
        waitForThresholds(dut, expected)
      }

      dut.io.reqOut(0)(0).ready.poke(true.B)
      Seq(7, 3, 1, 0).foreach { expected =>
        dut.io.reqOut(0)(0).valid.expect(true.B)
        dut.clock.step()
        dut.io.reqOutQosThresholds(0)(0).expect(expected.U)
      }
      dut.io.reqOut(0)(0).valid.expect(false.B)
    }
  }
}
