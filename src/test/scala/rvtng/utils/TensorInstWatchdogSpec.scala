package rvtng.utils

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

class TensorInstWatchdogSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "TensorInstWatchdog"

  it should "drop and report a request on the cycle after the timeout window" in {
    simulate(new TensorInstWatchdog(timeoutCycles = 3)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.instWord.poke("h12345678deadbeef".U)
      dut.io.in.bits.rs1Data.poke(0.U)
      dut.io.in.bits.rs2Data.poke(0.U)
      dut.io.in.bits.rdData.poke(0.U)
      dut.io.out.ready.poke(false.B)

      for (_ <- 0 until 3) {
        dut.io.in.ready.expect(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.timeout.valid.expect(false.B)
        dut.clock.step()
      }

      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.timeout.valid.expect(true.B)
      dut.io.timeout.info.expect("hdeadbeef".U)
      dut.clock.step()

      dut.io.in.valid.poke(false.B)
      dut.io.in.ready.expect(false.B)
      dut.io.timeout.valid.expect(false.B)
    }
  }

  it should "reset its timeout window when downstream makes progress" in {
    simulate(new TensorInstWatchdog(timeoutCycles = 2)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.poke(0.U.asTypeOf(dut.io.in.bits))
      dut.io.out.ready.poke(false.B)

      dut.clock.step()
      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(true.B)
      dut.clock.step()

      dut.io.out.ready.poke(false.B)
      for (_ <- 0 until 2) {
        dut.io.in.ready.expect(false.B)
        dut.io.timeout.valid.expect(false.B)
        dut.clock.step()
      }

      dut.io.in.ready.expect(true.B)
      dut.io.timeout.valid.expect(true.B)
    }
  }
}
