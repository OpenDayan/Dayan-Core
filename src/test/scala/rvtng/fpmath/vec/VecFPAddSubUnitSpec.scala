package rvtng.fpmath.vec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecFPAddSubUnitSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "FPAddSubUnit"

  private def floatBits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  it should "accept consecutive operations at its declared pipeline latency" in {
    simulate(new FPAddSubUnit) { dut =>
      dut.stall.poke(false.B)
      dut.inValid.poke(false.B)
      dut.inOp.poke(0.U)
      dut.a.poke(0.U)
      dut.b.poke(0.U)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      dut.a.poke(floatBits(1.5f).U)
      dut.b.poke(floatBits(2.25f).U)
      dut.inOp.poke(0.U)
      dut.inValid.poke(true.B)
      dut.clock.step()
      dut.outValid.expect(false.B)

      dut.inOp.poke(1.U)
      dut.clock.step()
      dut.outValid.expect(false.B)

      dut.inValid.poke(false.B)
      for (cycle <- 2 until FPAddSubUnit.latency) {
        dut.clock.step()
        if (cycle < FPAddSubUnit.latency - 1) {
          dut.outValid.expect(false.B)
        }
      }
      dut.outValid.expect(true.B)
      dut.c.expect(floatBits(3.75f).U)

      dut.clock.step()
      dut.outValid.expect(true.B)
      dut.c.expect(floatBits(-0.75f).U)

      dut.clock.step()
      dut.outValid.expect(false.B)
    }
  }
}
