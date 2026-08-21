package rvtng.fpmath.vec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecMulUnitSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "MulUnit"

  private def floatBits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  it should "return FP32 products after four cycles" in {
    simulate(new MulUnit) { dut =>
      dut.inValid.poke(false.B)
      dut.inOp.poke(0.U)
      dut.a.poke(0.U)
      dut.b.poke(0.U)
      dut.stall.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      dut.a.poke(floatBits(1.5f).U)
      dut.b.poke(floatBits(-2.25f).U)
      dut.inValid.poke(true.B)
      dut.clock.step()
      dut.inValid.poke(false.B)
      dut.outValid.expect(false.B)

      for (_ <- 2 until 4) {
        dut.clock.step()
        dut.outValid.expect(false.B)
      }
      dut.clock.step()
      dut.outValid.expect(true.B)
      dut.c.expect(floatBits(-3.375f).U)
    }
  }
}
