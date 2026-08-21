package rvtng.fpmath.vec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecMulUnitSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "MulUnit"

  private def floatBits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  it should "return FP32 products at the shared multiplier latency" in {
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

      for (_ <- 2 until PipelinedMulUnit.latency) {
        dut.clock.step()
        dut.outValid.expect(false.B)
      }
      dut.clock.step()
      dut.outValid.expect(true.B)
      dut.c.expect(floatBits(-3.375f).U)
    }
  }

  it should "share the four-stage datapath with unsigned and signed 24-bit products" in {
    simulate(new PipelinedMulUnit) { dut =>
      dut.inValid.poke(false.B)
      dut.mode.poke(PipelinedMulUnit.UInt24)
      dut.rm.poke(0.U)
      dut.a.poke(0.U)
      dut.b.poke(0.U)
      dut.stall.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      def issue(mode: UInt, a: BigInt, b: BigInt, expected: BigInt): Unit = {
        dut.mode.poke(mode)
        dut.a.poke(a.U)
        dut.b.poke(b.U)
        dut.inValid.poke(true.B)
        dut.clock.step()
        dut.inValid.poke(false.B)
        dut.outValid.expect(false.B)
        for (_ <- 2 until PipelinedMulUnit.latency) {
          dut.clock.step()
          dut.outValid.expect(false.B)
        }
        dut.clock.step()
        dut.outValid.expect(true.B)
        dut.result.expect((expected & 0xffffffffL).U)
        dut.clock.step()
        dut.outValid.expect(false.B)
      }

      issue(PipelinedMulUnit.UInt24, BigInt("00ffffff", 16), 2, BigInt("01fffffe", 16))
      issue(PipelinedMulUnit.SInt24, BigInt("00fffffd", 16), 7, -21)
    }
  }
}
