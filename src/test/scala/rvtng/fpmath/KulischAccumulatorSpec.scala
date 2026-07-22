package rvtng.fpmath

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.fpmath.signedFP._

class KulischAddTwoFP32 extends Module {
  val io = IO(new Bundle {
    val a = Input(UInt(32.W))
    val b = Input(UInt(32.W))
    val out = Output(UInt(32.W))
  })

  val acc = Module(new KulischAccumulator(KulischAccConfig(
    numInputs = 2,
    inExpWidth = 9,
    inSigWidth = 25,
    outExpWidth = 9,
    outSigWidth = 26
  )))

  acc.io.in(0) := SignedFPFrom(9, 25, io.a)
  acc.io.in(1) := SignedFPFrom(9, 25, io.b)
  io.out := FNFromSignedFP(acc.io.out)
}

class KulischAccumulatorSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "KulischAccumulator"

  it should "preserve BF16-aligned small FP32 values when adding zero" in {
    simulate(new KulischAddTwoFP32) { dut =>
      val cases = Seq(
        BigInt("00010000", 16),
        BigInt("00100000", 16),
        BigInt("001f0000", 16),
        BigInt("00200000", 16),
        BigInt("00400000", 16),
        BigInt("007f0000", 16),
        BigInt("30100000", 16),
        BigInt("3f800000", 16)
      )

      cases.foreach { bits =>
        dut.io.a.poke(bits.U)
        dut.io.b.poke(0.U)
        dut.io.out.expect(bits.U, s"zero-add changed 0x${bits.toString(16)}")

        dut.io.a.poke(0.U)
        dut.io.b.poke(bits.U)
        dut.io.out.expect(bits.U, s"commuted zero-add changed 0x${bits.toString(16)}")
      }
    }
  }
}
