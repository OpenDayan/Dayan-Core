package rvtng.neovec.cvt

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class CvtSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "shared FP32/BF16 conversion"

  it should "preserve NaN sign and high payload bits while forcing quiet" in {
    simulate(new CvtFP32_BF16) { dut =>
      dut.io.mode.poke(0.U)
      dut.io.func.poke(0.U)

      Seq(
        BigInt("7f812345", 16) -> BigInt("7fc1", 16),
        BigInt("ff812345", 16) -> BigInt("ffc1", 16),
        BigInt("ffc54321", 16) -> BigInt("ffc5", 16),
        BigInt("3f808000", 16) -> BigInt("3f80", 16)
      ).foreach { case (input, expected) =>
        dut.io.in.poke(input.U)
        dut.io.out.expect(expected.U)
      }
    }
  }
}
