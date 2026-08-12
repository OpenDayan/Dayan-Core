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

  it should "convert one K32 BF16 block to MXFP8" in {
    simulate(new CvtBF16_MXFP8) { dut =>
      dut.io.mode.poke(0.U)
      dut.io.func.poke(0.U)

      val input = Vector.fill(32)(BigInt("3f80", 16))
      dut.io.in.poke(input.zipWithIndex.foldLeft(BigInt(0)) {
        case (packed, (value, index)) => packed | (value << (16 * index))
      }.U)

      val output = dut.io.out.peek().litValue
      for (index <- 0 until 32) {
        assert(((output >> (8 * index)) & 0xff) == 0x78)
      }
      assert(((output >> 256) & 0xff) == 0x77)
    }
  }

  it should "apply MXFP8 rounding and special-value rules" in {
    simulate(new CvtBF16_MXFP8) { dut =>
      dut.io.func.poke(0.U)

      val special = Vector(
        BigInt("43e0", 16), BigInt("c3e0", 16), BigInt("3f80", 16),
        BigInt("7f80", 16), BigInt("7fc1", 16)
      ) ++ Vector.fill(27)(BigInt(0))
      dut.io.in.poke(special.zipWithIndex.foldLeft(BigInt(0)) {
        case (packed, (value, index)) => packed | (value << (16 * index))
      }.U)
      dut.io.mode.poke(0.U)
      val specialOutput = dut.io.out.peek().litValue
      assert((specialOutput & 0xff) == 0x7e)
      assert(((specialOutput >> 8) & 0xff) == 0xfe)
      assert(((specialOutput >> 16) & 0xff) == 0x38)
      assert(((specialOutput >> 24) & 0xff) == 0x7e)
      assert(((specialOutput >> 32) & 0xff) == 0x7f)
      assert(((specialOutput >> 256) & 0xff) == 0x7f)

      val ties = Vector.fill(32)(BigInt("3f88", 16))
      dut.io.in.poke(ties.zipWithIndex.foldLeft(BigInt(0)) {
        case (packed, (value, index)) => packed | (value << (16 * index))
      }.U)
      dut.io.mode.poke(0.U)
      assert((dut.io.out.peek().litValue & 0xff) == 0x78)
      dut.io.mode.poke(4.U)
      assert((dut.io.out.peek().litValue & 0xff) == 0x79)
    }
  }
}
