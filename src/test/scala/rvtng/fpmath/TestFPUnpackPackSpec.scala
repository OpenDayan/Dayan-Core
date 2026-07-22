package rvtng.fpmath

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

class TestFPUnpackPackSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "TestFPUnpackPack"

  it should "round-trip normal FP32 values" in {
    val rng = new Random(4)
    simulate(new TestFPUnpackPack) { dut =>
      val directed = Seq(
        BigInt("3f800000", 16),
        BigInt("bf800000", 16),
        BigInt("3f000000", 16),
        BigInt("bf000000", 16)
      )
      val randomNormals = Seq.fill(200) {
        val sign = rng.nextInt(2) << 31
        val exp = (rng.nextInt(254) + 1) << 23
        val frac = rng.nextInt(1 << 23)
        BigInt((sign | exp | frac) & 0xffffffffL)
      }

      (directed ++ randomNormals).foreach { bits =>
        dut.fpIn.poke(bits.U)
        dut.fpOut.expect(bits.U)
      }
    }
  }

  it should "round-trip BF16-aligned subnormal FP32 values" in {
    simulate(new TestFPUnpackPack) { dut =>
      val directed = Seq(
        BigInt("00010000", 16),
        BigInt("00020000", 16),
        BigInt("00100000", 16),
        BigInt("001f0000", 16),
        BigInt("00200000", 16),
        BigInt("00400000", 16),
        BigInt("007f0000", 16),
        BigInt("80010000", 16),
        BigInt("80100000", 16),
        BigInt("807f0000", 16)
      )

      directed.foreach { bits =>
        dut.fpIn.poke(bits.U)
        dut.fpOut.expect(bits.U)
      }
    }
  }
}
