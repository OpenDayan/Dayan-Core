package rvtng.sfu

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class LUTROMSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "Merged LUT ROM"

  private def floatToFixed(value: Float): BigInt = {
    val scaled = Math.round(value * SFUConfig.FIXED_FRAC_SCALE).toLong
    BigInt(scaled & SFUConfig.FIXED_BIT_MASK)
  }

  private def verifyBank(name: String, tables: Seq[LUTData]): Unit = {
    simulate(new LUTROM(name, tables)) { dut =>
      dut.reset.poke(false.B)

      for {
        (table, tableId) <- tables.zipWithIndex
        (coeff, addr) <- table.coeffs.zipWithIndex
      } {
        dut.io.table.poke(tableId.U)
        dut.io.addr.poke(addr.U)
        dut.io.c0.expect(floatToFixed(coeff.c0).U)
        dut.io.c1.expect(floatToFixed(coeff.c1).U)
        dut.io.c2.expect(floatToFixed(coeff.c2).U)
      }
    }
  }

  it should "preserve every coefficient while merging only equal-depth tables" in {
    verifyBank("test_lut64_common", Seq(
      LUTGenerator.LUT_SIN,
      LUTGenerator.LUT_EXP2,
      LUTGenerator.LUT_RSQRT_LOW,
      LUTGenerator.LUT_RSQRT_HIGH
    ))
    verifyBank("test_lut64_sqrt", Seq(
      LUTGenerator.LUT_SQRT_LOW,
      LUTGenerator.LUT_SQRT_HIGH
    ))
    verifyBank("test_lut128", Seq(
      LUTGenerator.LUT_RCP,
      LUTGenerator.LUT_TANH
    ))
    verifyBank("test_lut512_log2", Seq(LUTGenerator.LUT_LOG2))
  }
}
