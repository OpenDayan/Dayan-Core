/*
 * NeoMat Chisel test metadata
 * Tier: Regression
 * Covers: BF16 one-hot MatExec datapath behavior and zero preservation outside the active dot product.
 * Notes: Keep as a compact numeric guard; do not grow into broad GEMM correctness coverage.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatExecBF16OneHotProbeSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "MatExecBF16OneHotProbe"

  private val params = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 2,
    sK = 16,
    cM = 8,
    cN = 8,
    cK = 32
  )

  it should "produce true zeroes outside the BF16 one-hot dot product" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatExecBF16OneHotProbe(params)) { dut =>
      dut.io.start.poke(false.B)
      dut.io.regC.poke(0.U)
      dut.io.aValue.poke("h3f80".U)
      dut.io.bValue.poke("h3f80".U)
      dut.clock.step(2)

      dut.io.start.poke(true.B)
      var cycles = 0
      while (!dut.io.done.peek().litToBoolean && cycles < 200) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 200, "MatExecBF16OneHotProbe did not finish")

      for (m <- 0 until params.cM; n <- 0 until params.cN) {
        val expected = if (m == 3 && n == 7) BigInt("3f800000", 16) else BigInt(0)
        dut.io.out(m)(n).expect(expected.U(32.W))
      }
    }
  }

  it should "preserve BF16 bit values through a one-hot identity multiply" in {
    val cases = Seq(0x0001, 0x0010, 0x001f, 0x0020, 0x0040, 0x007f, 0x0080, 0x0100, 0x7dff)

    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatExecBF16OneHotProbe(params)) { dut =>
      cases.foreach { raw =>
        dut.io.start.poke(false.B)
        dut.io.regC.poke(0.U)
        dut.io.aValue.poke("h3f80".U)
        dut.io.bValue.poke(raw.U)
        dut.clock.step(2)

        dut.io.start.poke(true.B)
        var cycles = 0
        while (!dut.io.done.peek().litToBoolean && cycles < 200) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 200, s"MatExecBF16OneHotProbe did not finish for raw 0x${raw.toHexString}")

        for (m <- 0 until params.cM; n <- 0 until params.cN) {
          val expected = if (m == 3 && n == 7) BigInt(raw) << 16 else BigInt(0)
          val observed = dut.io.out(m)(n).peek().litValue
          assert(observed == expected,
            f"raw=0x$raw%04x m=$m n=$n observed=0x$observed%08x expected=0x$expected%08x " +
              s"targetExp=${dut.io.targetExp.peek().litValue} targetFrac=${dut.io.targetFrac.peek().litValue}")
        }
        dut.io.start.poke(false.B)
        dut.clock.step()
      }
    }
  }
}
