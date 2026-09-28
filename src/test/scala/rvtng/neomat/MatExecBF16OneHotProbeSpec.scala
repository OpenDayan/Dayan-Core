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

  private def shape(cM: Int, cN: Int): MatParams = MatParams(
    tcsr = MatTcsrParams(),
    sM = 2,
    sN = 2,
    sK = 16,
    cM = cM,
    cN = cN)
  private val params = shape(cM = 8, cN = 8)
  private val params4x8 = shape(cM = 4, cN = 8)
  private lazy val compiled = compileCached(
    cacheKey = "neomat-mat-exec-bf16-one-hot",
    module = new MatExecBF16OneHotProbe(params)
  )
  private lazy val compiled4x8 = compileCached(
    cacheKey = "neomat-mat-exec-bf16-one-hot-4x8-native-v1",
    module = new MatExecBF16OneHotProbe(params4x8)
  )

  private def runOneHotCase(
      dut: MatExecBF16OneHotProbe,
      testParams: MatParams,
      rawValues: Seq[Int]
  ): Unit = {
    val targetRow = math.min(3, testParams.cM - 1)
    val targetCol = testParams.cN - 1
    rawValues.foreach { raw =>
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
      assert(cycles < 200,
        s"MatExecBF16OneHotProbe did not finish for raw 0x${raw.toHexString}")

      for (m <- 0 until testParams.cM; n <- 0 until testParams.cN) {
        val expected =
          if (m == targetRow && n == targetCol) BigInt(raw) << 16 else BigInt(0)
        val observed = dut.io.out(m)(n).peek().litValue
        assert(observed == expected,
          f"raw=0x$raw%04x m=$m n=$n observed=0x$observed%08x expected=0x$expected%08x " +
            s"targetExp=${dut.io.targetExp.peek().litValue} targetFrac=${dut.io.targetFrac.peek().litValue}")
      }
      dut.io.start.poke(false.B)
      dut.clock.step()
    }
  }

  it should "preserve BF16 values and true zeroes through one-hot identity multiplies" in {
    val cases = Seq(
      0x3f80,
      0x0001, 0x0010, 0x001f, 0x0020, 0x0040,
      0x007f, 0x0080, 0x0100, 0x7dff
    )

    NeomatSramTestUtils.resetSramProtoDefinitions()
    compiled.run("bf16-one-hot") { dut =>
      runOneHotCase(dut, params, cases)
    }
  }

  it should "preserve the second A2 transaction in the 4x8 shape" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    compiled4x8.run("bf16-one-hot-4x8") { dut =>
      runOneHotCase(dut, params4x8, Seq(0x3f80, 0x0040))
    }
  }
}
