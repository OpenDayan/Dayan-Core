/*
 * NeoMat Chisel test metadata
 * Tier: Regression
 * Covers: GEMM post-process cohort slot, boundary, and active-mask metadata.
 */
package rvtng.neomat

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MatPostProcessTaskGenCohortSpec
    extends AnyFlatSpec
    with rvtng.IsolatedChiselSim
    with Matchers {
  private val params = MatParams(
    addrWidth = 20,
    MNKWidth = 8,
    sM = 2,
    sN = 2,
    sK = 2,
    cM = 4,
    cN = 8,
    cK = 32
  )

  private def issue(
    dut: MatPostProcessTaskGen,
    mTile: Int,
    nTile: Int
  ): Unit = {
    dut.io.cmdOut.ready.poke(true.B)
    dut.io.cmdIn.valid.poke(true.B)
    dut.io.cmdIn.bits.addr.poke("h1000".U)
    dut.io.cmdIn.bits.stride.poke("h40".U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.mTile.poke(mTile.U)
    dut.io.cmdIn.bits.nTile.poke(nTile.U)
    dut.io.cmdIn.bits.repeat.poke(0.U)
    dut.io.cmdIn.bits.accumulate.poke(false.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  behavior of "MatPostProcessTaskGen cohort metadata"

  it should "label a full resident tile as slots C0 through C3" in {
    simulate(new MatPostProcessTaskGen(params)) { dut =>
      issue(dut, mTile = 1, nTile = 1)
      for (slot <- 0 until params.countCTile) {
        dut.io.cmdOut.valid.expect(true.B)
        dut.io.cmdOut.bits.slotInCohort.expect(slot.U)
        dut.io.cmdOut.bits.activeMask.expect("b1111".U)
        dut.io.cmdOut.bits.cohortLast.expect((slot == 3).B)
        dut.clock.step()
      }
    }
  }

  it should "mark a one-slot tail as a complete sparse cohort" in {
    simulate(new MatPostProcessTaskGen(params)) { dut =>
      issue(dut, mTile = 0, nTile = 0)
      dut.io.cmdOut.valid.expect(true.B)
      dut.io.cmdOut.bits.slotInCohort.expect(0.U)
      dut.io.cmdOut.bits.activeMask.expect("b0001".U)
      dut.io.cmdOut.bits.cohortLast.expect(true.B)
    }
  }
}
