/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: MatTaskRouteState task ownership, valid instruction routing, ack hold, and ownership release.
 * Notes: Keep this as the small state-machine contract for shared MAT/CONV routing.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatTaskRouteStateSpec extends AnyFlatSpec with ChiselSim {
  behavior of "MatTaskRouteState"

  private def clearInputs(dut: MatTaskRouteState): Unit = {
    dut.io.issueMat.poke(false.B)
    dut.io.issueConv.poke(false.B)
    dut.io.finish.poke(false.B)
    dut.io.instValid.poke(false.B)
    dut.io.instIsConv.poke(false.B)
    dut.io.exeLdAAck.poke(false.B)
    dut.io.exeLdARelease.poke(false.B)
    dut.io.exeLdBAck.poke(false.B)
    dut.io.exeLdBRelease.poke(false.B)
  }

  it should "route idle requests from valid instruction type only" in {
    simulate(new MatTaskRouteState) { dut =>
      clearInputs(dut)
      dut.io.instIsConv.poke(true.B)
      dut.io.routeConv.expect(false.B)

      dut.io.instValid.poke(true.B)
      dut.io.routeConv.expect(true.B)
    }
  }

  it should "keep ack and release ownership after finish until the next task issues" in {
    simulate(new MatTaskRouteState) { dut =>
      clearInputs(dut)

      dut.io.issueConv.poke(true.B)
      dut.io.instValid.poke(true.B)
      dut.io.instIsConv.poke(true.B)
      dut.clock.step()

      clearInputs(dut)
      dut.io.ownerIsConv.expect(true.B)
      dut.io.activeTaskValid.expect(true.B)
      dut.io.routeConv.expect(true.B)

      dut.io.finish.poke(true.B)
      dut.clock.step()

      clearInputs(dut)
      dut.io.ownerIsConv.expect(true.B)
      dut.io.activeTaskValid.expect(false.B)
      dut.io.routeConv.expect(false.B)

      dut.io.exeLdAAck.poke(true.B)
      dut.io.exeLdBRelease.poke(true.B)
      dut.io.convLdAAck.expect(true.B)
      dut.io.convLdBRelease.expect(true.B)
      dut.io.matLdAAck.expect(false.B)
      dut.io.matLdBRelease.expect(false.B)

      dut.io.exeLdAAck.poke(false.B)
      dut.io.exeLdBRelease.poke(false.B)
      dut.io.issueMat.poke(true.B)
      dut.clock.step()

      clearInputs(dut)
      dut.io.ownerIsConv.expect(false.B)
      dut.io.activeTaskValid.expect(true.B)
      dut.io.exeLdARelease.poke(true.B)
      dut.io.matLdARelease.expect(true.B)
      dut.io.convLdARelease.expect(false.B)
    }
  }
}
