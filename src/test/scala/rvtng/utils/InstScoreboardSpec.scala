package rvtng.utils

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

class InstScoreboardSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "InstScoreboard"

  it should "keep stall low for legal traffic and reuse a same-cycle commit credit" in {
    simulate(new InstScoreboard(maxOnTheFlyInst = 2)) { dut =>
      dut.io.instReq.valid.poke(false.B)
      dut.io.instReq.bits.instWord.poke(0.U)
      dut.io.instReq.bits.rs1Data.poke(0.U)
      dut.io.instReq.bits.rs2Data.poke(0.U)
      dut.io.instReq.bits.rdData.poke(0.U)
      dut.io.instResp.ready.poke(true.B)
      dut.io.sbComp.ready.poke(true.B)
      dut.io.instIssue.poke(false.B)
      dut.io.instCommit.poke(false.B)
      dut.clock.step(2)

      dut.io.instStall.expect(false.B)

      dut.io.instIssue.poke(true.B)
      dut.clock.step()
      dut.io.instIssue.poke(false.B)
      dut.io.instStall.expect(false.B)

      dut.io.instIssue.poke(true.B)
      dut.clock.step()
      dut.io.instCommit.poke(true.B)
      dut.io.instStall.expect(false.B)
      dut.clock.step()
      dut.io.instIssue.poke(false.B)
      dut.io.instStall.expect(false.B)
      dut.clock.step()
      dut.io.instCommit.poke(false.B)
      dut.io.instStall.expect(false.B)
    }
  }
}
