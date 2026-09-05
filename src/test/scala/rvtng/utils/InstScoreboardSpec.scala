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

  it should "retain the Produce destination with the issue watermark under backpressure" in {
    simulate(new InstScoreboard(maxOnTheFlyInst = 4)) { dut =>
      dut.io.instReq.valid.poke(false.B)
      dut.io.instReq.bits.instWord.poke(0.U)
      dut.io.instReq.bits.rs1Data.poke(0.U)
      dut.io.instReq.bits.rs2Data.poke(0.U)
      dut.io.instReq.bits.rdData.poke(0.U)
      dut.io.instResp.ready.poke(true.B)
      dut.io.sbComp.ready.poke(false.B)
      dut.io.instIssue.poke(true.B)
      dut.io.instCommit.poke(false.B)
      dut.clock.step(2)
      dut.io.instIssue.poke(false.B)

      for ((address, data) <- Seq(0x001 -> 0x11, 0x021 -> 0x22)) {
        dut.io.instReq.valid.poke(true.B)
        dut.io.instReq.bits.instWord.poke(((address << 13) | 0x0b).U)
        dut.io.instReq.bits.rdData.poke(data.U)
        dut.io.instReq.ready.expect(true.B)
        dut.clock.step()
      }
      dut.io.instReq.valid.poke(false.B)
      dut.io.instIssue.poke(true.B)
      dut.clock.step()
      dut.io.instIssue.poke(false.B)
      dut.io.sbComp.valid.expect(false.B)
      dut.io.instCommit.poke(true.B)
      dut.clock.step(2)
      dut.io.instCommit.poke(false.B)

      for (_ <- 0 until 4) {
        dut.io.sbComp.valid.expect(true.B)
        dut.io.sbComp.bits.entryId.expect(0x11.U)
        dut.io.sbComp.bits.isResource.expect(false.B)
        dut.clock.step()
      }
      dut.io.sbComp.ready.poke(true.B)
      dut.clock.step()
      dut.io.sbComp.valid.expect(true.B)
      dut.io.sbComp.bits.entryId.expect(0x22.U)
      dut.io.sbComp.bits.isResource.expect(true.B)
      dut.clock.step()
      dut.io.sbComp.valid.expect(false.B)
      dut.io.busy.expect(true.B)
      dut.io.instCommit.poke(true.B)
      dut.clock.step()
      dut.io.instCommit.poke(false.B)
      dut.io.busy.expect(false.B)
    }
  }
}
