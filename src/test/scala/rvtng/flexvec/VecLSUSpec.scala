package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecLSUSpec extends AnyFlatSpec with ChiselSim {
  behavior of "VecLSU"

  private val params = VecParams(
    maxInstCount = 16,
    maxInflightBlock = 2,
    maxThreadCount = 4,
    maxVecSubCore = 4,
    laneWidth = 16,
    subRegLaneWidth = 16,
    vecWriteQueueTrackDepth = 4
  )

  private def clearInputs(dut: VecLSU): Unit = {
    dut.io.cmd.valid.poke(false.B)
    dut.io.cmd.bits.poke(0.U.asTypeOf(new VecLSUCmd(params)))
    for (i <- 0 until 4) {
      dut.io.rfReadResp(i).valid.poke(false.B)
      dut.io.rfReadResp(i).bits.poke(0.U.asTypeOf(new VecSubCoreReadResp(params)))
    }
    dut.io.rfWrite.ready.poke(false.B)
    dut.io.uramReq.ready.poke(false.B)
    dut.io.uramResp.valid.poke(false.B)
    dut.io.uramResp.bits.poke(0.U.asTypeOf(new VecLSUUramResp(params)))
    dut.io.sparseReq.ready.poke(false.B)
    dut.io.sparseResp.valid.poke(false.B)
    dut.io.sparseResp.bits.poke(0.U.asTypeOf(new VecLSUSparseResp(params)))
  }

  private def issueCmd(dut: VecLSU, cmd: VecLSUCmd => Unit): Unit = {
    dut.io.cmd.valid.poke(true.B)
    dut.io.cmd.bits.poke(0.U.asTypeOf(new VecLSUCmd(params)))
    cmd(dut.io.cmd.bits)
    dut.io.cmd.ready.expect(true.B)
    dut.clock.step()
    dut.io.cmd.valid.poke(false.B)
  }

  it should "issue a fixed-address URAM load and commit after RF writeback" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)

      issueCmd(dut, cmd => {
        cmd.threadId.poke(2.U)
        cmd.variableId.poke(1.U)
        cmd.subCore.poke(3.U)
        cmd.writeAddr.poke(11.U)
        cmd.baseAddr.poke(0x1234.U)
        cmd.mask.poke("hffff".U)
        cmd.writesVec.poke(true.B)
      })

      dut.io.uramReq.valid.expect(true.B)
      dut.io.uramReq.bits.id.expect(((2 << 2) | 1).U)
      dut.io.uramReq.bits.isWrite.expect(false.B)
      dut.io.uramReq.bits.address.expect(0x1234.U)
      dut.io.uramReq.bits.mask.expect("hffff".U)
      dut.io.uramReq.ready.poke(true.B)
      dut.clock.step()
      dut.io.uramReq.ready.poke(false.B)

      dut.io.uramResp.valid.poke(true.B)
      dut.io.uramResp.bits.id.poke(((2 << 2) | 1).U)
      for (lane <- 0 until params.subRegLaneWidth) {
        dut.io.uramResp.bits.data(lane).poke((lane + 100).U)
      }
      dut.io.rfWrite.ready.poke(false.B)
      dut.io.uramResp.ready.expect(false.B)
      dut.io.issueResp.valid.expect(false.B)

      dut.io.rfWrite.ready.poke(true.B)
      dut.io.rfWrite.valid.expect(true.B)
      dut.io.rfWrite.bits.subCore.expect(3.U)
      dut.io.rfWrite.bits.write.addr.expect(11.U)
      dut.io.rfWrite.bits.write.data(7).expect(107.U)
      dut.io.issueResp.valid.expect(true.B)
      dut.io.issueResp.bits.threadId.expect(2.U)
      dut.io.issueResp.bits.variableId.expect(1.U)
    }
  }

  it should "hold a store until SubCore data arrives" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)

      issueCmd(dut, cmd => {
        cmd.threadId.poke(1.U)
        cmd.variableId.poke(2.U)
        cmd.baseAddr.poke(0x80.U)
        cmd.mask.poke("h00ff".U)
        cmd.needsData.poke(true.B)
      })

      dut.io.uramReq.valid.expect(false.B)
      dut.io.rfReadResp(0).valid.poke(true.B)
      dut.io.rfReadResp(0).bits.hasData.poke(true.B)
      for (lane <- 0 until params.subRegLaneWidth) {
        dut.io.rfReadResp(0).bits.data(lane).poke((lane + 1).U)
      }
      dut.io.rfReadResp(0).ready.expect(true.B)
      dut.clock.step()
      dut.io.rfReadResp(0).valid.poke(false.B)

      dut.io.uramReq.valid.expect(true.B)
      dut.io.uramReq.bits.isWrite.expect(true.B)
      dut.io.uramReq.bits.mask.expect("h00ff".U)
      dut.io.uramReq.bits.data(5).expect(6.U)
      dut.io.uramReq.ready.poke(true.B)
      dut.clock.step()
      dut.io.uramReq.ready.poke(false.B)

      dut.io.uramResp.valid.poke(true.B)
      dut.io.uramResp.bits.id.poke(((1 << 2) | 2).U)
      dut.io.issueResp.valid.expect(true.B)
      dut.io.issueResp.bits.threadId.expect(1.U)
      dut.io.issueResp.bits.variableId.expect(2.U)
      dut.io.rfWrite.valid.expect(false.B)
    }
  }

  it should "backpressure commands on SubCore data and address credits" in {
    simulate(new VecLSU(params)) { dut =>
      clearInputs(dut)

      for (i <- 0 until 8) {
        issueCmd(dut, cmd => {
          cmd.threadId.poke((i % params.maxThreadCount).U)
          cmd.variableId.poke(0.U)
          cmd.needsData.poke(true.B)
        })
      }
      dut.io.hasDataCredit.expect(false.B)
      dut.io.cmd.valid.poke(true.B)
      dut.io.cmd.bits.poke(0.U.asTypeOf(new VecLSUCmd(params)))
      dut.io.cmd.bits.needsData.poke(true.B)
      dut.io.cmd.ready.expect(false.B)

      clearInputs(dut)
      dut.reset.poke(true.B)
      dut.clock.step()
      dut.reset.poke(false.B)
      clearInputs(dut)

      for (i <- 0 until 4) {
        issueCmd(dut, cmd => {
          cmd.threadId.poke(i.U)
          cmd.variableId.poke(1.U)
          cmd.needsAddr.poke(true.B)
        })
      }
      dut.io.hasAddrCredit.expect(false.B)
      dut.io.cmd.valid.poke(true.B)
      dut.io.cmd.bits.poke(0.U.asTypeOf(new VecLSUCmd(params)))
      dut.io.cmd.bits.needsAddr.poke(true.B)
      dut.io.cmd.ready.expect(false.B)
    }
  }
}
