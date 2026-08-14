package rvtng.neovec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecCtrlBroadcastSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecCtrl broadcast decode"

  private val params = VecParams()

  private def initialize(dut: VecCtrl): Unit = {
    dut.io.instReq.valid.poke(false.B)
    dut.io.instReq.bits.poke(0.U.asTypeOf(new rvtng.top.TensorInst))
    dut.io.csrIf.ctrl.poke(0.U.asTypeOf(new VecCSRStorage))
    dut.io.csrIf.ctrl.Dim0.poke(15.U)
    dut.io.csrIf.uramRange.lo.poke(2.U)
    dut.io.csrIf.uramRange.hi.poke(7.U)
    dut.io.aluCmd.ready.poke(true.B)
    dut.io.ldaCmd.ready.poke(true.B)
    dut.io.ldbCmd.ready.poke(true.B)
    dut.io.stcCmd.ready.poke(true.B)
    dut.reset.poke(true.B)
    dut.clock.step(2)
    dut.reset.poke(false.B)
  }

  private def issue(dut: VecCtrl, mode: Int, rs1: BigInt): Unit = {
    val hiWord = (BigInt(mode) << 14) | 0x10 // ADD, S32
    dut.io.csrIf.uramRange.lo.poke(2.U)
    dut.io.csrIf.uramRange.hi.poke(7.U)
    dut.io.instReq.bits.instWord.poke((hiWord << 32).U)
    dut.io.instReq.bits.rs1Data.poke(rs1.U)
    dut.io.instReq.bits.rs2Data.poke(0x200.U)
    dut.io.instReq.bits.rdData.poke(0x400.U)
    dut.io.instReq.valid.poke(true.B)
    dut.io.instReq.ready.expect(true.B)
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
    dut.io.csrIf.uramRange.lo.poke(11.U)
    dut.io.csrIf.uramRange.hi.poke(12.U)
  }

  it should "decode 01 and 10 as distinct broadcast modes and preserve the 32-bit rs1 payload" in {
    simulate(new VecCtrl(params)) { dut =>
      initialize(dut)

      val rs1 = BigInt("12345678deadbeef", 16)
      val payload = BigInt("deadbeef", 16)
      assert(dut.io.ldaCmd.bits.req.addr.getWidth == 32)

      Seq(
        (0, false, false),
        (1, true, false),
        (2, true, true),
        (3, false, false)
      ).foreach { case (mode, isBroadcast, isDataBroadcast) =>
        issue(dut, mode, rs1)

        for (beat <- 0 until 2) {
          dut.io.ldaCmd.valid.expect(true.B)
          dut.io.ldaCmd.bits.is_broadcast.expect(isBroadcast.B)
          dut.io.ldaCmd.bits.is_data_broadcast.expect(isDataBroadcast.B)
          dut.io.ldaCmd.bits.req.sz.expect((if (isBroadcast) 4 else params.vecBytes).U)
          dut.io.ldaCmd.bits.uramRange.lo.expect(2.U)
          dut.io.ldaCmd.bits.uramRange.hi.expect(7.U)
          dut.io.ldbCmd.bits.uramRange.lo.expect(2.U)
          dut.io.ldbCmd.bits.uramRange.hi.expect(7.U)
          dut.io.stcCmd.bits.uramRange.lo.expect(2.U)
          dut.io.stcCmd.bits.uramRange.hi.expect(7.U)
          val expectedAddr = payload + (if (isBroadcast) 0 else beat * params.vecBytes)
          dut.io.ldaCmd.bits.req.addr.expect(expectedAddr.U)
          dut.clock.step()
        }
      }
    }
  }
}
