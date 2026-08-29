package rvtng.neovec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.TensorInst
import rvtng.utils.{Context, RVTIntPlacer}

class NeoVecDecodeErrorSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoVecTop decode error handling"

  it should "register and discard illegal decode requests" in {
    simulate({
      val dut = new NeoVecTop(VecParams())
      assert(RVTIntPlacer.placed.contains("neovec_decode_error"))
      dut
    }) { dut =>
      dut.io.instReq.valid.poke(false.B)
      dut.io.instReq.bits.poke(0.U.asTypeOf(new TensorInst))
      dut.io.instResp.ready.poke(true.B)
      dut.io.sbComp.ready.poke(true.B)
      dut.io.uramIfs.foreach { port =>
        port.a.ready.poke(true.B)
        port.d.valid.poke(false.B)
        if (port.d.bits.id.getWidth > 0) {
          port.d.bits.id.poke(0.U)
        }
        port.d.bits.data.foreach(_.foreach(_.poke(0.U)))
      }
      dut.clock.step()

      val illegalInstruction = BigInt("12345678deadbeef", 16)
      dut.io.instReq.valid.poke(true.B)
      dut.io.instReq.bits.instWord.poke(illegalInstruction.U)
      dut.io.instReq.ready.expect(true.B)
      dut.clock.step()
      dut.io.instReq.valid.poke(false.B)

      dut.io.instResp.valid.expect(false.B)
      dut.io.sbComp.valid.expect(false.B)
      dut.io.uramIfs.foreach(_.a.valid.expect(false.B))

      dut.clock.step()

      val contextRead = (BigInt(Context.address) << 13) |
        (BigInt(1) << 12) | (BigInt(5) << 7) | 0x0b
      dut.io.instReq.bits.instWord.poke(contextRead.U)
      dut.io.instReq.valid.poke(true.B)
      dut.io.instReq.ready.expect(true.B)
      dut.clock.step()
      dut.io.instReq.valid.poke(false.B)

      for (_ <- 0 until 4) {
        dut.io.instResp.valid.expect(false.B)
        dut.io.uramIfs.foreach(_.a.valid.expect(false.B))
        dut.clock.step()
      }
    }
  }
}
