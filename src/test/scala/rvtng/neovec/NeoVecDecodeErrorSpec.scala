package rvtng.neovec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.TensorInst

class NeoVecDecodeErrorSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoVecTop decode error handling"

  it should "report and discard illegal decode requests" in {
    simulate(new NeoVecTop(VecParams())) { dut =>
      dut.io.instReq.valid.poke(false.B)
      dut.io.instReq.bits.poke(0.U.asTypeOf(new TensorInst))
      dut.io.instResp.ready.poke(true.B)
      dut.io.sbComp.ready.poke(true.B)
      dut.io.uramIfs.foreach { port =>
        port.a.ready.poke(true.B)
        port.d.valid.poke(false.B)
        port.d.bits.id.poke(0.U)
        port.d.bits.data.get.foreach(_.poke(0.U))
      }
      dut.clock.step()

      val illegalInstruction = BigInt("12345678deadbeef", 16)
      dut.io.instReq.valid.poke(true.B)
      dut.io.instReq.bits.instWord.poke(illegalInstruction.U)
      dut.io.instReq.ready.expect(true.B)
      dut.clock.step()
      dut.io.instReq.valid.poke(false.B)

      dut.io.decodeError.valid.expect(true.B)
      dut.io.decodeError.info.expect("hdeadbeef".U)
      dut.io.instResp.valid.expect(false.B)
      dut.io.sbComp.valid.expect(false.B)
      dut.io.uramIfs.foreach(_.a.valid.expect(false.B))

      dut.clock.step()
      dut.io.decodeError.valid.expect(false.B)
    }
  }
}
