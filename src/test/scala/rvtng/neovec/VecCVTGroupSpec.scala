package rvtng.neovec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecCVTGroupSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecCVTGroup"

  private val params = VecParams()

  private def initialize(dut: VecCVTGroup): Unit = {
    dut.io.aluReq.valid.poke(false.B)
    dut.io.aluReq.bits.poke(0.U.asTypeOf(new VecALUCmd(params)))
    dut.io.a.foreach(_.poke(0.U))
    dut.io.b.foreach(_.poke(0.U))
    dut.reset.poke(true.B)
    dut.clock.step(2)
    dut.reset.poke(false.B)
  }

  private def launch(dut: VecCVTGroup, groupOp: Int): Unit = {
    dut.io.aluReq.bits.groupOp.poke(groupOp.U)
    dut.io.aluReq.bits.rm.poke(0.U)
    dut.io.aluReq.valid.poke(true.B)
    dut.clock.step()
    dut.io.aluReq.valid.poke(false.B)
    for (_ <- 1 until VecCVTGroup.resultLatency) {
      dut.io.aluResp.valid.expect(false.B)
      dut.clock.step()
    }
    dut.io.aluResp.valid.expect(true.B)
  }

  it should "pack one K32 BF16 block into FP8 data and one scale byte" in {
    simulate(new VecCVTGroup(params)) { dut =>
      initialize(dut)
      dut.io.a.foreach(_.poke("h3f803f80".U))
      dut.io.b.foreach(_.poke("h3f803f80".U))

      launch(dut, 5 << 3)

      dut.io.c.foreach(_.expect("h78787878".U))
      dut.io.e.head.expect("h00000077".U)
      dut.io.e.tail.foreach(_.expect(0.U))
    }
  }

  it should "pack adjacent FP32 to FP16 results into output words" in {
    simulate(new VecCVTGroup(params)) { dut =>
      initialize(dut)
      for (lane <- 0 until params.lane32Count) {
        dut.io.a(lane).poke((if ((lane & 1) == 0) "h3f800000" else "h40000000").U)
        dut.io.b(lane).poke((if ((lane & 1) == 0) "h40400000" else "h40800000").U)
      }

      launch(dut, (3 << 3) | 1)

      for (lane <- 0 until params.lane32Count by 2) {
        dut.io.c(lane / 2).expect("h40003c00".U)
      }
      for (lane <- params.lane32Count / 2 until params.lane32Count) {
        dut.io.c(lane).expect("h44004200".U)
      }
    }
  }

  it should "expand packed FP16 inputs across c and e" in {
    simulate(new VecCVTGroup(params)) { dut =>
      initialize(dut)
      dut.io.a.foreach(_.poke("h40003c00".U))

      launch(dut, (4 << 3) | 2)

      for (lane <- 0 until params.lane32Count) {
        dut.io.c(lane).expect((if ((lane & 1) == 0) "h3f800000" else "h40000000").U)
        dut.io.e(lane).expect((if ((lane & 1) == 0) "h3f800000" else "h40000000").U)
      }
    }
  }
}
