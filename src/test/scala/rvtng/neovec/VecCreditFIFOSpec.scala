package rvtng.neovec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecCreditFIFOSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecCreditFIFO"

  private val params = VecParams()

  it should "preserve all eight results across output backpressure" in {
    simulate(new VecCreditFIFO(params)) { dut =>
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.cmdIn.bits.poke(0.U.asTypeOf(new VecALUCmd(params)))
      dut.io.ldaIn.valid.poke(false.B)
      dut.io.ldaIn.bits.foreach(_.poke(0.U))
      dut.io.ldbIn.valid.poke(false.B)
      dut.io.ldbIn.bits.foreach(_.poke(0.U))
      dut.io.stbOut.ready.poke(false.B)
      dut.io.stcOut.ready.poke(false.B)
      dut.io.aluBusy.poke(false.B)
      dut.io.aluResp.valid.poke(false.B)
      dut.io.aluResp.bits.poke(0.U.asTypeOf(new VecALUCmd(params)))
      dut.io.c.foreach(_.poke(0.U))
      dut.io.e.foreach(_.poke(0.U))

      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      dut.io.aluResp.bits.writeB.poke(false.B)
      dut.io.aluResp.bits.writeC.poke(true.B)
      dut.io.aluResp.bits.is_reduce.poke(false.B)
      for (entry <- 0 until 8) {
        for (lane <- 0 until params.lane32Count) {
          dut.io.c(lane).poke(((entry << 8) | lane).U)
          dut.io.e(lane).poke(((entry << 8) | 0x80 | lane).U)
        }
        dut.io.aluResp.valid.poke(true.B)
        dut.clock.step()
      }
      dut.io.aluResp.valid.poke(false.B)

      dut.io.stbOut.ready.poke(true.B)
      dut.io.stcOut.ready.poke(true.B)
      for (entry <- 0 until 8) {
        dut.io.stcOut.valid.expect(true.B)
        for (lane <- 0 until params.lane32Count) {
          dut.io.stcOut.bits(lane).expect(((entry << 8) | lane).U)
          dut.io.steOut(lane).expect(((entry << 8) | 0x80 | lane).U)
        }
        dut.clock.step()
      }
      dut.io.stcOut.valid.expect(false.B)
    }
  }
}
