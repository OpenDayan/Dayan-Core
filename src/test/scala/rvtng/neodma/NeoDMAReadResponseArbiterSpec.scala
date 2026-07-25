package rvtng.neodma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class NeoDMAReadResponseArbiterSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoDMAReadResponseArbiter"

  private val params = NeoDMAParams(log2MaxOutStanding = 6)

  private def initialize(dut: NeoDMAReadResponseArbiter): Unit = {
    dut.in.foreach(_.valid.poke(false.B))
    dut.out.ready.poke(false.B)
    dut.latestIssuedId.poke(0.U)
    dut.clock.step(2)
  }

  private def present(dut: NeoDMAReadResponseArbiter, source: Int, id: Int): Unit = {
    dut.in(source).valid.poke(true.B)
    dut.in(source).bits.id.poke(id.U)
    dut.in(source).bits.padding.poke(false.B)
    dut.in(source).bits.data.foreach(_.poke(id.U))
  }

  it should "select the oldest available identifier" in {
    simulate(new NeoDMAReadResponseArbiter(params)) { dut =>
      initialize(dut)
      dut.latestIssuedId.poke(5.U)
      present(dut, 0, 4)
      present(dut, 1, 1)
      present(dut, 2, 3)

      dut.out.valid.expect(true.B)
      dut.out.bits.id.expect(1.U)
      dut.in.foreach(_.ready.expect(false.B))

      dut.out.ready.poke(true.B)
      dut.in(0).ready.expect(false.B)
      dut.in(1).ready.expect(true.B)
      dut.in(2).ready.expect(false.B)
      dut.clock.step()
    }
  }

  it should "preserve age order across identifier wraparound" in {
    simulate(new NeoDMAReadResponseArbiter(params)) { dut =>
      initialize(dut)
      dut.latestIssuedId.poke(1.U)
      present(dut, 0, 63)
      present(dut, 1, 0)
      present(dut, 2, 1)

      dut.out.valid.expect(true.B)
      dut.out.bits.id.expect(63.U)
      dut.out.ready.poke(true.B)
      dut.in(0).ready.expect(true.B)
      dut.in(1).ready.expect(false.B)
      dut.in(2).ready.expect(false.B)
      dut.clock.step()
    }
  }
}
