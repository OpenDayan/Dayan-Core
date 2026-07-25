package rvtng.neodma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class NeoDMARotateRightSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoDMARotateRight"

  private val lanes = 64

  it should "rotate every amount through a registered output" in {
    simulate(new NeoDMARotateRight(UInt(8.W), lanes)) { dut =>
      dut.in.valid.poke(false.B)
      dut.out.ready.poke(true.B)
      dut.clock.step(2)

      for (amount <- 0 until lanes) {
        dut.in.valid.poke(true.B)
        dut.in.bits.amount.poke(amount.U)
        dut.in.bits.data.zipWithIndex.foreach { case (lane, index) => lane.poke(index.U) }
        dut.in.ready.expect(true.B)
        dut.out.valid.expect(false.B)
        dut.clock.step()
        dut.in.valid.poke(false.B)

        dut.out.valid.expect(true.B)
        dut.out.bits.zipWithIndex.foreach { case (lane, index) =>
          lane.expect(((index + amount) & (lanes - 1)).U)
        }
        dut.clock.step()
      }
    }
  }

  it should "hold its registered result under backpressure" in {
    simulate(new NeoDMARotateRight(UInt(8.W), lanes)) { dut =>
      dut.in.valid.poke(false.B)
      dut.out.ready.poke(false.B)
      dut.clock.step(2)

      dut.in.valid.poke(true.B)
      dut.in.bits.amount.poke(17.U)
      dut.in.bits.data.zipWithIndex.foreach { case (lane, index) => lane.poke((index * 3).U) }
      dut.in.ready.expect(true.B)
      dut.clock.step()
      dut.in.valid.poke(false.B)

      for (_ <- 0 until 3) {
        dut.out.valid.expect(true.B)
        dut.out.bits.zipWithIndex.foreach { case (lane, index) =>
          lane.expect((((index + 17) & (lanes - 1)) * 3).U)
        }
        dut.clock.step()
      }

      dut.out.ready.poke(true.B)
      dut.clock.step()
      dut.out.valid.expect(false.B)
    }
  }
}
