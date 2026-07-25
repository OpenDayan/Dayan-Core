package rvtng.neodma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class NeoDMAWriteControllerSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoDMAWriteController"

  private val params = NeoDMAParams(log2MaxOutStanding = 6, maxBurstLen = 8)

  private def initialize(dut: NeoDMAWriteController): Unit = {
    dut.writeIn.valid.poke(false.B)
    dut.writeOut.ready.poke(true.B)
    dut.completion.valid.poke(false.B)
    dut.completion.bits.poke(0.U)
    dut.clock.step(2)
  }

  private def pushBeat(dut: NeoDMAWriteController, burstBeats: Int, last: Boolean): Int = {
    dut.writeIn.valid.poke(true.B)
    dut.writeIn.bits.addr.poke(0.U)
    dut.writeIn.bits.data.foreach(_.poke(0.U))
    dut.writeIn.bits.mask.poke(((BigInt(1) << 64) - 1).U)
    dut.writeIn.bits.burstBeats.poke(burstBeats.U)
    dut.writeIn.bits.isDram.poke(true.B)
    dut.writeIn.bits.swizzle.s.poke(0.U)
    dut.writeIn.bits.swizzle.b.poke(0.U)
    dut.writeIn.bits.swizzle.m.poke(0.U)
    dut.writeIn.bits.last.poke(last.B)
    while (!dut.writeOut.valid.peek().litToBoolean) dut.clock.step()
    val id = dut.writeOut.bits.id.peek().litValue.toInt
    dut.clock.step()
    dut.writeIn.valid.poke(false.B)
    id
  }

  it should "hold one identifier across a burst and finish on its response" in {
    simulate(new NeoDMAWriteController(params)) { dut =>
      initialize(dut)
      val ids = Seq(
        pushBeat(dut, burstBeats = 3, last = false),
        pushBeat(dut, burstBeats = 1, last = false),
        pushBeat(dut, burstBeats = 1, last = true)
      )
      assert(ids == Seq(0, 0, 0))

      dut.completion.valid.poke(true.B)
      dut.completion.bits.poke(0.U)
      dut.taskDone.valid.expect(true.B)
      dut.clock.step()
      dut.completion.valid.poke(false.B)
    }
  }

  it should "retire out-of-order responses in request order" in {
    simulate(new NeoDMAWriteController(params)) { dut =>
      initialize(dut)
      assert(pushBeat(dut, burstBeats = 1, last = false) == 0)
      assert(pushBeat(dut, burstBeats = 1, last = true) == 1)

      dut.completion.valid.poke(true.B)
      dut.completion.bits.poke(1.U)
      dut.taskDone.valid.expect(false.B)
      dut.clock.step()

      dut.completion.bits.poke(0.U)
      dut.taskDone.valid.expect(false.B)
      dut.clock.step()
      dut.completion.valid.poke(false.B)
      dut.taskDone.valid.expect(true.B)
      dut.clock.step()
    }
  }
}
