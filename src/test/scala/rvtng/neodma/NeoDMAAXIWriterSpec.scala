package rvtng.neodma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.bus.AXI4URAMSwizzleMBS

class NeoDMAAXIWriterSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoDMAAXIWriter"

  private val params = NeoDMAParams(log2MaxOutStanding = 6, maxBurstLen = 8)

  it should "preserve byte masks on every burst beat" in {
    simulate(new NeoDMAAXIWriter(params)) { dut =>
      dut.writeReq.valid.poke(false.B)
      dut.axi.aw.ready.poke(true.B)
      dut.axi.w.ready.poke(true.B)
      dut.axi.b.valid.poke(false.B)
      dut.clock.step(2)

      def pokeBeat(value: Int, mask: BigInt, burst: Int): Unit = {
        dut.writeReq.valid.poke(true.B)
        dut.writeReq.bits.addr.poke(0x2000.U)
        dut.writeReq.bits.data.foreach(_.poke(value.U))
        dut.writeReq.bits.mask.poke(mask.U)
        dut.writeReq.bits.burstBeats.poke(burst.U)
        dut.writeReq.bits.id.poke(7.U)
        dut.writeReq.bits.isDram.poke(true.B)
        dut.writeReq.bits.swizzle.s.poke(0.U)
        dut.writeReq.bits.swizzle.b.poke(0.U)
        dut.writeReq.bits.swizzle.m.poke(0.U)
      }

      val firstMask = (BigInt(1) << 63) - 1
      pokeBeat(1, firstMask, 2)
      dut.axi.aw.valid.expect(true.B)
      dut.axi.aw.bits.len.expect(1.U)
      dut.axi.w.valid.expect(true.B)
      dut.axi.w.bits.strb.expect(firstMask.U)
      dut.axi.w.bits.last.expect(false.B)
      dut.clock.step()

      pokeBeat(2, BigInt(1) << 63, 1)
      dut.axi.aw.valid.expect(false.B)
      dut.axi.w.valid.expect(true.B)
      dut.axi.w.bits.strb.expect((BigInt(1) << 63).U)
      dut.axi.w.bits.last.expect(true.B)
      dut.clock.step()
      dut.writeReq.valid.poke(false.B)
    }
  }

  it should "start consecutive single-beat writes without bubbles" in {
    simulate(new NeoDMAAXIWriter(params)) { dut =>
      dut.writeReq.valid.poke(false.B)
      dut.axi.aw.ready.poke(true.B)
      dut.axi.w.ready.poke(true.B)
      dut.axi.b.valid.poke(false.B)
      dut.clock.step(2)

      for (beat <- 0 until 3) {
        dut.writeReq.valid.poke(true.B)
        dut.writeReq.bits.addr.poke((0x2000 + beat * 64).U)
        dut.writeReq.bits.data.foreach(_.poke(beat.U))
        dut.writeReq.bits.mask.poke(((BigInt(1) << 64) - 1).U)
        dut.writeReq.bits.burstBeats.poke(1.U)
        dut.writeReq.bits.id.poke(beat.U)
        dut.writeReq.bits.isDram.poke(true.B)
        dut.writeReq.bits.swizzle.s.poke(0.U)
        dut.writeReq.bits.swizzle.b.poke(0.U)
        dut.writeReq.bits.swizzle.m.poke(0.U)
        dut.axi.aw.valid.expect(true.B)
        dut.axi.w.valid.expect(true.B)
        dut.axi.w.bits.last.expect(true.B)
        dut.clock.step()
      }
      dut.writeReq.valid.poke(false.B)
    }
  }

  it should "send SwizzleMBS unchanged in AWUSER" in {
    simulate(new NeoDMAAXIWriter(params)) { dut =>
      dut.writeReq.valid.poke(true.B)
      dut.writeReq.bits.addr.poke(0x3000.U)
      dut.writeReq.bits.data.foreach(_.poke(0.U))
      dut.writeReq.bits.mask.poke(((BigInt(1) << 64) - 1).U)
      dut.writeReq.bits.burstBeats.poke(1.U)
      dut.writeReq.bits.id.poke(9.U)
      dut.writeReq.bits.isDram.poke(true.B)
      dut.writeReq.bits.swizzle.s.poke(0x12.U)
      dut.writeReq.bits.swizzle.b.poke(0x34.U)
      dut.writeReq.bits.swizzle.m.poke(0x56.U)
      dut.axi.aw.ready.poke(true.B)
      dut.axi.w.ready.poke(false.B)
      dut.axi.b.valid.poke(false.B)

      dut.axi.aw.valid.expect(true.B)
      dut.axi.aw.bits.user(AXI4URAMSwizzleMBS).expect(0x563412.U)
    }
  }
}
