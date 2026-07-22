package rvtng.dma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class DMAAXIWriterSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "DMAAXIWriter"

  private val params = DMAParams(
    addressBits = 32,
    dataBits = 64,
    sourceBits = 5,
    maxBurstLen = 4
  )

  private def init(dut: DMAAXIWriter): Unit = {
    dut.writeReq.valid.poke(false.B)
    dut.writeResp.ready.poke(false.B)
    dut.axi.aw.ready.poke(false.B)
    dut.axi.w.ready.poke(false.B)
    dut.axi.b.valid.poke(false.B)
    dut.axi.b.bits.id.poke(0.U)
    dut.axi.b.bits.resp.poke(0.U)
    dut.axi.r.valid.poke(false.B)
    dut.axi.r.bits.id.poke(0.U)
    dut.axi.r.bits.data.poke(0.U)
    dut.axi.r.bits.resp.poke(0.U)
    dut.axi.r.bits.last.poke(false.B)
  }

  private def pokeWriteReq(dut: DMAAXIWriter, id: Int, addr: BigInt, data: BigInt, burstBeats: Int): Unit = {
    dut.writeReq.valid.poke(true.B)
    dut.writeReq.bits.addr.poke(addr.U)
    dut.writeReq.bits.id.poke(id.U)
    dut.writeReq.bits.data.zipWithIndex.foreach { case (lane, index) =>
      lane.poke((if (index == 0) data else BigInt(0)).U)
    }
    dut.writeReq.bits.burstBeats.poke(burstBeats.U)
    dut.writeReq.bits.isDRAM.poke(true.B)
  }

  it should "issue AW with the DMA id directly" in {
    simulate(new DMAAXIWriter(params)) { dut =>
      init(dut)
      dut.clock.step()

      dut.axi.aw.ready.poke(true.B)
      pokeWriteReq(dut, id = 5, addr = 0x5000, data = 0xab, burstBeats = 1)
      dut.axi.aw.valid.expect(true.B)
      dut.axi.aw.bits.id.expect(5.U)
      dut.axi.aw.bits.addr.expect(0x5000.U)
      dut.clock.step()
    }
  }

  it should "forward B responses directly without an internal queue" in {
    simulate(new DMAAXIWriter(params)) { dut =>
      init(dut)
      dut.clock.step()

      dut.axi.b.valid.poke(true.B)
      dut.axi.b.bits.id.poke(7.U)
      dut.writeResp.ready.poke(false.B)
      dut.writeResp.valid.expect(true.B)
      dut.writeResp.bits.expect(7.U)
      dut.axi.b.ready.expect(false.B)

      dut.writeResp.ready.poke(true.B)
      dut.writeResp.valid.expect(true.B)
      dut.writeResp.bits.expect(7.U)
      dut.axi.b.ready.expect(true.B)
      dut.clock.step()
    }
  }
}
