package rvtng.dma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class DMAAXIReaderSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "DMAAXIReader"

  private val params = DMAParams(
    addressBits = 32,
    dataBits = 64,
    sourceBits = 5,
    maxBurstLen = 4
  )

  private def init(dut: DMAAXIReader): Unit = {
    dut.readReq.valid.poke(false.B)
    dut.readResp.ready.poke(true.B)
    dut.axi.ar.ready.poke(false.B)
    dut.axi.r.valid.poke(false.B)
    dut.axi.r.bits.id.poke(0.U)
    dut.axi.r.bits.resp.poke(0.U)
    dut.axi.r.bits.data.poke(0.U)
    dut.axi.r.bits.last.poke(false.B)
    dut.axi.b.valid.poke(false.B)
    dut.axi.b.bits.id.poke(0.U)
    dut.axi.b.bits.resp.poke(0.U)
  }

  it should "collect a multi-beat burst across upstream stalls" in {
    simulate(new DMAAXIReader(params)) { dut =>
      init(dut)
      dut.clock.step()

      dut.axi.ar.ready.poke(true.B)
      pokeReadReq(dut, id = 3, addr = 0x1000, burstBeats = 4)
      dut.readReq.ready.expect(true.B)
      dut.axi.ar.valid.expect(false.B)
      dut.clock.step()

      pokeReadReq(dut, id = 4, addr = 0x1000 + params.beatBytes, burstBeats = 3)
      dut.readReq.ready.expect(true.B)
      dut.clock.step()

      dut.readReq.valid.poke(false.B)
      dut.axi.ar.valid.expect(false.B)
      dut.clock.step(3)

      pokeReadReq(dut, id = 5, addr = 0x1000 + 2 * params.beatBytes, burstBeats = 2)
      dut.readReq.ready.expect(true.B)
      dut.clock.step()

      pokeReadReq(dut, id = 6, addr = 0x1000 + 3 * params.beatBytes, burstBeats = 1)
      dut.readReq.ready.expect(true.B)
      dut.axi.ar.valid.expect(true.B)
      dut.axi.ar.bits.id.expect(6.U)
      dut.axi.ar.bits.len.expect(3.U)
      dut.clock.step()
    }
  }

  private def pokeReadReq(dut: DMAAXIReader, id: Int, addr: BigInt, burstBeats: Int): Unit = {
    dut.readReq.valid.poke(true.B)
    dut.readReq.bits.addr.poke(addr.U)
    dut.readReq.bits.id.poke(id.U)
    dut.readReq.bits.burstBeats.poke(burstBeats.U)
    dut.readReq.bits.isDRAM.poke(true.B)
    dut.readReq.bits.UramSwizzleS.poke(0.U)
    dut.readReq.bits.UramSwizzleB.poke(0.U)
    dut.readReq.bits.UramSwizzleM.poke(0.U)
  }

  it should "issue a multi-beat AR only when the last frontend read beat is accepted" in {
    simulate(new DMAAXIReader(params)) { dut =>
      init(dut)
      dut.clock.step()

      dut.axi.ar.ready.poke(true.B)
      for (i <- 0 until 3) {
        pokeReadReq(dut, id = 3 + i, addr = 0x1000 + i * params.beatBytes, burstBeats = 4 - i)
        dut.readReq.ready.expect(true.B)
        dut.axi.ar.valid.expect(false.B)
        dut.clock.step()
      }

      pokeReadReq(dut, id = 6, addr = 0x1000 + 3 * params.beatBytes, burstBeats = 1)
      dut.readReq.ready.expect(true.B)
      dut.axi.ar.valid.expect(true.B)
      dut.axi.ar.bits.addr.expect(0x1000.U)
      dut.axi.ar.bits.id.expect(6.U)
      dut.axi.ar.bits.len.expect(3.U)
      dut.axi.ar.bits.burst.expect(DMAAXI.BurstIncr)
      dut.clock.step()

      dut.readReq.valid.poke(false.B)
      dut.axi.ar.valid.expect(false.B)
    }
  }

  it should "map wrapped burst responses from the held last ID to sequential DMA IDs" in {
    simulate(new DMAAXIReader(params)) { dut =>
      init(dut)
      dut.clock.step()

      dut.axi.ar.ready.poke(true.B)
      val ids = Seq(14, 15, 0, 1)
      for ((id, beat) <- ids.zipWithIndex) {
        pokeReadReq(
          dut,
          id = id,
          addr = 0x1800 + beat * params.beatBytes,
          burstBeats = 4 - beat
        )
        dut.clock.step()
      }
      dut.readReq.valid.poke(false.B)

      for ((expectedId, beat) <- ids.zipWithIndex) {
        dut.axi.r.valid.poke(true.B)
        dut.axi.r.bits.id.poke(1.U)
        dut.axi.r.bits.data.poke(beat.U)
        dut.axi.r.bits.last.poke((beat == ids.size - 1).B)
        dut.readResp.valid.expect(true.B)
        dut.readResp.bits.tid.expect(expectedId.U)
        dut.clock.step()
      }
      dut.axi.r.valid.poke(false.B)
    }
  }

  it should "still issue a single-beat AR immediately" in {
    simulate(new DMAAXIReader(params)) { dut =>
      init(dut)
      dut.clock.step()

      dut.axi.ar.ready.poke(true.B)
      pokeReadReq(dut, id = 2, addr = 0x2000, burstBeats = 1)
      dut.readReq.ready.expect(true.B)
      dut.axi.ar.valid.expect(true.B)
      dut.axi.ar.bits.addr.expect(0x2000.U)
      dut.axi.ar.bits.id.expect(2.U)
      dut.axi.ar.bits.len.expect(0.U)
      // dut.axi.ar.bits.burst.expect(DMAAXI.BurstFixed)
      dut.clock.step()
    }
  }

  it should "forward R beats while collecting the next frontend burst" in {
    simulate(new DMAAXIReader(params)) { dut =>
      init(dut)
      dut.clock.step()

      dut.axi.ar.ready.poke(true.B)
      pokeReadReq(dut, id = 1, addr = 0x3000, burstBeats = 1)
      dut.axi.ar.valid.expect(true.B)
      dut.clock.step()

      pokeReadReq(dut, id = 8, addr = 0x4000, burstBeats = 4)
      dut.axi.ar.valid.expect(false.B)
      dut.clock.step()

      pokeReadReq(dut, id = 9, addr = 0x4000 + params.beatBytes, burstBeats = 3)
      dut.axi.r.valid.poke(true.B)
      dut.axi.r.bits.id.poke(1.U)
      dut.axi.r.bits.data.poke("h1234".U)
      dut.axi.r.bits.last.poke(true.B)
      dut.readResp.ready.poke(true.B)
      dut.readResp.valid.expect(true.B)
      dut.readResp.bits.tid.expect(1.U)
      dut.readResp.bits.data(0).expect("h34".U)
      dut.clock.step()
    }
  }
}
