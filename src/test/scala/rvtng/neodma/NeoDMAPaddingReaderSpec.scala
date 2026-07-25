package rvtng.neodma

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

class NeoDMAPaddingReaderSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoDMAPaddingReader"

  private val params = NeoDMAParams(log2MaxOutStanding = 6, maxBurstLen = 8)

  private def initialize(dut: NeoDMAPaddingReader): Unit = {
    dut.readReq.valid.poke(false.B)
    dut.readOut.ready.poke(false.B)
    dut.clock.step(2)
  }

  private def pokeRequest(dut: NeoDMAPaddingReader, firstId: Int, beats: Int): Unit = {
    dut.readReq.bits.addr.poke(0.U)
    dut.readReq.bits.beatsMinusOne.poke((beats - 1).U)
    dut.readReq.bits.firstTransactionId.poke(firstId.U)
    dut.readReq.bits.swizzle.s.poke(0.U)
    dut.readReq.bits.swizzle.b.poke(0.U)
    dut.readReq.bits.swizzle.m.poke(0.U)
  }

  private def pushRequest(dut: NeoDMAPaddingReader, firstId: Int, beats: Int): Unit = {
    pokeRequest(dut, firstId, beats)
    dut.readReq.valid.poke(true.B)
    while (!dut.readReq.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.readReq.valid.poke(false.B)
  }

  it should "stream every burst beat with consecutive wrapping identifiers" in {
    simulate(new NeoDMAPaddingReader(params)) { dut =>
      initialize(dut)
      dut.readOut.ready.poke(true.B)
      pushRequest(dut, firstId = 62, beats = 4)

      val expectedIds = Seq(62, 63, 0, 1)
      var responseCycles = Seq.empty[Int]
      var response = 0
      var cycle = 0
      while (response < expectedIds.size && cycle < 16) {
        if (dut.readOut.valid.peek().litToBoolean) {
          dut.readOut.bits.id.expect(expectedIds(response).U)
          dut.readOut.bits.padding.expect(true.B)
          dut.readOut.bits.data.foreach(_.expect(0.U))
          responseCycles :+= cycle
          response += 1
        }
        dut.clock.step()
        cycle += 1
      }

      assert(response == expectedIds.size)
      assert(responseCycles.sliding(2).forall(pair => pair(1) == pair(0) + 1))
    }
  }

  it should "buffer sixteen requests and refill while releasing the full queue" in {
    simulate(new NeoDMAPaddingReader(params)) { dut =>
      initialize(dut)

      for (id <- 0 until NeoDMAPaddingReader.RequestBufferEntries) {
        pushRequest(dut, firstId = id, beats = 1)
      }

      pokeRequest(dut, firstId = NeoDMAPaddingReader.RequestBufferEntries, beats = 1)
      dut.readReq.valid.poke(true.B)
      dut.readReq.ready.expect(false.B)
      dut.readOut.valid.expect(true.B)
      dut.readOut.bits.id.expect(0.U)

      dut.readOut.ready.poke(true.B)
      dut.readReq.ready.expect(true.B)
      dut.clock.step()
      dut.readReq.valid.poke(false.B)

      for (id <- 1 to NeoDMAPaddingReader.RequestBufferEntries) {
        dut.readOut.valid.expect(true.B)
        dut.readOut.bits.id.expect(id.U)
        dut.clock.step()
      }
      dut.readOut.valid.expect(false.B)
    }
  }

  it should "hold the current burst beat under backpressure and reset for the next request" in {
    simulate(new NeoDMAPaddingReader(params)) { dut =>
      initialize(dut)
      pushRequest(dut, firstId = 8, beats = 3)
      pushRequest(dut, firstId = 20, beats = 2)

      dut.readOut.ready.poke(true.B)
      dut.readOut.bits.id.expect(8.U)
      dut.clock.step()

      dut.readOut.ready.poke(false.B)
      for (_ <- 0 until 3) {
        dut.readOut.valid.expect(true.B)
        dut.readOut.bits.id.expect(9.U)
        dut.clock.step()
      }

      dut.readOut.ready.poke(true.B)
      for (id <- Seq(9, 10, 20, 21)) {
        dut.readOut.valid.expect(true.B)
        dut.readOut.bits.id.expect(id.U)
        dut.clock.step()
      }
      dut.readOut.valid.expect(false.B)
    }
  }
}
