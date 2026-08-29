package rvtng.neodma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.bus.AXI4URAMSwizzleMBS

class NeoDMAReaderSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoDMAReader"

  private val params = NeoDMAParams(log2MaxOutStanding = 6, maxBurstLen = 8)

  private def initialize(dut: NeoDMAReader): Unit = {
    dut.readReq.valid.poke(false.B)
    dut.transactionOut.ready.poke(true.B)
    dut.axi.ar.ready.poke(true.B)
    dut.axi.r.valid.poke(false.B)
    dut.axi.aw.ready.poke(true.B)
    dut.axi.w.ready.poke(true.B)
    dut.axi.b.valid.poke(false.B)
    dut.uram.a.ready.poke(true.B)
    dut.uram.d.valid.poke(false.B)
    dut.clock.step(2)
  }

  private def pushRequest(
    dut: NeoDMAReader,
    source: UInt,
    firstId: Int,
    beats: Int
  ): Unit = {
    dut.readReq.valid.poke(true.B)
    dut.readReq.bits.addr.poke(0x1000.U)
    dut.readReq.bits.beatsMinusOne.poke((beats - 1).U)
    dut.readReq.bits.firstTransactionId.poke(firstId.U)
    dut.readReq.bits.meta.requestReadSize.poke(61.U)
    dut.readReq.bits.meta.paddingValue.zipWithIndex.foreach { case (port, index) => port.poke((0xa0 + index).U) }
    dut.readReq.bits.meta.transpose.poke(6.U)
    dut.readReq.bits.meta.firstId.poke(firstId.U)
    dut.readReq.bits.meta.offset.poke(1.U)
    dut.readReq.bits.source.poke(source)
    dut.readReq.bits.swizzle.s.poke(0.U)
    dut.readReq.bits.swizzle.b.poke(0.U)
    dut.readReq.bits.swizzle.m.poke(0.U)
    while (!dut.readReq.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.readReq.valid.poke(false.B)
  }

  private def waitForTransaction(dut: NeoDMAReader): Unit = {
    var guard = 0
    while (!dut.transactionOut.valid.peek().litToBoolean && guard < 20) {
      dut.clock.step()
      guard += 1
    }
    assert(dut.transactionOut.valid.peek().litToBoolean)
  }

  it should "restore metadata for every beat of a padding burst" in {
    simulate(new NeoDMAReader(params)) { dut =>
      initialize(dut)
      dut.transactionOut.ready.poke(false.B)
      pushRequest(dut, NeoDMAReadSource.padding, firstId = 3, beats = 4)
      dut.transactionOut.ready.poke(true.B)
      for (id <- 3 until 7) {
        waitForTransaction(dut)
        dut.transactionOut.bits.padding.expect(true.B)
        dut.transactionOut.bits.id.expect(id.U)
        dut.transactionOut.bits.meta.firstId.expect(3.U)
        dut.transactionOut.bits.meta.requestReadSize.expect(61.U)
        dut.transactionOut.bits.meta.paddingValue(7).expect(0xa7.U)
        dut.clock.step()
      }
    }
  }

  it should "restore one metadata entry for every beat of an external burst" in {
    simulate(new NeoDMAReader(params)) { dut =>
      initialize(dut)
      pushRequest(dut, NeoDMAReadSource.dram, firstId = 5, beats = 2)
      while (!dut.axi.ar.valid.peek().litToBoolean) dut.clock.step()
      dut.axi.ar.bits.id.expect(6.U)
      dut.axi.ar.bits.len.expect(1.U)
      dut.clock.step()

      for (beat <- 0 until 2) {
        dut.axi.r.valid.poke(true.B)
        dut.axi.r.bits.id.poke(6.U)
        dut.axi.r.bits.data.poke(BigInt(beat + 1).U)
        dut.axi.r.bits.last.poke((beat == 1).B)
        while (!dut.axi.r.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.axi.r.valid.poke(false.B)
        waitForTransaction(dut)
        dut.transactionOut.bits.padding.expect(false.B)
        dut.transactionOut.bits.meta.firstId.expect(5.U)
        dut.transactionOut.bits.id.expect((5 + beat).U)
        dut.clock.step()
      }
    }
  }

  it should "stream every URAM beat without waiting for a response" in {
    simulate(new NeoDMAReader(params)) { dut =>
      initialize(dut)
      pushRequest(dut, NeoDMAReadSource.uram, firstId = 10, beats = 3)

      var ids = Seq.empty[Int]
      var cycles = Seq.empty[Int]
      var cycle = 0
      while (ids.size < 3 && cycle < 20) {
        if (dut.uram.a.valid.peek().litToBoolean && dut.uram.a.ready.peek().litToBoolean) {
          ids :+= dut.uram.a.bits.id.peek().litValue.toInt
          cycles :+= cycle
        }
        dut.clock.step()
        cycle += 1
      }
      assert(ids == Seq(10, 11, 12))
      assert(cycles.sliding(2).forall(pair => pair(1) == pair(0) + 1))
    }
  }

  it should "accept and return consecutive URAM response beats every cycle" in {
    simulate(new NeoDMAReader(params)) { dut =>
      initialize(dut)
      pushRequest(dut, NeoDMAReadSource.uram, firstId = 20, beats = 8)

      var issued = 0
      while (issued < 8) {
        if (dut.uram.a.valid.peek().litToBoolean && dut.uram.a.ready.peek().litToBoolean) issued += 1
        dut.clock.step()
      }

      var sent = 0
      var received = Seq.empty[Int]
      var receiveCycles = Seq.empty[Int]
      var cycle = 0
      while (received.size < 8 && cycle < 20) {
        dut.uram.d.valid.poke((sent < 8).B)
        dut.uram.d.bits.id.poke((20 + sent).U)
        dut.uram.d.bits.data.get.foreach(_.poke(sent.U))

        if (sent < 8) {
          dut.uram.d.ready.expect(true.B)
          sent += 1
        }
        if (dut.transactionOut.valid.peek().litToBoolean) {
          received :+= dut.transactionOut.bits.id.peek().litValue.toInt
          receiveCycles :+= cycle
        }
        dut.clock.step()
        cycle += 1
      }
      dut.uram.d.valid.poke(false.B)

      assert(received == (20 until 28))
      assert(receiveCycles.sliding(2).forall(pair => pair(1) == pair(0) + 1))
    }
  }

  it should "issue consecutive AXI requests every cycle" in {
    simulate(new NeoDMAReader(params)) { dut =>
      initialize(dut)
      dut.readReq.valid.poke(true.B)
      dut.readReq.bits.addr.poke(0x1000.U)
      dut.readReq.bits.beatsMinusOne.poke(0.U)
      dut.readReq.bits.meta.requestReadSize.poke(63.U)
      dut.readReq.bits.meta.paddingValue.foreach(_.poke(0.U))
      dut.readReq.bits.meta.transpose.poke(6.U)
      dut.readReq.bits.meta.offset.poke(0.U)
      dut.readReq.bits.source.poke(NeoDMAReadSource.dram)
      dut.readReq.bits.swizzle.s.poke(0.U)
      dut.readReq.bits.swizzle.b.poke(0.U)
      dut.readReq.bits.swizzle.m.poke(0.U)

      var sent = 0
      var issuedIds = Seq.empty[Int]
      var issueCycles = Seq.empty[Int]
      var cycle = 0
      while (issuedIds.size < 3 && cycle < 10) {
        dut.readReq.valid.poke((sent < 3).B)
        if (sent < 3) {
          dut.readReq.bits.firstTransactionId.poke(sent.U)
          dut.readReq.bits.meta.firstId.poke(sent.U)
          if (dut.readReq.ready.peek().litToBoolean) sent += 1
        }
        if (dut.axi.ar.valid.peek().litToBoolean && dut.axi.ar.ready.peek().litToBoolean) {
          issuedIds :+= dut.axi.ar.bits.id.peek().litValue.toInt
          issueCycles :+= cycle
        }
        dut.clock.step()
        cycle += 1
      }
      dut.readReq.valid.poke(false.B)

      assert(sent == 3)
      assert(issuedIds == Seq(0, 1, 2))
      assert(issueCycles.sliding(2).forall(pair => pair(1) == pair(0) + 1))
    }
  }

  it should "send SwizzleMBS unchanged in ARUSER" in {
    simulate(new NeoDMAReader(params)) { dut =>
      initialize(dut)
      dut.readReq.valid.poke(true.B)
      dut.readReq.bits.addr.poke(0x1800.U)
      dut.readReq.bits.beatsMinusOne.poke(0.U)
      dut.readReq.bits.firstTransactionId.poke(3.U)
      dut.readReq.bits.meta.requestReadSize.poke(63.U)
      dut.readReq.bits.meta.paddingValue.foreach(_.poke(0.U))
      dut.readReq.bits.meta.transpose.poke(0.U)
      dut.readReq.bits.meta.firstId.poke(3.U)
      dut.readReq.bits.meta.offset.poke(0.U)
      dut.readReq.bits.source.poke(NeoDMAReadSource.dram)
      dut.readReq.bits.swizzle.s.poke(0x12.U)
      dut.readReq.bits.swizzle.b.poke(0x34.U)
      dut.readReq.bits.swizzle.m.poke(0x56.U)

      dut.readReq.ready.expect(true.B)
      dut.clock.step()
      dut.readReq.valid.poke(false.B)
      while (!dut.axi.ar.valid.peek().litToBoolean) dut.clock.step()
      dut.axi.ar.valid.expect(true.B)
      dut.axi.ar.bits.user(AXI4URAMSwizzleMBS).expect(0x563412.U)
    }
  }

  it should "accept and return consecutive AXI response beats every cycle" in {
    simulate(new NeoDMAReader(params)) { dut =>
      initialize(dut)
      pushRequest(dut, NeoDMAReadSource.dram, firstId = 20, beats = 8)
      while (!dut.axi.ar.valid.peek().litToBoolean) dut.clock.step()
      dut.clock.step()

      var sent = 0
      var received = Seq.empty[Int]
      var receiveCycles = Seq.empty[Int]
      var cycle = 0
      while (received.size < 8 && cycle < 20) {
        dut.axi.r.valid.poke((sent < 8).B)
        dut.axi.r.bits.id.poke(27.U)
        dut.axi.r.bits.data.poke(sent.U)
        dut.axi.r.bits.last.poke((sent == 7).B)

        if (sent < 8) {
          dut.axi.r.ready.expect(true.B)
          sent += 1
        }
        if (dut.transactionOut.valid.peek().litToBoolean) {
          received :+= dut.transactionOut.bits.id.peek().litValue.toInt
          receiveCycles :+= cycle
        }
        dut.clock.step()
        cycle += 1
      }
      dut.axi.r.valid.poke(false.B)

      assert(received == (20 until 28))
      assert(receiveCycles.sliding(2).forall(pair => pair(1) == pair(0) + 1))
    }
  }

  it should "reconstruct transaction identifiers across ring wraparound" in {
    simulate(new NeoDMAReader(params)) { dut =>
      initialize(dut)
      pushRequest(dut, NeoDMAReadSource.dram, firstId = 62, beats = 4)
      while (!dut.axi.ar.valid.peek().litToBoolean) dut.clock.step()
      dut.axi.ar.bits.id.expect(1.U)
      dut.clock.step()

      for ((expectedId, beat) <- Seq(62, 63, 0, 1).zipWithIndex) {
        dut.axi.r.valid.poke(true.B)
        dut.axi.r.bits.id.poke(1.U)
        dut.axi.r.bits.data.poke(beat.U)
        dut.axi.r.bits.last.poke((beat == 3).B)
        while (!dut.axi.r.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.axi.r.valid.poke(false.B)
        waitForTransaction(dut)
        dut.transactionOut.bits.id.expect(expectedId.U)
        dut.transactionOut.bits.meta.firstId.expect(62.U)
        dut.clock.step()
      }
    }
  }

  it should "store only the required metadata bits" in {
    assert(params.inputMetaBits == 85)
    assert(NeoDMAParams().inputMetaBits == 87)
  }
}
