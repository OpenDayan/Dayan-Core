package rvtng.bus

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

import freechips.rocketchip.amba.axi4.AXI4Parameters
import rvtng.neouram.URAMParms

class AXI4ToURAMSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "AXI4ToURAM"

  private val axiParams = AXI4URAMUser.bundleParameters(
    addrBits = 40,
    dataBits = 512,
    idBits = 6
  )
  private val uramParams = URAMParms()
  private val fullStrobe = (BigInt(1) << 64) - 1

  private def initialize(dut: AXI4ToURAM): Unit = {
    dut.io.axi4.ar.valid.poke(false.B)
    dut.io.axi4.ar.bits.poke(0.U.asTypeOf(dut.io.axi4.ar.bits))
    dut.io.axi4.aw.valid.poke(false.B)
    dut.io.axi4.aw.bits.poke(0.U.asTypeOf(dut.io.axi4.aw.bits))
    dut.io.axi4.w.valid.poke(false.B)
    dut.io.axi4.w.bits.poke(0.U.asTypeOf(dut.io.axi4.w.bits))
    dut.io.axi4.r.ready.poke(true.B)
    dut.io.axi4.b.ready.poke(true.B)
    dut.io.uramIf.a.ready.poke(false.B)
    dut.io.uramIf.d.valid.poke(false.B)
    dut.io.uramIf.d.bits.poke(0.U.asTypeOf(dut.io.uramIf.d.bits))

    dut.reset.poke(true.B)
    dut.clock.step(2)
    dut.reset.poke(false.B)
    dut.clock.step()
  }

  private def issueRead(
      dut: AXI4ToURAM,
      id: Int,
      address: BigInt,
      beats: Int,
      swizzleMBS: BigInt = 0
  ): Unit = {
    dut.io.axi4.ar.valid.poke(true.B)
    dut.io.axi4.ar.bits.id.poke(id.U)
    dut.io.axi4.ar.bits.addr.poke(address.U)
    dut.io.axi4.ar.bits.len.poke((beats - 1).U)
    dut.io.axi4.ar.bits.size.poke(6.U)
    dut.io.axi4.ar.bits.burst.poke(AXI4Parameters.BURST_INCR)
    dut.io.axi4.ar.bits.lock.poke(0.U)
    dut.io.axi4.ar.bits.cache.poke(0.U)
    dut.io.axi4.ar.bits.prot.poke(0.U)
    dut.io.axi4.ar.bits.qos.poke(0.U)
    dut.io.axi4.ar.bits.user(AXI4URAMSwizzleMBS).poke(swizzleMBS.U)
    dut.io.axi4.ar.ready.expect(true.B)
    dut.clock.step()
    dut.io.axi4.ar.valid.poke(false.B)
  }

  private def driveResponse(
      dut: AXI4ToURAM,
      requestId: BigInt,
      lowData: BigInt = 0,
      highData: BigInt = 0
  ): Unit = {
    dut.io.uramIf.d.valid.poke(true.B)
    dut.io.uramIf.d.bits.id.poke(requestId.U)
    dut.io.uramIf.d.bits.data.get(0).poke(lowData.U)
    dut.io.uramIf.d.bits.data.get(1).poke(highData.U)
  }

  it should "expand a read burst at one 512-bit beat per cycle without waiting for responses" in {
    simulate(new AXI4ToURAM(axiParams, uramParams)) { dut =>
      initialize(dut)
      val base = BigInt(0x1000)
      issueRead(dut, id = 3, address = base, beats = 8)

      dut.io.uramIf.a.ready.poke(true.B)
      val requestIds = (0 until 8).map { beat =>
        dut.io.uramIf.a.valid.expect(true.B)
        dut.io.uramIf.a.bits.port(0).valid.expect(true.B)
        dut.io.uramIf.a.bits.port(1).valid.expect(true.B)
        dut.io.uramIf.a.bits.port(0).bits.address
          .expect((base + beat * 64).U)
        dut.io.uramIf.a.bits.port(1).bits.address
          .expect((base + beat * 64 + 32).U)
        dut.io.uramIf.a.bits.port(0).bits.byteEnable
          .expect(((BigInt(1) << 32) - 1).U)
        dut.io.uramIf.a.bits.port(1).bits.byteEnable
          .expect(((BigInt(1) << 32) - 1).U)
        dut.io.uramIf.a.bits.port(0).bits.writeEnable.get.expect(false.B)
        val requestId = dut.io.uramIf.a.bits.id.peek().litValue
        dut.clock.step()
        requestId
      }
      dut.io.uramIf.a.valid.expect(false.B)

      var sent = 0
      var received = 0
      var guard = 0
      while (received < 8 && guard < 20) {
        if (sent < 8) {
          driveResponse(
            dut,
            requestIds(sent),
            lowData = sent + 1,
            highData = 0x100 + sent
          )
        } else {
          dut.io.uramIf.d.valid.poke(false.B)
        }

        val responseAccepted =
          dut.io.uramIf.d.valid.peek().litToBoolean &&
            dut.io.uramIf.d.ready.peek().litToBoolean
        if (dut.io.axi4.r.valid.peek().litToBoolean) {
          dut.io.axi4.r.bits.id.expect(3.U)
          dut.io.axi4.r.bits.data.expect(
            (((BigInt(0x100 + received) << 256) | BigInt(received + 1))).U
          )
          dut.io.axi4.r.bits.last.expect((received == 7).B)
          received += 1
        }
        dut.clock.step()
        if (responseAccepted) sent += 1
        guard += 1
      }
      assert(sent == 8)
      assert(received == 8)
    }
  }

  it should "carry SwizzleMBS per burst and swizzle both 256-bit URAM ports at the slave" in {
    simulate(new AXI4ToURAM(axiParams, uramParams)) { dut =>
      initialize(dut)
      val base = BigInt(0x1800)
      val s = 6
      val b = 3
      val m = 5
      val mbs = BigInt((m << 16) | (b << 8) | s)
      def swizzle(address: BigInt): BigInt = {
        val mask = ((BigInt(1) << b) - 1) << m
        (address ^ ((address >> s) & mask)) & ~BigInt(31)
      }

      dut.io.axi4.aw.valid.poke(true.B)
      dut.io.axi4.aw.bits.id.poke(9.U)
      dut.io.axi4.aw.bits.addr.poke(base.U)
      dut.io.axi4.aw.bits.len.poke(1.U)
      dut.io.axi4.aw.bits.size.poke(6.U)
      dut.io.axi4.aw.bits.burst.poke(AXI4Parameters.BURST_INCR)
      dut.io.axi4.aw.bits.lock.poke(0.U)
      dut.io.axi4.aw.bits.cache.poke(0.U)
      dut.io.axi4.aw.bits.prot.poke(0.U)
      dut.io.axi4.aw.bits.qos.poke(0.U)
      dut.io.axi4.aw.bits.user(AXI4URAMSwizzleMBS).poke(mbs.U)

      for (beat <- 0 until 2) {
        val low = BigInt(0x10 + beat)
        val high = BigInt(0x20 + beat)
        dut.io.axi4.w.valid.poke(true.B)
        dut.io.axi4.w.bits.data.poke(((high << 256) | low).U)
        dut.io.axi4.w.bits.strb.poke(fullStrobe.U)
        dut.io.axi4.w.bits.last.poke((beat == 1).B)
        dut.io.axi4.w.ready.expect(true.B)
        if (beat == 0) dut.io.axi4.aw.ready.expect(true.B)
        dut.clock.step()
        dut.io.axi4.aw.valid.poke(false.B)
      }
      dut.io.axi4.w.valid.poke(false.B)

      dut.io.uramIf.a.ready.poke(true.B)
      val requestIds = (0 until 2).map { beat =>
        val low = BigInt(0x10 + beat)
        val high = BigInt(0x20 + beat)
        dut.io.uramIf.a.valid.expect(true.B)
        dut.io.uramIf.a.bits.port(0).bits.address
          .expect(swizzle(base + beat * 64).U)
        dut.io.uramIf.a.bits.port(1).bits.address
          .expect(swizzle(base + beat * 64 + 32).U)
        dut.io.uramIf.a.bits.port(0).bits.data.get.expect(low.U)
        dut.io.uramIf.a.bits.port(1).bits.data.get.expect(high.U)
        dut.io.uramIf.a.bits.port(0).bits.writeEnable.get.expect(true.B)
        val requestId = dut.io.uramIf.a.bits.id.peek().litValue
        dut.clock.step()
        requestId
      }

      dut.io.axi4.b.ready.poke(false.B)
      requestIds.foreach { requestId =>
        driveResponse(dut, requestId)
        dut.io.uramIf.d.ready.expect(true.B)
        dut.clock.step()
      }
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.axi4.b.valid.expect(true.B)
      dut.io.axi4.b.bits.id.expect(9.U)
      dut.io.axi4.b.ready.poke(true.B)
      dut.clock.step()
      dut.io.axi4.b.valid.expect(false.B)
    }
  }

  it should "backpressure URAM only when the registered R queue is actually full" in {
    simulate(new AXI4ToURAM(axiParams, uramParams)) { dut =>
      initialize(dut)
      issueRead(dut, id = 5, address = 0x2000, beats = 3)
      dut.io.uramIf.a.ready.poke(true.B)
      val requestIds = (0 until 3).map { _ =>
        dut.io.uramIf.a.valid.expect(true.B)
        val requestId = dut.io.uramIf.a.bits.id.peek().litValue
        dut.clock.step()
        requestId
      }

      dut.io.axi4.r.ready.poke(false.B)
      requestIds.take(2).foreach { requestId =>
        driveResponse(dut, requestId)
        dut.io.uramIf.d.ready.expect(true.B)
        dut.clock.step()
      }

      driveResponse(dut, requestIds(2))
      dut.io.uramIf.d.ready.expect(false.B)
      dut.io.axi4.r.ready.poke(true.B)
      // pipe=false deliberately keeps the backward path registered: freeing a
      // full queue entry does not make DREADY combinationally depend on RREADY.
      dut.io.uramIf.d.ready.expect(false.B)
      dut.clock.step()
      dut.io.uramIf.d.ready.expect(true.B)
      dut.clock.step()
      dut.io.uramIf.d.valid.poke(false.B)
    }
  }
}
