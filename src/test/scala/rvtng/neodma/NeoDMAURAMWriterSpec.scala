package rvtng.neodma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util._
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.neouram.{PartialURAM, URAMParms}

private class NeoDMAURAMWriterHarness(params: NeoDMAParams) extends Module {
  val writeReq = IO(Flipped(Decoupled(new NeoDMAWriteRequest(params))))
  val completion = IO(Decoupled(UInt(params.log2MaxOutStanding.W)))
  val readReq = IO(Flipped(Decoupled(new NeoDMAPhysicalReadRequest(params))))
  val readOut = IO(Decoupled(new NeoDMARawReadTransaction(params)))

  private val writer = Module(new NeoDMAURAMWriter(params))
  private val reader = Module(new NeoDMAURAMReader(params))

  writer.writeReq <> writeReq
  completion <> writer.completion
  reader.readReq <> readReq
  readOut <> reader.readOut
  PartialURAM(Seq(writer.uram, reader.uram))
}

class NeoDMAURAMWriterSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoDMAURAMWriter"

  private val params = NeoDMAParams(
    log2MaxOutStanding = 6,
    maxBurstLen = 8,
    uramParams = URAMParms(
      uramWord = 32,
      uramBank = 8,
      uramBankSize = 4 * 1024
    )
  )
  private val fullMask = (BigInt(1) << params.beatBytes) - 1

  private def initialize(dut: NeoDMAURAMWriterHarness): Unit = {
    dut.writeReq.valid.poke(false.B)
    dut.completion.ready.poke(false.B)
    dut.readReq.valid.poke(false.B)
    dut.readOut.ready.poke(false.B)
    dut.reset.poke(true.B)
    dut.clock.step(5)
    dut.reset.poke(false.B)
    dut.clock.step(4)
  }

  private def issueWrite(
    dut: NeoDMAURAMWriterHarness,
    address: BigInt,
    id: Int,
    data: Seq[Int],
    mask: BigInt,
    swizzleM: Int,
    swizzleB: Int,
    swizzleS: Int
  ): Unit = {
    require(data.size == params.beatBytes)
    dut.completion.ready.poke(false.B)
    dut.writeReq.valid.poke(true.B)
    dut.writeReq.bits.addr.poke(address.U)
    data.zipWithIndex.foreach { case (byte, lane) =>
      dut.writeReq.bits.data(lane).poke(byte.U)
    }
    dut.writeReq.bits.mask.poke(mask.U)
    dut.writeReq.bits.burstBeats.poke(1.U)
    dut.writeReq.bits.id.poke(id.U)
    dut.writeReq.bits.isDram.poke(false.B)
    dut.writeReq.bits.swizzle.m.poke(swizzleM.U)
    dut.writeReq.bits.swizzle.b.poke(swizzleB.U)
    dut.writeReq.bits.swizzle.s.poke(swizzleS.U)
    dut.writeReq.bits.uramRange.lo.poke(0.U)
    dut.writeReq.bits.uramRange.hi.poke(1.U)

    var guard = 0
    while (!dut.writeReq.ready.peek().litToBoolean && guard < 100) {
      dut.clock.step()
      guard += 1
    }
    assert(dut.writeReq.ready.peek().litToBoolean, "URAM write request was not accepted")
    dut.clock.step()
    dut.writeReq.valid.poke(false.B)

    guard = 0
    while (!dut.completion.valid.peek().litToBoolean && guard < 100) {
      dut.clock.step()
      guard += 1
    }
    assert(dut.completion.valid.peek().litToBoolean, "URAM write completion did not arrive")
    dut.completion.bits.expect(id.U)
    dut.completion.ready.poke(true.B)
    dut.clock.step()
    dut.completion.ready.poke(false.B)
  }

  private def readBeat(
    dut: NeoDMAURAMWriterHarness,
    address: BigInt,
    id: Int,
    swizzleM: Int = 0,
    swizzleB: Int = 0,
    swizzleS: Int = 0
  ): Seq[Int] = {
    dut.readOut.ready.poke(false.B)
    dut.readReq.valid.poke(true.B)
    dut.readReq.bits.addr.poke(address.U)
    dut.readReq.bits.beatsMinusOne.poke(0.U)
    dut.readReq.bits.firstTransactionId.poke(id.U)
    dut.readReq.bits.swizzle.m.poke(swizzleM.U)
    dut.readReq.bits.swizzle.b.poke(swizzleB.U)
    dut.readReq.bits.swizzle.s.poke(swizzleS.U)
    dut.readReq.bits.uramRange.lo.poke(0.U)
    dut.readReq.bits.uramRange.hi.poke(1.U)

    var guard = 0
    while (!dut.readReq.ready.peek().litToBoolean && guard < 100) {
      dut.clock.step()
      guard += 1
    }
    assert(dut.readReq.ready.peek().litToBoolean, "URAM read request was not accepted")
    dut.clock.step()
    dut.readReq.valid.poke(false.B)

    guard = 0
    while (!dut.readOut.valid.peek().litToBoolean && guard < 100) {
      dut.clock.step()
      guard += 1
    }
    assert(dut.readOut.valid.peek().litToBoolean, "URAM read response did not arrive")
    dut.readOut.bits.id.expect(id.U)
    dut.readOut.bits.padding.expect(false.B)
    val data = dut.readOut.bits.data.map(_.peek().litValue.toInt).toSeq
    dut.readOut.ready.poke(true.B)
    dut.clock.step()
    dut.readOut.ready.poke(false.B)
    data
  }

  it should "align each 32-byte port and preserve byte enables through swizzling" in {
    simulate(new NeoDMAURAMWriterHarness(params)) { dut =>
      initialize(dut)

      val baseAddress = BigInt(0x400)
      val baseline = Seq.tabulate(params.beatBytes)(lane => (lane * 7 + 0x21) & 0xff)
      val patch = Seq.tabulate(params.beatBytes)(lane => (lane * 13 + 0x95) & 0xff)
      val enabledLanes = Seq(5, 6, 17, 31, 32, 44, 58, 63)
      val patchMask = enabledLanes.foldLeft(BigInt(0))((mask, lane) => mask.setBit(lane))
      val expected = baseline.indices.map { lane =>
        if (patchMask.testBit(lane)) patch(lane) else baseline(lane)
      }

      // M=5/B=3/S=5 在该地址上交换相邻的两个 32B word。
      issueWrite(dut, baseAddress, id = 3, baseline, fullMask, swizzleM = 5, swizzleB = 3, swizzleS = 5)
      issueWrite(
        dut,
        baseAddress + 5,
        id = 4,
        patch,
        patchMask,
        swizzleM = 5,
        swizzleB = 3,
        swizzleS = 5
      )

      val physicalData = readBeat(dut, baseAddress, id = 7)
      assert(physicalData == expected.drop(32) ++ expected.take(32))

      val logicalData = readBeat(
        dut,
        baseAddress,
        id = 8,
        swizzleM = 5,
        swizzleB = 3,
        swizzleS = 5
      )
      assert(logicalData == expected)
    }
  }
}
