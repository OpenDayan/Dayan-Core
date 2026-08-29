package rvtng.neodma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.utils.{Context, RVTIntPlacer}

import scala.collection.mutable.ArrayBuffer

class NeoDMATopSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoDMATop"

  private val params = NeoDMAParams(log2MaxOutStanding = 6, maxBurstLen = 8)
  private val fullMask = (BigInt(1) << 64) - 1

  private def initialize(dut: NeoDMATop): Unit = {
    dut.instReq.valid.poke(false.B)
    dut.instResp.ready.poke(true.B)
    dut.sbComp.ready.poke(true.B)
    dut.axi.ar.ready.poke(true.B)
    dut.axi.r.valid.poke(false.B)
    dut.axi.aw.ready.poke(true.B)
    dut.axi.w.ready.poke(true.B)
    dut.axi.b.valid.poke(false.B)
    for (port <- dut.uram.indices) {
      dut.uram(port).a.ready.poke(true.B)
      dut.uram(port).d.valid.poke(false.B)
    }
    dut.clock.step(2)
  }

  private def pushInstruction(
    dut: NeoDMATop,
    instruction: BigInt,
    rs1: BigInt = 0,
    rs2: BigInt = 0,
    rdData: BigInt = 0
  ): Unit = {
    dut.instReq.valid.poke(true.B)
    dut.instReq.bits.instWord.poke(instruction.U)
    dut.instReq.bits.rs1Data.poke(rs1.U)
    dut.instReq.bits.rs2Data.poke(rs2.U)
    dut.instReq.bits.rdData.poke(rdData.U)
    while (!dut.instReq.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.instReq.valid.poke(false.B)
  }

  private def tcsrInstruction(bank: Int, offset: Int, read: Boolean = false, rd: Int = 0): BigInt =
    (BigInt(1) << 23) |
      (BigInt(bank * 32 + offset) << 13) |
      (BigInt(if (read) 1 else 0) << 12) |
      (BigInt(rd) << 7) |
      0x0b

  private def contextInstruction(read: Boolean, rd: Int = 0): BigInt =
    (BigInt(Context.address) << 13) |
      (BigInt(if (read) 1 else 0) << 12) |
      (BigInt(rd) << 7) |
      0x0b

  private def programControl(
    dut: NeoDMATop,
    block: Int,
    blockPadding: Int,
    requestReadSize: Int = 63,
    requestWriteSize: Int = 63,
    tableSize: Int = 0,
    tableStride: Int = 64,
    bank: Int = 0
  ): Unit = {
    val values = Seq[BigInt](
      block,
      0,
      0,
      0,
      64,
      64,
      0,
      0,
      64,
      64,
      0,
      0,
      6,
      blockPadding,
      requestReadSize,
      0,
      0,
      0,
      requestWriteSize,
      tableSize,
      tableStride
    )
    values.zipWithIndex.foreach { case (value, offset) =>
      pushInstruction(dut, tcsrInstruction(bank, offset), rdData = value)
    }
  }

  private def pushTask(
    dut: NeoDMATop,
    src: BigInt,
    dst: BigInt,
    bank: Int = 0,
    gatherTable: Boolean = false,
    scatterTable: Boolean = false
  ): Unit =
    pushInstruction(
      dut,
      (BigInt(4) << 25) |
        (BigInt(bank) << 20) |
        (BigInt(if (gatherTable) 1 else 0) << 23) |
        (BigInt(if (scatterTable) 1 else 0) << 14) |
        (BigInt(1) << 13) |
        (BigInt(1) << 12) |
        0x0b,
      rs1 = src,
      rdData = dst
    )

  private def waitFor(valid: => Boolean, dut: NeoDMATop): Unit = {
    var guard = 0
    while (!valid && guard < 200) {
      dut.clock.step()
      guard += 1
    }
    assert(valid)
  }

  private def bytes(values: Seq[Int]): BigInt =
    values.zipWithIndex.foldLeft(BigInt(0)) { case (word, (value, lane)) =>
      word | (BigInt(value & 0xff) << (lane * 8))
    }

  it should "move one aligned transaction through the complete AXI path" in {
    simulate(new NeoDMATop(params)) { dut =>
      initialize(dut)
      programControl(dut, block = 0, blockPadding = 0, bank = 1)
      pushTask(dut, src = 0x1000, dst = 0x2000, bank = 1)
      dut.sbComp.ready.poke(false.B)
      pushInstruction(dut, (BigInt(1) << 13) | 0x0b, rdData = 0x12345678)

      waitFor(dut.axi.ar.valid.peek().litToBoolean, dut)
      dut.axi.ar.bits.addr.expect(0x1000.U)
      dut.axi.ar.bits.id.expect(0.U)
      dut.axi.ar.bits.len.expect(0.U)
      dut.clock.step()

      val data = bytes(0 until 64)
      dut.axi.r.valid.poke(true.B)
      dut.axi.r.bits.id.poke(0.U)
      dut.axi.r.bits.data.poke(data.U)
      dut.axi.r.bits.last.poke(true.B)
      while (!dut.axi.r.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.axi.r.valid.poke(false.B)

      dut.axi.aw.ready.poke(false.B)
      dut.axi.w.ready.poke(false.B)
      waitFor(dut.axi.aw.valid.peek().litToBoolean, dut)
      dut.axi.aw.bits.addr.expect(0x2000.U)
      dut.axi.aw.bits.len.expect(0.U)
      dut.axi.w.valid.expect(true.B)
      dut.axi.w.bits.data.expect(data.U)
      dut.axi.w.bits.strb.expect(fullMask.U)
      dut.axi.w.bits.last.expect(true.B)
      dut.clock.step(2)
      dut.axi.w.valid.expect(true.B)

      // AXI4 的 W 通道可以先于对应 AW 独立握手。
      dut.axi.w.ready.poke(true.B)
      dut.clock.step()
      dut.axi.w.valid.expect(false.B)
      dut.axi.aw.valid.expect(true.B)
      dut.axi.aw.ready.poke(true.B)
      dut.clock.step()
      dut.sbComp.valid.expect(false.B)

      dut.axi.b.valid.poke(true.B)
      dut.axi.b.bits.id.poke(0.U)
      while (!dut.axi.b.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.axi.b.valid.poke(false.B)
      waitFor(dut.taskDone.valid.peek().litToBoolean, dut)
      dut.clock.step()
      waitFor(dut.sbComp.valid.peek().litToBoolean, dut)
      dut.sbComp.bits.entryId.expect(0x12345678.U)
      dut.sbComp.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "preserve an unaligned three-beat burst end to end" in {
    simulate(new NeoDMATop(params)) { dut =>
      initialize(dut)
      programControl(dut, block = 1, blockPadding = 1)
      pushTask(dut, src = 0x1001, dst = 0x2001)

      waitFor(dut.axi.ar.valid.peek().litToBoolean, dut)
      dut.axi.ar.bits.addr.expect(0x1000.U)
      dut.axi.ar.bits.id.expect(2.U)
      dut.axi.ar.bits.len.expect(2.U)
      dut.clock.step()

      for (beat <- 0 until 3) {
        dut.axi.r.valid.poke(true.B)
        dut.axi.r.bits.id.poke(2.U)
        dut.axi.r.bits.data.poke(bytes((beat * 64) until ((beat + 1) * 64)).U)
        dut.axi.r.bits.last.poke((beat == 2).B)
        while (!dut.axi.r.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
      }
      dut.axi.r.valid.poke(false.B)

      waitFor(dut.axi.aw.valid.peek().litToBoolean, dut)
      dut.axi.aw.bits.addr.expect(0x2000.U)
      dut.axi.aw.bits.id.expect(0.U)
      dut.axi.aw.bits.len.expect(2.U)
      dut.axi.w.valid.expect(true.B)

      val writes = ArrayBuffer.empty[(BigInt, BigInt, Boolean)]
      var guard = 0
      while (writes.size < 3 && guard < 200) {
        if (dut.axi.w.valid.peek().litToBoolean) {
          writes += ((
            dut.axi.w.bits.data.peek().litValue,
            dut.axi.w.bits.strb.peek().litValue,
            dut.axi.w.bits.last.peek().litToBoolean
          ))
        }
        dut.clock.step()
        guard += 1
      }
      assert(writes.size == 3)
      assert(writes.map(_._2).toSeq == Seq(fullMask ^ 1, fullMask, BigInt(1)))
      assert(writes.map(_._3).toSeq == Seq(false, false, true))
      assert(writes(1)._1 == bytes(64 until 128))
      assert((writes(2)._1 & 0xff) == 128)

      dut.axi.b.valid.poke(true.B)
      dut.axi.b.bits.id.poke(0.U)
      while (!dut.axi.b.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.axi.b.valid.poke(false.B)
      waitFor(dut.taskDone.valid.peek().litToBoolean, dut)
      dut.clock.step()
    }
  }

  it should "serve TCSR reads and idle scoreboard barriers" in {
    simulate(new NeoDMATop(params)) { dut =>
      initialize(dut)

      pushInstruction(dut, tcsrInstruction(bank = 1, offset = 18), rdData = 17)
      pushInstruction(dut, tcsrInstruction(bank = 1, offset = 18, read = true, rd = 6))
      waitFor(dut.instResp.valid.peek().litToBoolean, dut)
      dut.instResp.bits.rd.expect(6.U)
      dut.instResp.bits.data.expect(17.U)
      dut.clock.step()

      val barrier = (BigInt(1) << 13) | (BigInt(1) << 12) | (BigInt(7) << 7) | 0x0b
      pushInstruction(dut, barrier, rdData = 0x5a5a)
      waitFor(dut.instResp.valid.peek().litToBoolean, dut)
      dut.instResp.bits.rd.expect(7.U)
      dut.instResp.bits.data.expect(0.U)
      dut.clock.step()
    }
  }

  it should "register and discard illegal decode requests" in {
    simulate({
      val dut = new NeoDMATop(params)
      assert(RVTIntPlacer.placed.contains("neodma_decode_error"))
      dut
    }) { dut =>
      initialize(dut)

      val illegalInstruction = BigInt("12345678deadbeef", 16)
      dut.instReq.valid.poke(true.B)
      dut.instReq.bits.instWord.poke(illegalInstruction.U)
      dut.instReq.bits.rs1Data.poke(0.U)
      dut.instReq.bits.rs2Data.poke(0.U)
      dut.instReq.bits.rdData.poke(0.U)

      dut.instReq.ready.expect(true.B)
      dut.taskDone.valid.expect(false.B)
      dut.instResp.valid.expect(false.B)

      dut.clock.step()
      dut.instReq.valid.poke(false.B)

      pushInstruction(dut, contextInstruction(read = false), rdData = Context.defaultValue)
      pushInstruction(dut, contextInstruction(read = true, rd = 5))
      for (_ <- 0 until 4) {
        dut.instResp.valid.expect(false.B)
        dut.taskDone.valid.expect(false.B)
        dut.clock.step()
      }
    }
  }
}
