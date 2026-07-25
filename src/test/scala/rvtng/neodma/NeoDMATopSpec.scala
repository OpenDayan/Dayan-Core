package rvtng.neodma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

class NeoDMATopSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoDMATop"

  private val params = NeoDMAParams(log2MaxOutStanding = 6, maxBurstLen = 8)
  private val fullMask = (BigInt(1) << 64) - 1

  private def initialize(dut: NeoDMATop): Unit = {
    dut.instReq.valid.poke(false.B)
    dut.axi.ar.ready.poke(true.B)
    dut.axi.r.valid.poke(false.B)
    dut.axi.aw.ready.poke(true.B)
    dut.axi.w.ready.poke(true.B)
    dut.axi.b.valid.poke(false.B)
    for (port <- 0 until 2) {
      dut.uram(port).a.ready.poke(true.B)
      dut.uram(port).d.valid.poke(false.B)
    }
    dut.clock.step(2)
  }

  private def pokeControl(dut: NeoDMATop, block: Int, blockPadding: Int): Unit = {
    val control = dut.control
    control.block.poke(block.U)
    control.dim0.poke(0.U)
    control.dim1.poke(0.U)
    control.dim2.poke(0.U)
    control.inBlockStride.poke(64.U)
    control.inDim0Stride.poke(64.U)
    control.inDim1Stride.poke(0.U)
    control.inDim2Stride.poke(0.U)
    control.outBlockStride.poke(64.U)
    control.outDim0Stride.poke(64.U)
    control.outDim1Stride.poke(0.U)
    control.outDim2Stride.poke(0.U)
    control.transpose.poke(6.U)
    control.blockPadding.poke(blockPadding.U)
    control.requestPadding.poke(63.U)
    control.paddingValue.poke(0.U)
    control.uramReadSwizzle.poke(0.U)
    control.uramWriteSwizzle.poke(0.U)
  }

  private def pushTask(dut: NeoDMATop, src: BigInt, dst: BigInt): Unit = {
    dut.instReq.valid.poke(true.B)
    dut.instReq.bits.instWord.poke(((BigInt(1) << 13) | (BigInt(1) << 12)).U)
    dut.instReq.bits.rs1Data.poke(src.U)
    dut.instReq.bits.rs2Data.poke(0.U)
    dut.instReq.bits.rdData.poke(dst.U)
    while (!dut.instReq.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.instReq.valid.poke(false.B)
  }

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
      pokeControl(dut, block = 0, blockPadding = 0)
      pushTask(dut, src = 0x1000, dst = 0x2000)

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

      waitFor(dut.axi.aw.valid.peek().litToBoolean && dut.axi.w.valid.peek().litToBoolean, dut)
      dut.axi.aw.bits.addr.expect(0x2000.U)
      dut.axi.aw.bits.len.expect(0.U)
      dut.axi.w.bits.data.expect(data.U)
      dut.axi.w.bits.strb.expect(fullMask.U)
      dut.axi.w.bits.last.expect(true.B)
      dut.clock.step()

      dut.axi.b.valid.poke(true.B)
      dut.axi.b.bits.id.poke(0.U)
      waitFor(dut.taskDone.valid.peek().litToBoolean, dut)
      dut.clock.step()
      dut.axi.b.valid.poke(false.B)
    }
  }

  it should "preserve an unaligned three-beat burst end to end" in {
    simulate(new NeoDMATop(params)) { dut =>
      initialize(dut)
      pokeControl(dut, block = 1, blockPadding = 1)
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

      waitFor(dut.axi.aw.valid.peek().litToBoolean && dut.axi.w.valid.peek().litToBoolean, dut)
      dut.axi.aw.bits.addr.expect(0x2000.U)
      dut.axi.aw.bits.id.expect(0.U)
      dut.axi.aw.bits.len.expect(2.U)

      val writes = ArrayBuffer.empty[(BigInt, BigInt, BigInt, Boolean)]
      var guard = 0
      while (writes.size < 3 && guard < 200) {
        if (dut.axi.w.valid.peek().litToBoolean) {
          writes += ((
            dut.axi.w.bits.data.peek().litValue,
            dut.axi.w.bits.strb.peek().litValue,
            dut.axi.aw.bits.addr.peek().litValue,
            dut.axi.w.bits.last.peek().litToBoolean
          ))
        }
        dut.clock.step()
        guard += 1
      }
      assert(writes.size == 3)
      assert(writes.map(_._2).toSeq == Seq(fullMask ^ 1, fullMask, BigInt(1)))
      assert(writes.map(_._4).toSeq == Seq(false, false, true))
      assert(writes(1)._1 == bytes(64 until 128))
      assert((writes(2)._1 & 0xff) == 128)

      dut.axi.b.valid.poke(true.B)
      dut.axi.b.bits.id.poke(0.U)
      waitFor(dut.taskDone.valid.peek().litToBoolean, dut)
      dut.clock.step()
      dut.axi.b.valid.poke(false.B)
    }
  }
}
