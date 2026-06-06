package rvtng.dma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

class DMAReorderTransposeBufferSpec extends AnyFlatSpec with ChiselSim {
  behavior of "DMAReorderTransposeBuffer chiselsim test"

  it should "allocate transactions and tolerate randomized completions" in {
    val params = DMAParams(
      dataBits = 2048,
      transposeLog2CNSize = 3,
      byteType = UInt(32.W)
    )
    val rng = new Random(3)
    val ids = mutable.Set.empty[Int]

    simulate(new DMAReorderTransposeBuffer(params)) { dut =>
      dut.groupReq.valid.poke(false.B)
      dut.transactionAlloc.ready.poke(false.B)
      dut.transactionComp.valid.poke(false.B)
      dut.outStream.ready.poke(true.B)
      dut.clock.step(8)

      var allocations = 0
      var completions = 0
      var outputs = 0
      for (_ <- 0 until 400) {
        dut.groupReq.valid.poke(true.B)
        dut.groupReq.bits.keepInfo.addr.poke(0.U)
        dut.groupReq.bits.keepInfo.block.poke(127.U)
        dut.groupReq.bits.keepInfo.stride.poke(0.U)
        dut.groupReq.bits.keepInfo.burstBeats.poke(1.U)
        dut.groupReq.bits.keepInfo.isDRAM.poke(true.B)
        dut.groupReq.bits.keepInfo.isLastInst.poke(false.B)
        dut.groupReq.bits.keepInfo.UramSwizzleS.poke(0.U)
        dut.groupReq.bits.keepInfo.UramSwizzleB.poke(0.U)
        dut.groupReq.bits.keepInfo.UramSwizzleM.poke(0.U)
        dut.groupReq.bits.groupSz.poke(127.U)
        dut.groupReq.bits.groupPad.poke(95.U)
        dut.groupReq.bits.reqPad.poke(31.U)
        dut.groupReq.bits.padValue.foreach(_.poke("hffffffff".U))
        dut.groupReq.bits.transpose.poke(3.U)

        dut.transactionAlloc.ready.poke(rng.nextBoolean().B)
        if (ids.size > 5 && rng.nextInt(10) > 1) {
          val selected = ids.toVector(rng.nextInt(ids.size))
          ids -= selected
          completions += 1
          dut.transactionComp.valid.poke(true.B)
          dut.transactionComp.bits.tid.poke(selected.U)
          for (i <- 0 until 64) {
            val data = ((selected << 8) | (((i / 8) << 4) | (i % 8))) & 0xffffffff
            dut.transactionComp.bits.data(i).poke(BigInt(data).U)
          }
        } else {
          dut.transactionComp.valid.poke(false.B)
        }

        val allocFire =
          dut.transactionAlloc.valid.peek().litToBoolean &&
            dut.transactionAlloc.ready.peek().litToBoolean
        val allocId =
          if (allocFire) Some(dut.transactionAlloc.bits.peek().litValue.toInt)
          else None

        dut.clock.step()
        allocId.foreach { id =>
          assert(!ids.contains(id), s"transaction id $id was allocated twice before completion")
          ids += id
          allocations += 1
        }
        if (dut.outStream.valid.peek().litToBoolean) {
          outputs += 1
        }
      }

      assert(allocations > 0, "DMAReorderTransposeBuffer did not allocate any transaction id")
      assert(completions > 0, "DMAReorderTransposeBuffer did not receive any randomized completion")
      assert(outputs > 0, "DMAReorderTransposeBuffer did not produce any output stream beat")
    }
  }
}
