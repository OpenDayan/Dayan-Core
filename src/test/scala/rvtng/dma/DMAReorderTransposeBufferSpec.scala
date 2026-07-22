package rvtng.dma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

class DMAReorderTransposeBufferSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "DMAReorderTransposeBuffer chiselsim test"

  private def pokeGroup(dut: DMAReorderTransposeBuffer, groupSize: Int): Unit = {
    dut.groupReq.valid.poke(true.B)
    dut.groupReq.bits.keepInfo.addr.poke(0.U)
    dut.groupReq.bits.keepInfo.block.poke((groupSize - 1).U)
    dut.groupReq.bits.keepInfo.stride.poke(0.U)
    dut.groupReq.bits.keepInfo.burstBeats.poke(1.U)
    dut.groupReq.bits.keepInfo.isDRAM.poke(true.B)
    dut.groupReq.bits.keepInfo.isLastInst.poke(false.B)
    dut.groupReq.bits.keepInfo.UramSwizzleS.poke(0.U)
    dut.groupReq.bits.keepInfo.UramSwizzleB.poke(0.U)
    dut.groupReq.bits.keepInfo.UramSwizzleM.poke(0.U)
    dut.groupReq.bits.groupSz.poke((groupSize - 1).U)
    dut.groupReq.bits.groupPad.poke((groupSize - 1).U)
    dut.groupReq.bits.reqPad.poke(0.U)
    dut.groupReq.bits.padValue.foreach(_.poke(0.U))
    dut.groupReq.bits.transpose.poke(0.U)
  }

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

  it should "return all ID credits after draining a maximum-sized group" in {
    val params = DMAParams(
      dataBits = 128,
      sourceBits = 5,
      transposeLog2CNSize = 3,
      byteType = UInt(8.W)
    )

    simulate(new DMAReorderTransposeBuffer(params)) { dut =>
      dut.groupReq.valid.poke(false.B)
      dut.transactionAlloc.ready.poke(true.B)
      dut.transactionComp.valid.poke(false.B)
      dut.outStream.ready.poke(true.B)
      dut.clock.step(4)

      pokeGroup(dut, groupSize = 16)
      while (!dut.groupReq.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.groupReq.valid.poke(false.B)

      var firstGroupAllocations = 0
      while (firstGroupAllocations < 16) {
        if (dut.transactionAlloc.valid.peek().litToBoolean) {
          dut.transactionAlloc.bits.expect(firstGroupAllocations.U)
          firstGroupAllocations += 1
        }
        dut.clock.step()
      }

      for (id <- 0 until 16) {
        dut.transactionComp.valid.poke(true.B)
        dut.transactionComp.bits.tid.poke(id.U)
        dut.transactionComp.bits.data.foreach(_.poke(0.U))
        dut.clock.step()
      }
      dut.transactionComp.valid.poke(false.B)
      dut.clock.step(32)

      pokeGroup(dut, groupSize = 16)
      while (!dut.groupReq.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.groupReq.valid.poke(false.B)

      var secondGroupAllocations = 0
      for (_ <- 0 until 32) {
        if (dut.transactionAlloc.valid.peek().litToBoolean) {
          secondGroupAllocations += 1
        }
        dut.clock.step()
      }
      assert(
        secondGroupAllocations == 16,
        s"expected all 16 ID credits to return, got $secondGroupAllocations allocations"
      )
    }
  }

  it should "allocate remaining credits without reserving a complete group" in {
    val params = DMAParams(
      dataBits = 64,
      sourceBits = 4,
      transposeLog2CNSize = 3,
      byteType = UInt(8.W)
    )

    simulate(new DMAReorderTransposeBuffer(params)) { dut =>
      dut.groupReq.valid.poke(false.B)
      dut.transactionAlloc.ready.poke(true.B)
      dut.transactionComp.valid.poke(false.B)
      dut.outStream.ready.poke(false.B)
      dut.clock.step(4)

      pokeGroup(dut, groupSize = 6)
      while (!dut.groupReq.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.groupReq.valid.poke(false.B)

      var firstGroupAllocations = 0
      while (firstGroupAllocations < 6) {
        if (dut.transactionAlloc.valid.peek().litToBoolean) {
          dut.transactionAlloc.bits.expect(firstGroupAllocations.U)
          firstGroupAllocations += 1
        }
        dut.clock.step()
      }

      // Prevent the remaining credits from being consumed while the second
      // group request is still propagating through the request splitter.
      dut.transactionAlloc.ready.poke(false.B)
      pokeGroup(dut, groupSize = 4)
      while (!dut.groupReq.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.groupReq.valid.poke(false.B)
      dut.transactionAlloc.ready.poke(true.B)

      var allocationWait = 0
      while (!dut.transactionAlloc.valid.peek().litToBoolean && allocationWait < 8) {
        dut.clock.step()
        allocationWait += 1
      }
      assert(dut.transactionAlloc.valid.peek().litToBoolean,
        "the second group did not consume the remaining ID credits")

      for (id <- 6 until 8) {
        dut.transactionAlloc.valid.expect(true.B)
        dut.transactionAlloc.bits.expect(id.U)
        dut.clock.step()
      }

      for (_ <- 0 until 8) {
        dut.transactionAlloc.valid.expect(false.B)
        dut.clock.step()
      }
    }
  }
}
