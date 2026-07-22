package rvtng.utils

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

class SramQueueV3Spec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "SramQueueV3"

  private val DataWidth = 16
  private val Entries = 8

  private def lit(value: Int): UInt = (value & 0xffff).U(DataWidth.W)

  private def clearInputs(dut: SramQueueV3[UInt], deqReady: Boolean = true): Unit = {
    dut.io.enq.valid.poke(false.B)
    dut.io.enq.bits.poke(0.U(DataWidth.W))
    dut.io.deq.ready.poke(deqReady.B)
  }

  private def enqueueValue(dut: SramQueueV3[UInt], value: Int): Unit = {
    dut.io.enq.valid.poke(true.B)
    dut.io.enq.bits.poke(lit(value))
    dut.io.enq.ready.expect(true.B)
    dut.clock.step()
  }

  private def drainValue(dut: SramQueueV3[UInt], value: Int): Unit = {
    dut.io.deq.valid.expect(true.B)
    dut.io.deq.bits.expect(lit(value))
    dut.clock.step()
  }

  it should "move one enqueue to dequeue without testing Slow directly" in {
    simulate(new SramQueueV3(UInt(DataWidth.W), entries = Entries, hasMbist = false, suffix = "_single")) { dut =>
      clearInputs(dut)
      dut.clock.step()

      dut.io.enq.valid.poke(true.B)
      dut.io.enq.bits.poke(lit(0x1234))
      dut.io.enq.ready.expect(true.B)
      dut.io.deq.valid.expect(false.B)
      dut.clock.step()

      dut.io.enq.valid.poke(false.B)
      drainValue(dut, 0x1234)
      dut.io.deq.valid.expect(false.B)
    }
  }

  it should "hold entries plus the output pipe under backpressure" in {
    simulate(new SramQueueV3(UInt(DataWidth.W), entries = Entries, hasMbist = false, suffix = "_full")) { dut =>
      clearInputs(dut, deqReady = false)
      dut.clock.step()

      for (value <- 0 until Entries + 1) {
        enqueueValue(dut, 0x40 + value)
      }
      dut.io.enq.valid.poke(false.B)
      dut.io.enq.ready.expect(false.B)

      dut.io.deq.ready.poke(true.B)
      for (value <- 0 until Entries + 1) {
        drainValue(dut, 0x40 + value)
      }
      dut.io.deq.valid.expect(false.B)
    }
  }

  it should "preserve order when a full queue releases one entry and accepts a new one" in {
    simulate(new SramQueueV3(UInt(DataWidth.W), entries = Entries, hasMbist = false, suffix = "_refill")) { dut =>
      clearInputs(dut, deqReady = false)
      dut.clock.step()

      for (value <- 0 until Entries + 1) {
        enqueueValue(dut, 0x80 + value)
      }

      dut.io.enq.valid.poke(true.B)
      dut.io.enq.bits.poke(lit(0x99))
      dut.io.enq.ready.expect(false.B)

      dut.io.deq.ready.poke(true.B)
      drainValue(dut, 0x80)
      dut.io.enq.ready.expect(true.B)

      dut.io.deq.ready.poke(false.B)
      enqueueValue(dut, 0x99)

      dut.io.enq.valid.poke(false.B)
      dut.io.deq.ready.poke(true.B)
      for (value <- 1 until Entries + 1) {
        drainValue(dut, 0x80 + value)
      }
      drainValue(dut, 0x99)
      dut.io.deq.valid.expect(false.B)
    }
  }

  it should "match a randomized FIFO scoreboard under backpressure" in {
    simulate(new SramQueueV3(UInt(DataWidth.W), entries = Entries, hasMbist = false, suffix = "_random")) { dut =>
      val rng = new Random(3)
      val expected = mutable.Queue.empty[Int]
      var nextValue = 0

      clearInputs(dut)
      dut.clock.step(3)

      for (cycle <- 0 until 600) {
        val forceBackpressure = cycle % 53 < 11
        val deqReady = !forceBackpressure && rng.nextInt(100) < 65
        val enqValid = rng.nextInt(100) < 78
        val payload = 0x100 + nextValue

        dut.io.deq.ready.poke(deqReady.B)
        dut.io.enq.valid.poke(enqValid.B)
        dut.io.enq.bits.poke(lit(payload))

        val willEnq = enqValid && dut.io.enq.ready.peek().litToBoolean
        val willDeq = deqReady && dut.io.deq.valid.peek().litToBoolean

        if (willDeq) {
          assert(expected.nonEmpty, s"DUT produced data when the model was empty at cycle $cycle")
          dut.io.deq.bits.expect(lit(expected.dequeue()))
        }
        if (willEnq) {
          expected.enqueue(payload)
          nextValue += 1
        }

        dut.clock.step()
      }

      dut.io.enq.valid.poke(false.B)
      dut.io.deq.ready.poke(true.B)
      while (expected.nonEmpty) {
        drainValue(dut, expected.dequeue())
      }
      dut.io.deq.valid.expect(false.B)
    }
  }
}
