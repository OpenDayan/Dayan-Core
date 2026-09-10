package rvtng.uram

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

class SparseMemRequestQueueSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "SparseMemRequestQueue"

  for (entries <- Seq(2, 3, 5, 16)) {
    it should s"preserve capacity, order and a dequeue per cycle at depth $entries" in {
      simulate(new SparseMemRequestQueue(UInt(16.W), entries)) { dut =>
        val expected = mutable.Queue.empty[Int]
        val random = new Random(entries)
        var nextValue = 0
        dut.io.enq.valid.poke(false.B)
        dut.io.enq.bits.poke(0.U)
        dut.io.deq.ready.poke(false.B)
        dut.clock.step(3)

        def tick(valid: Boolean, ready: Boolean): Unit = {
          dut.io.enq.valid.poke(valid.B)
          dut.io.enq.bits.poke(nextValue.U)
          dut.io.deq.ready.poke(ready.B)
          dut.io.enq.ready.expect((expected.size < entries).B)
          dut.io.deq.valid.expect(expected.nonEmpty.B)
          if (expected.nonEmpty) dut.io.deq.bits.expect(expected.front.U)
          val push = valid && dut.io.enq.ready.peek().litToBoolean
          if (ready && expected.nonEmpty) expected.dequeue()
          if (push) {
            expected.enqueue(nextValue)
            nextValue += 1
          }
          dut.clock.step()
        }

        // Full plus pop rejects one input, then sustained push/pop must drain
        // one word every cycle, including the front-full to refill transition.
        for (_ <- 0 until entries) tick(valid = true, ready = false)
        tick(valid = true, ready = false)
        for (_ <- 0 until 128) {
          assert(expected.nonEmpty)
          tick(valid = true, ready = true)
        }
        while (expected.nonEmpty) tick(valid = false, ready = true)

        // Empty bypass through the backing queue still takes exactly one edge.
        for (_ <- 0 until 8) {
          tick(valid = true, ready = true)
          tick(valid = false, ready = true)
        }
        for (_ <- 0 until 500) tick(random.nextBoolean(), random.nextBoolean())
        while (expected.nonEmpty) tick(valid = false, ready = true)

        for (_ <- 0 until entries) tick(valid = true, ready = false)
        dut.io.enq.valid.poke(false.B)
        dut.reset.poke(true.B)
        dut.clock.step(2)
        expected.clear()
        dut.reset.poke(false.B)
        tick(valid = true, ready = false)
        tick(valid = false, ready = true)
        tick(valid = false, ready = true)
      }
    }
  }
}
