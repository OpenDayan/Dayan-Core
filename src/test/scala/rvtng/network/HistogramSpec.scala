package rvtng.network

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

class HistogramSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private def uint32(x: Int): BigInt = BigInt(x & 0xffffffffL)

  behavior of "Histogram"

  it should "count buckets" in {
    val rng = new Random(1)
    val expected = mutable.Queue.empty[Vector[Int]]

    simulate(new Histogram(32, 32, 64)) { dut =>
      dut.io.inValid.poke(false.B)
      dut.clock.step(4)

      def checkOutput(): Unit = {
        if (dut.io.outValid.peek().litToBoolean) {
          val out = expected.dequeue()
          out.zipWithIndex.foreach { case (value, idx) =>
            dut.io.out(idx).expect(value.U)
          }
        }
      }

      for (_ <- 0 until 200) {
        val shift = rng.nextInt(4)
        val mask = 0x3f
        val input = Vector.fill(32)(uint32(rng.nextInt()))
        val buckets = Array.fill(64)(0)
        input.foreach { value =>
          buckets(((value >> shift) & mask).toInt) += 1
        }

        dut.io.inValid.poke(true.B)
        dut.io.inShift.poke(shift.U)
        dut.io.inMask.poke(mask.U)
        input.zipWithIndex.foreach { case (value, idx) =>
          dut.io.in(idx).poke(value.U)
        }
        expected.enqueue(buckets.toVector)
        dut.clock.step()
        checkOutput()
      }

      dut.io.inValid.poke(false.B)
      while (expected.nonEmpty) {
        dut.clock.step()
        checkOutput()
      }
      dut.clock.step()
      dut.io.outValid.expect(false.B)
    }
  }
}
