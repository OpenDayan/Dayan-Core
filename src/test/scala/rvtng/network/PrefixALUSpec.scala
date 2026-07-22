package rvtng.network

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

class PrefixALUSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "PrefixALU"

  it should "generate inclusive prefix sums" in {
    val rng = new Random(2)
    val expected = mutable.Queue.empty[Vector[Int]]
    val pipe = Seq(true, false, false, true, false, false, true, false, true)

    simulate(new PrefixALU(33, UInt(2.W), UInt(32.W), (l: UInt, r: UInt, op: UInt) => l + r, pipe)) { dut =>
      dut.io.opIn.valid.poke(false.B)
      dut.clock.step(4)

      def checkOutput(): Unit = {
        if (dut.io.opOut.valid.peek().litToBoolean) {
          val out = expected.dequeue()
          out.zipWithIndex.foreach { case (value, idx) =>
            dut.io.out(idx).expect(value.U)
          }
        }
      }

      for (_ <- 0 until 200) {
        val input = Vector.fill(33)(rng.nextInt(256))
        val out = input.scanLeft(0)(_ + _).tail
        dut.io.opIn.valid.poke(true.B)
        dut.io.opIn.bits.poke(0.U)
        input.zipWithIndex.foreach { case (value, idx) =>
          dut.io.in(idx).poke(value.U)
        }
        expected.enqueue(out)
        dut.clock.step()
        checkOutput()
      }

      dut.io.opIn.valid.poke(false.B)
      while (expected.nonEmpty) {
        dut.clock.step()
        checkOutput()
      }
      dut.clock.step()
      dut.io.opOut.valid.expect(false.B)
    }
  }
}
