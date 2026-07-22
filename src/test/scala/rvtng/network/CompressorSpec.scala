package rvtng.network

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

class CompressorSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private def uint32(x: Int): BigInt = BigInt(x & 0xffffffffL)

  behavior of "Compressor"

  it should "compact masked lanes" in {
    val rng = new Random(0)
    val expected = mutable.Queue.empty[(Vector[BigInt], Int)]

    simulate(new Compressor(32, 32)) { dut =>
      dut.io.inValid.poke(false.B)
      dut.clock.step(4)

      def checkOutput(): Unit = {
        if (dut.io.outValid.peek().litToBoolean) {
          val (out, count) = expected.dequeue()
          dut.io.outValidCount.expect(count.U)
          out.zipWithIndex.foreach { case (value, idx) =>
            dut.io.out(idx).expect(value.U)
          }
        }
      }

      for (_ <- 0 until 200) {
        val inInit = rng.nextInt(32)
        val mask = Vector.fill(32)(rng.nextBoolean())
        val input = mask.map(valid => if (valid) uint32(rng.nextInt()) else BigInt(0))
        val out = Array.fill[BigInt](64)(BigInt(0))
        var pos = inInit
        input.zip(mask).foreach { case (data, valid) =>
          if (valid) {
            out(pos) = data
            pos += 1
          }
        }

        dut.io.inValid.poke(true.B)
        dut.io.inInit.poke(inInit.U)
        for (i <- 0 until 32) {
          dut.io.inMask(i).poke(mask(i).B)
          dut.io.in(i).poke(input(i).U)
        }
        expected.enqueue((out.toVector, pos))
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
