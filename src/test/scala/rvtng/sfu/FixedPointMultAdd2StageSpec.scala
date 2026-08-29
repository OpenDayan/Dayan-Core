package rvtng.sfu

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

class FixedPointMultAdd2StageSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "FixedPointMultAdd2Stage"

  private val width = SFUConfig.FIXED_TOTAL_BITS
  private val mask = (BigInt(1) << width) - 1

  private def signed(value: BigInt): BigInt =
    if (value.testBit(width - 1)) value - (BigInt(1) << width) else value

  private def reference(a: BigInt, b: BigInt, c: BigInt): BigInt = {
    val product = signed(a) * signed(b)
    val truncated = product >> SFUConfig.FIXED_FRAC_BITS
    val round = if (product.testBit(SFUConfig.FIXED_FRAC_BITS - 1)) -1 else 0
    (truncated + round + signed(c)) & mask
  }

  it should "preserve the original arithmetic and two-cycle valid gating" in {
    val directed = Seq(
      (BigInt(0), BigInt(0), BigInt(0)),
      (BigInt(1), BigInt(1), BigInt(0)),
      (mask, mask, mask),
      (BigInt(1) << (width - 1), BigInt(1), BigInt(0)),
      (BigInt(1) << (width - 1), BigInt(1) << (width - 1), mask),
      ((BigInt(1) << (width - 1)) - 1, (BigInt(1) << (width - 1)) - 1, mask)
    )
    val random = new Random(0x5fabc5aL)
    val randomInputs = Seq.fill(2000) {
      (
        BigInt(width, random),
        BigInt(width, random),
        BigInt(width, random)
      )
    }
    val inputs = directed ++ randomInputs

    simulate(new FixedPointMultAdd2Stage) { dut =>
      dut.io.a.poke(0.U)
      dut.io.b.poke(0.U)
      dut.io.c.poke(0.U)
      dut.io.valid.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      val expected = mutable.Queue.fill[Option[BigInt]](1)(None)
      var inputIndex = 0
      var lastResult = BigInt(0)
      var cycle = 0

      while (inputIndex < inputs.length || expected.exists(_.nonEmpty)) {
        val launch = inputIndex < inputs.length && (cycle % 7 != 2) && (cycle % 11 != 5)
        val launched = if (launch) {
          val (a, b, c) = inputs(inputIndex)
          dut.io.a.poke(a.U)
          dut.io.b.poke(b.U)
          dut.io.c.poke(c.U)
          dut.io.valid.poke(true.B)
          inputIndex += 1
          Some(reference(a, b, c))
        } else {
          dut.io.valid.poke(false.B)
          None
        }

        expected.enqueue(launched)
        dut.clock.step()

        expected.dequeue() match {
          case Some(value) =>
            dut.io.result.expect(value.U)
            lastResult = value
          case None =>
            dut.io.result.expect(lastResult.U)
        }
        cycle += 1
      }
    }
  }
}
