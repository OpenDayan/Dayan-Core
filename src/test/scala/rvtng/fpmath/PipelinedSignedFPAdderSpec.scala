package rvtng.fpmath

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import rvtng.fpmath.signedFP._

import scala.collection.mutable
import scala.util.Random

class PipelinedSignedFPAdderSpec
    extends AnyFlatSpec
    with rvtng.IsolatedChiselSim
    with Matchers {

  private val config = SignedFPAddConfig(lanes = 4)

  private def fp32Bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  private def signedFPFromFP32(bits: BigInt): (Int, BigInt) = {
    val sign = ((bits >> 31) & 1) != 0
    val exponent = ((bits >> 23) & 0xff).toInt
    val fraction = bits & 0x7fffff
    val signedExponent =
      if (exponent == 0 && fraction != 0) -125 else exponent + 1 - 127
    val magnitude = (if (exponent == 0) BigInt(0) else BigInt(1) << 23) | fraction
    (signedExponent, if (sign) -magnitude else magnitude)
  }

  private def expectedAdd(a: BigInt, b: BigInt): BigInt = {
    val aValue = java.lang.Float.intBitsToFloat(a.toInt)
    val bValue = java.lang.Float.intBitsToFloat(b.toInt)
    fp32Bits(aValue + bValue)
  }

  private def finiteFP32(random: Random): BigInt = {
    var bits = BigInt(random.nextInt() & 0xffffffffL)
    while (((bits >> 23) & 0xff) == 0xff) {
      bits = BigInt(random.nextInt() & 0xffffffffL)
    }
    if ((bits & 0x7fffffff) == 0) BigInt(0) else bits
  }

  behavior of "PipelinedSignedFPAdder"

  it should "match finite FP32 addition under continuous traffic and backpressure" in {
    val edgeCases = Seq(
      fp32Bits(1.0f) -> fp32Bits(-1.0f),
      fp32Bits(1.5f) -> fp32Bits(2.25f),
      BigInt("00000001", 16) -> BigInt("00000001", 16),
      BigInt("007fffff", 16) -> BigInt("00000001", 16),
      BigInt("7f7fffff", 16) -> BigInt("7f7fffff", 16),
      BigInt("ff7fffff", 16) -> BigInt("ff7fffff", 16),
      fp32Bits(1.0f) -> fp32Bits(java.lang.Math.scalb(1.0f, -24)),
      fp32Bits(-1.0f) -> fp32Bits(java.lang.Math.scalb(1.0f, -24))
    )
    val random = new Random(0x5eedL)
    val randomCases = Seq.fill(256)(finiteFP32(random) -> finiteFP32(random))
    val cases = edgeCases ++ randomCases
    val batches = cases.grouped(config.lanes).map { batch =>
      batch.padTo(config.lanes, BigInt(0) -> BigInt(0))
    }.toVector

    simulate(new PipelinedSignedFPAdder(config)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.in.bits.poke(0.U.asTypeOf(dut.io.in.bits))
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      val expected = mutable.Queue.empty[Seq[BigInt]]
      var inputIndex = 0
      var outputCount = 0
      var cycle = 0
      var firstInputCycle = -1
      var firstOutputValidCycle = -1

      while (outputCount < batches.size && cycle < 2000) {
        val outputReady = cycle % 7 != 3 && cycle % 11 != 5
        dut.io.out.ready.poke(outputReady.B)

        if (inputIndex < batches.size) {
          dut.io.in.valid.poke(true.B)
          batches(inputIndex).zipWithIndex.foreach { case ((a, b), lane) =>
            val (aExp, aFrac) = signedFPFromFP32(a)
            val (bExp, bFrac) = signedFPFromFP32(b)
            dut.io.in.bits.a(lane).exp.poke(aExp.S(config.inExpWidth.W))
            dut.io.in.bits.a(lane).frac.poke(aFrac.S(config.inSigWidth.W))
            dut.io.in.bits.b(lane).exp.poke(bExp.S(config.inExpWidth.W))
            dut.io.in.bits.b(lane).frac.poke(bFrac.S(config.inSigWidth.W))
          }
        } else {
          dut.io.in.valid.poke(false.B)
        }

        val inputFire = inputIndex < batches.size &&
          dut.io.in.ready.peek().litToBoolean
        val outputValid = dut.io.out.valid.peek().litToBoolean
        val outputFire = outputReady && outputValid

        if (outputValid && firstOutputValidCycle < 0) {
          firstOutputValidCycle = cycle
        }

        if (outputFire) {
          val observed = dut.io.out.bits.map(_.peek().litValue)
          observed shouldBe expected.dequeue()
          outputCount += 1
        }
        if (inputFire) {
          if (firstInputCycle < 0) {
            firstInputCycle = cycle
          }
          expected.enqueue(batches(inputIndex).map { case (a, b) => expectedAdd(a, b) })
          inputIndex += 1
        }

        dut.clock.step()
        cycle += 1
      }

      outputCount shouldBe batches.size
      expected shouldBe empty
      firstOutputValidCycle - firstInputCycle shouldBe 3
    }
  }
}
