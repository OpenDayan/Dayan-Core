package rvtng.sfu

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class SpecialFunctionUnitSqrtSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "SpecialFunctionUnit SQRT"

  private def floatBits(value: Float): Long =
    java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL

  private def bitsFloat(bits: BigInt): Float =
    java.lang.Float.intBitsToFloat((bits & 0xffffffffL).toInt)

  it should "handle the FP32 domain and sustain one SQRT result per cycle" in {
    val normalizedSweep = (128 until 512).map(step => step.toFloat / 256.0f)
    val inputs = Seq(
      0x00000000L, // +0
      0x80000000L, // -0
      0x00000001L, // positive subnormal: DAZ to +0
      0x80000001L, // negative subnormal: DAZ to -0
      0x007fffffL, // largest positive subnormal
      0x807fffffL, // largest negative subnormal
      floatBits(Float.MinPositiveValue),
      floatBits(java.lang.Math.scalb(1.0f, -100)),
      floatBits(java.lang.Math.scalb(1.0f, -50)),
      floatBits(java.lang.Math.scalb(1.0f, -20))
    ) ++ normalizedSweep.map(floatBits) ++ Seq(
      floatBits(2.0f),
      floatBits(3.0f),
      floatBits(4.0f),
      floatBits(16.0f),
      floatBits(1.0e10f),
      floatBits(Float.MaxValue),
      floatBits(-0.25f),
      floatBits(-1.0f),
      floatBits(-Float.MaxValue),
      0x7f800000L, // +Inf
      0xff800000L, // -Inf
      0x7fc12345L  // NaN
    )

    simulate(new SpecialFunctionUnit()) { dut =>
      dut.io.opcode.poke(LUTGenerator.OP_SQRT.U)
      dut.io.input.poke(0.U)
      dut.io.valid_in.poke(false.B)
      dut.io.task_id.poke(0.U)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      val latency = SFUConfig.totalLatency(singleCycle = false)
      var maxRelativeError = 0.0f

      for (cycle <- 0 until inputs.length + latency + 1) {
        if (cycle < inputs.length) {
          dut.io.input.poke(inputs(cycle).U)
          dut.io.task_id.poke((cycle & 0xff).U)
          dut.io.valid_in.poke(true.B)
        } else {
          dut.io.valid_in.poke(false.B)
        }

        dut.clock.step()

        val outputIndex = cycle - latency + 1
        val outputValid = dut.io.valid_out.peek().litToBoolean
        if (outputIndex >= 0 && outputIndex < inputs.length) {
          assert(outputValid, s"missing SQRT result at cycle $cycle (latency $latency)")
          dut.io.task_id_out.expect((outputIndex & 0xff).U)

          val inputBits = inputs(outputIndex)
          val actualBits = dut.io.output.peek().litValue
          val actual = bitsFloat(actualBits)
          val sign = (inputBits >>> 31) != 0
          val exponent = (inputBits >>> 23) & 0xff
          val mantissa = inputBits & 0x7fffffL
          val isZero = exponent == 0 && mantissa == 0
          val isDenorm = exponent == 0 && mantissa != 0
          val isInf = exponent == 0xff && mantissa == 0
          val isNaN = exponent == 0xff && mantissa != 0

          if (isNaN || (sign && !isZero && !isDenorm)) {
            assert(actual.isNaN, f"SQRT invalid input 0x$inputBits%08x produced 0x$actualBits%08x")
          } else if (isZero || isDenorm) {
            val expectedBits = if (sign) BigInt("80000000", 16) else BigInt(0)
            assert(actualBits == expectedBits,
              f"SQRT zero/DAZ input 0x$inputBits%08x produced 0x$actualBits%08x")
          } else if (isInf) {
            assert(actualBits == BigInt("7f800000", 16),
              f"SQRT(+Inf) produced 0x$actualBits%08x")
          } else {
            val input = java.lang.Float.intBitsToFloat(inputBits.toInt)
            val expected = math.sqrt(input.toDouble).toFloat
            val relativeError = math.abs((actual - expected) / expected)
            maxRelativeError = math.max(maxRelativeError, relativeError)
            assert(
              relativeError <= 1.0e-4f,
              f"sqrt($input%.8g): actual=$actual%.8g expected=$expected%.8g relError=$relativeError%.3g"
            )
          }
        } else {
          assert(!outputValid, s"unexpected SQRT result at cycle $cycle (latency $latency)")
        }
      }

      assert(maxRelativeError <= 1.0e-4f)
    }
  }

  it should "support SQRT in the combinational single-cycle configuration" in {
    simulate(new SpecialFunctionUnit(singleCycle = true)) { dut =>
      dut.reset.poke(false.B)
      dut.io.opcode.poke(LUTGenerator.OP_SQRT.U)
      dut.io.input.poke(floatBits(2.0f).U)
      dut.io.valid_in.poke(true.B)
      dut.io.task_id.poke(0x7f.U)

      dut.io.valid_out.expect(true.B)
      dut.io.task_id_out.expect(0x7f.U)
      val actual = bitsFloat(dut.io.output.peek().litValue)
      assert(math.abs(actual - math.sqrt(2.0).toFloat) <= 1.0e-4f)
    }
  }
}
