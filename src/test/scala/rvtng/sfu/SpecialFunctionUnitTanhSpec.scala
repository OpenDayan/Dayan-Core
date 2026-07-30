package rvtng.sfu

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class SpecialFunctionUnitTanhSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "SpecialFunctionUnit TANH"

  private def floatBits(value: Float): Long =
    java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL

  private def bitsFloat(bits: BigInt): Float =
    java.lang.Float.intBitsToFloat((bits & 0xffffffffL).toInt)

  it should "handle special values and sustain one TANH result per cycle" in {
    val sweep = (-512 to 512).map(step => step.toFloat / 64.0f)
    val linearBoundary = java.lang.Math.scalb(1.0f, -12)
    val inputs = Seq(
      0x00000000L, // +0
      0x80000000L, // -0
      0x00000001L, // smallest positive subnormal
      0x80000001L, // smallest negative subnormal
      floatBits(1.0e-6f),
      floatBits(-1.0e-6f),
      floatBits(java.lang.Math.nextDown(linearBoundary)),
      floatBits(linearBoundary),
      floatBits(0.001f),
      floatBits(-0.001f)
    ) ++ sweep.map(floatBits) ++ Seq(
      floatBits(7.999f),
      floatBits(-7.999f),
      floatBits(java.lang.Math.nextDown(8.0f)),
      floatBits(8.0f),
      floatBits(-8.0f),
      floatBits(100.0f),
      floatBits(-100.0f),
      0x7f800000L, // +Inf
      0xff800000L, // -Inf
      0x7fc12345L  // NaN
    )

    simulate(new SpecialFunctionUnit()) { dut =>
      dut.io.opcode.poke(LUTGenerator.OP_TANH.U)
      dut.io.input.poke(0.U)
      dut.io.valid_in.poke(false.B)
      dut.io.task_id.poke(0.U)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      val latency = SFUConfig.totalLatency(singleCycle = false)
      var maxAbsError = 0.0f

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
          assert(outputValid, s"missing TANH result at cycle $cycle (latency $latency)")
          dut.io.task_id_out.expect((outputIndex & 0xff).U)

          val inputBits = inputs(outputIndex)
          val actualBits = dut.io.output.peek().litValue
          val input = java.lang.Float.intBitsToFloat(inputBits.toInt)
          val actual = bitsFloat(actualBits)

          if (input.isNaN) {
            assert(actual.isNaN, f"TANH NaN produced 0x$actualBits%08x")
          } else {
            val expected = math.tanh(input.toDouble).toFloat
            val absError = math.abs(actual - expected)
            maxAbsError = math.max(maxAbsError, absError)

            assert(
              absError <= 1.0e-4f,
              f"tanh($input%.8g): actual=$actual%.8g expected=$expected%.8g absError=$absError%.3g"
            )

            if (inputBits == 0x00000000L || inputBits == 0x80000000L ||
                inputBits == 0x00000001L || inputBits == 0x80000001L) {
              assert(actualBits == BigInt(inputBits),
                f"TANH must preserve tiny signed input 0x$inputBits%08x, got 0x$actualBits%08x")
            }
          }
        } else {
          assert(!outputValid, s"unexpected TANH result at cycle $cycle (latency $latency)")
        }
      }

      assert(maxAbsError <= 1.0e-4f)
    }
  }

  it should "support TANH in the combinational single-cycle configuration" in {
    simulate(new SpecialFunctionUnit(singleCycle = true)) { dut =>
      val input = -1.25f
      dut.reset.poke(false.B)
      dut.io.opcode.poke(LUTGenerator.OP_TANH.U)
      dut.io.input.poke(floatBits(input).U)
      dut.io.valid_in.poke(true.B)
      dut.io.task_id.poke(0x5a.U)

      dut.io.valid_out.expect(true.B)
      dut.io.task_id_out.expect(0x5a.U)
      val actual = bitsFloat(dut.io.output.peek().litValue)
      val expected = math.tanh(input.toDouble).toFloat
      assert(math.abs(actual - expected) <= 1.0e-4f)
    }
  }
}
