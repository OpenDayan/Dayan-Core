package rvtng.utils

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.sfu.{LUTGenerator, SFUConfig, SpecialFunctionUnit}

import scala.util.Random

class DayanFastERUSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "DayanFastERU"

  private val Exp2MaxRelativeError = 6.5e-2
  private val RcpMaxRelativeError = 2.0e-3
  private val LegacyMaxRelativeError = 3.0e-7

  private case class ErrorStats(
      sampleCount: Int,
      maxRelativeError: Double,
      meanRelativeError: Double,
      worstInput: Float,
      worstActual: Float,
      worstExpected: Float
  )

  private def floatBits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL)

  private def bitsFloat(value: BigInt): Float =
    java.lang.Float.intBitsToFloat((value & 0xffffffffL).toInt)

  private def relativeError(actual: Float, expected: Float): Double =
    math.abs(actual.toDouble - expected.toDouble) / math.abs(expected.toDouble)

  private def exp2Inputs: Vector[Float] = {
    val directed = Vector(
      -120.0f,
      -64.0f,
      -16.0f,
      -4.0f,
      -2.0f,
      -1.0f,
      -0.5f,
      -0.25f,
      0.0f,
      0.125f,
      0.5f,
      1.0f,
      2.0f,
      4.0f,
      64.0f,
      120.0f
    )
    val sweep = Vector.tabulate(4096) { index =>
      -120.0f + 240.0f * index.toFloat / 4095.0f
    }
    directed ++ sweep
  }

  private def rcpInputs: Vector[Float] = {
    val directed = Vector(
      java.lang.Math.scalb(1.0f, -120),
      java.lang.Math.scalb(-1.0f, -120),
      -1024.0f,
      -10.0f,
      -2.0f,
      -1.0f,
      -0.5f,
      -0.125f,
      0.125f,
      0.5f,
      1.0f,
      2.0f,
      10.0f,
      1024.0f,
      java.lang.Math.scalb(1.0f, 120),
      java.lang.Math.scalb(-1.0f, 120)
    )
    val random = new Random(0x455255L)
    val samples = Vector.tabulate(4096) { index =>
      val magnitude = java.lang.Math.scalb(1.0f + random.nextFloat(), random.nextInt(241) - 120)
      if ((index & 1) == 0) magnitude else -magnitude
    }
    directed ++ samples
  }

  private def measure(
      dut: DayanFastERU,
      functionId: Int,
      inputs: Vector[Float],
      reference: Float => Float
  ): ErrorStats = {
    require(inputs.length % 8 == 0)
    val batches = inputs.grouped(8).map(_.toVector).toVector

    dut.io.functionId.poke(functionId.U)
    dut.io.valid.poke(false.B)
    dut.io.fpIn.foreach(_.poke(0.U))
    dut.clock.step(DayanFastERU.Latency)
    dut.io.outValid.expect(false.B)

    var errorSum = 0.0
    var maxError = -1.0
    var worstInput = 0.0f
    var worstActual = 0.0f
    var worstExpected = 0.0f

    for (cycle <- 0 until batches.length + DayanFastERU.Latency) {
      if (cycle < batches.length) {
        dut.io.valid.poke(true.B)
        for (lane <- 0 until 8) {
          dut.io.fpIn(lane).poke(floatBits(batches(cycle)(lane)).U)
        }
      } else {
        dut.io.valid.poke(false.B)
      }

      dut.clock.step()
      val resultBatch = cycle - DayanFastERU.Latency + 1
      if (resultBatch >= 0 && resultBatch < batches.length) {
        dut.io.outValid.expect(true.B)
        for (lane <- 0 until 8) {
          val input = batches(resultBatch)(lane)
          val actual = bitsFloat(dut.io.out(lane).peek().litValue)
          val expected = reference(input)
          assert(
            java.lang.Float.isFinite(actual),
            f"function=$functionId input=$input%.8g produced non-finite result $actual%.8g"
          )
          val error = relativeError(actual, expected)
          errorSum += error
          if (error > maxError) {
            maxError = error
            worstInput = input
            worstActual = actual
            worstExpected = expected
          }
        }
      } else {
        dut.io.outValid.expect(false.B)
      }
    }

    ErrorStats(
      sampleCount = inputs.length,
      maxRelativeError = maxError,
      meanRelativeError = errorSum / inputs.length,
      worstInput = worstInput,
      worstActual = worstActual,
      worstExpected = worstExpected
    )
  }

  private def measureSpecialFunctionUnit(
      dut: SpecialFunctionUnit,
      opcode: Int,
      inputs: Vector[Float],
      reference: Float => Float
  ): ErrorStats = {
    val latency = SFUConfig.totalLatency(singleCycle = false)
    dut.io.opcode.poke(opcode.U)
    dut.io.input.poke(0.U)
    dut.io.valid_in.poke(false.B)
    dut.io.task_id.poke(0.U)
    dut.clock.step(latency)
    dut.io.valid_out.expect(false.B)

    var errorSum = 0.0
    var maxError = -1.0
    var worstInput = 0.0f
    var worstActual = 0.0f
    var worstExpected = 0.0f

    for (cycle <- 0 until inputs.length + latency) {
      if (cycle < inputs.length) {
        dut.io.input.poke(floatBits(inputs(cycle)).U)
        dut.io.task_id.poke((cycle & 0xff).U)
        dut.io.valid_in.poke(true.B)
      } else {
        dut.io.valid_in.poke(false.B)
      }

      dut.clock.step()
      val resultIndex = cycle - latency + 1
      if (resultIndex >= 0 && resultIndex < inputs.length) {
        dut.io.valid_out.expect(true.B)
        dut.io.task_id_out.expect((resultIndex & 0xff).U)
        val input = inputs(resultIndex)
        val actual = bitsFloat(dut.io.output.peek().litValue)
        val expected = reference(input)
        assert(
          java.lang.Float.isFinite(actual),
          f"legacy opcode=$opcode input=$input%.8g produced non-finite result $actual%.8g"
        )
        val error = relativeError(actual, expected)
        errorSum += error
        if (error > maxError) {
          maxError = error
          worstInput = input
          worstActual = actual
          worstExpected = expected
        }
      } else {
        dut.io.valid_out.expect(false.B)
      }
    }

    ErrorStats(
      sampleCount = inputs.length,
      maxRelativeError = maxError,
      meanRelativeError = errorSum / inputs.length,
      worstInput = worstInput,
      worstActual = worstActual,
      worstExpected = worstExpected
    )
  }

  it should "clear in-flight valid state on reset" in {
    simulate(new DayanFastERU) { dut =>
      dut.io.functionId.poke(DayanFastERU.Exp2Function.U)
      dut.io.fpIn.foreach(_.poke(floatBits(1.0f).U))
      dut.io.valid.poke(true.B)
      dut.clock.step(3)

      dut.reset.poke(true.B)
      dut.io.valid.poke(false.B)
      for (_ <- 0 to DayanFastERU.Latency) {
        dut.clock.step()
        dut.io.outValid.expect(false.B)
      }
      dut.reset.poke(false.B)
    }
  }

  it should "measure FP32 exp2 and reciprocal relative accuracy at full throughput" in {
    simulate(new DayanFastERU) { dut =>
      dut.reset.poke(false.B)

      val exp2Stats = measure(
        dut,
        DayanFastERU.Exp2Function,
        exp2Inputs,
        value => math.pow(2.0, value.toDouble).toFloat
      )
      val rcpStats = measure(
        dut,
        DayanFastERU.RcpFunction,
        rcpInputs,
        value => (1.0 / value.toDouble).toFloat
      )

      info(
        f"exp2: samples=${exp2Stats.sampleCount}, maxRel=${exp2Stats.maxRelativeError}%.6g, " +
          f"meanRel=${exp2Stats.meanRelativeError}%.6g, worst input=${exp2Stats.worstInput}%.8g, " +
          f"actual=${exp2Stats.worstActual}%.8g, expected=${exp2Stats.worstExpected}%.8g"
      )
      info(
        f"rcp: samples=${rcpStats.sampleCount}, maxRel=${rcpStats.maxRelativeError}%.6g, " +
          f"meanRel=${rcpStats.meanRelativeError}%.6g, worst input=${rcpStats.worstInput}%.8g, " +
          f"actual=${rcpStats.worstActual}%.8g, expected=${rcpStats.worstExpected}%.8g"
      )

      assert(
        exp2Stats.maxRelativeError <= Exp2MaxRelativeError,
        f"exp2 max relative error ${exp2Stats.maxRelativeError}%.6g exceeds $Exp2MaxRelativeError%.6g"
      )
      assert(
        rcpStats.maxRelativeError <= RcpMaxRelativeError,
        f"rcp max relative error ${rcpStats.maxRelativeError}%.6g exceeds $RcpMaxRelativeError%.6g"
      )
    }
  }

  it should "measure the legacy SpecialFunctionUnit on the same FP32 samples" in {
    simulate(new SpecialFunctionUnit) { dut =>
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      val exp2Stats = measureSpecialFunctionUnit(
        dut,
        LUTGenerator.OP_EXP2,
        exp2Inputs,
        value => math.pow(2.0, value.toDouble).toFloat
      )
      val rcpStats = measureSpecialFunctionUnit(
        dut,
        LUTGenerator.OP_RCP,
        rcpInputs,
        value => (1.0 / value.toDouble).toFloat
      )

      info(
        f"legacy exp2: samples=${exp2Stats.sampleCount}, maxRel=${exp2Stats.maxRelativeError}%.6g, " +
          f"meanRel=${exp2Stats.meanRelativeError}%.6g, worst input=${exp2Stats.worstInput}%.8g, " +
          f"actual=${exp2Stats.worstActual}%.8g, expected=${exp2Stats.worstExpected}%.8g"
      )
      info(
        f"legacy rcp: samples=${rcpStats.sampleCount}, maxRel=${rcpStats.maxRelativeError}%.6g, " +
          f"meanRel=${rcpStats.meanRelativeError}%.6g, worst input=${rcpStats.worstInput}%.8g, " +
          f"actual=${rcpStats.worstActual}%.8g, expected=${rcpStats.worstExpected}%.8g"
      )

      assert(
        exp2Stats.maxRelativeError <= LegacyMaxRelativeError,
        f"legacy exp2 max relative error ${exp2Stats.maxRelativeError}%.6g exceeds $LegacyMaxRelativeError%.6g"
      )
      assert(
        rcpStats.maxRelativeError <= LegacyMaxRelativeError,
        f"legacy rcp max relative error ${rcpStats.maxRelativeError}%.6g exceeds $LegacyMaxRelativeError%.6g"
      )
    }
  }
}
