package rvtng.fpmath.vec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecFPAddSubUnitSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "PipelinedF32AddSubUnit"

  private val u32Mask = BigInt("ffffffff", 16)

  private def floatBits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  private def fromBits(value: BigInt): Float =
    java.lang.Float.intBitsToFloat((value & u32Mask).toInt)

  private def isNaNBits(value: BigInt): Boolean =
    (value & BigInt("7f800000", 16)) == BigInt("7f800000", 16) &&
      (value & BigInt("007fffff", 16)) != 0

  it should "accept consecutive operations at its declared pipeline latency" in {
    val transactions = Seq(
      (false, floatBits(3.75f)),
      (true, floatBits(-0.75f))
    )
    simulate(new PipelinedF32AddSubUnit) { dut =>
      dut.inValid.poke(false.B)
      dut.inOp.poke(0.U)
      dut.a.poke(0.U)
      dut.b.poke(0.U)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      for (cycle <- 0 until transactions.length + PipelinedF32AddSubUnit.latency) {
        if (cycle < transactions.length) {
          dut.a.poke(floatBits(1.5f).U)
          dut.b.poke(floatBits(2.25f).U)
          dut.inOp.poke((if (transactions(cycle)._1) 1 else 0).U)
          dut.inValid.poke(true.B)
        } else {
          dut.inValid.poke(false.B)
        }

        dut.clock.step()
        val resultIndex = cycle - PipelinedF32AddSubUnit.latency + 1
        if (resultIndex >= 0 && resultIndex < transactions.length) {
          dut.outValid.expect(true.B)
          dut.c.expect(transactions(resultIndex)._2.U)
        } else {
          dut.outValid.expect(false.B)
        }
      }
    }
  }

  it should "preserve FP32 results across close, far, subnormal, and special operands" in {
    val directed = Seq(
      (BigInt("3f800000", 16), BigInt("3f800000", 16)),
      (BigInt("3f800001", 16), BigInt("3f800000", 16)),
      (BigInt("00800000", 16), BigInt("00000001", 16)),
      (BigInt("00000001", 16), BigInt("00000001", 16)),
      (BigInt("7f800000", 16), BigInt("ff800000", 16)),
      (BigInt("7fc12345", 16), BigInt("3f800000", 16)),
      (BigInt("80000000", 16), BigInt("00000000", 16))
    )
    val random = new scala.util.Random(0xadd5bL)
    val operands = directed ++ Seq.fill(256) {
      (BigInt(random.nextInt().toLong & 0xffffffffL),
        BigInt(random.nextInt().toLong & 0xffffffffL))
    }
    val transactions = operands.zipWithIndex.map { case ((a, b), index) =>
      val subtract = (index & 1) != 0
      val result = if (subtract) fromBits(a) - fromBits(b) else fromBits(a) + fromBits(b)
      (a, b, subtract, floatBits(result))
    }

    simulate(new PipelinedF32AddSubUnit) { dut =>
      dut.inValid.poke(false.B)
      dut.inOp.poke(0.U)
      dut.a.poke(0.U)
      dut.b.poke(0.U)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      for (cycle <- 0 until transactions.length + PipelinedF32AddSubUnit.latency) {
        if (cycle < transactions.length) {
          val (a, b, subtract, _) = transactions(cycle)
          dut.a.poke(a.U)
          dut.b.poke(b.U)
          dut.inOp.poke((if (subtract) 1 else 0).U)
          dut.inValid.poke(true.B)
        } else {
          dut.inValid.poke(false.B)
        }

        dut.clock.step()
        val resultIndex = cycle - PipelinedF32AddSubUnit.latency + 1
        if (resultIndex >= 0 && resultIndex < transactions.length) {
          dut.outValid.expect(true.B)
          val actual = dut.c.peek().litValue
          val expected = transactions(resultIndex)._4
          if (isNaNBits(expected)) {
            assert(isNaNBits(actual), f"transaction $resultIndex produced 0x$actual%08x")
          } else {
            assert(
              actual == expected,
              f"transaction $resultIndex expected 0x$expected%08x, got 0x$actual%08x"
            )
          }
        } else {
          dut.outValid.expect(false.B)
        }
      }
    }
  }
}
