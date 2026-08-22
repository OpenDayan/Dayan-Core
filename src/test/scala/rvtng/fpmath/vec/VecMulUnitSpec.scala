package rvtng.fpmath.vec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecMulUnitSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "PipelinedF32MulUnit"

  private val u32Mask = BigInt("ffffffff", 16)

  private def floatBits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  private def fromBits(value: BigInt): Float =
    java.lang.Float.intBitsToFloat((value & u32Mask).toInt)

  private def isNaNBits(value: BigInt): Boolean =
    (value & BigInt("7f800000", 16)) == BigInt("7f800000", 16) &&
      (value & BigInt("007fffff", 16)) != 0

  it should "return FP32 products at the shared multiplier latency" in {
    simulate(new F32MulLane) { dut =>
      dut.inValid.poke(false.B)
      dut.inOp.poke(0.U)
      dut.a.poke(0.U)
      dut.b.poke(0.U)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      dut.a.poke(floatBits(1.5f).U)
      dut.b.poke(floatBits(-2.25f).U)
      dut.inValid.poke(true.B)
      dut.clock.step()
      dut.inValid.poke(false.B)
      dut.outValid.expect(false.B)

      for (_ <- 2 until PipelinedF32MulUnit.latency) {
        dut.clock.step()
        dut.outValid.expect(false.B)
      }
      dut.clock.step()
      dut.outValid.expect(true.B)
      dut.c.expect(floatBits(-3.375f).U)
    }
  }

  it should "share the pipelined datapath with unsigned and signed 24-bit products" in {
    simulate(new PipelinedF32MulUnit) { dut =>
      dut.inValid.poke(false.B)
      dut.mode.poke(PipelinedF32MulUnit.UInt24)
      dut.rm.poke(0.U)
      dut.a.poke(0.U)
      dut.b.poke(0.U)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      def issue(mode: UInt, a: BigInt, b: BigInt, expected: BigInt): Unit = {
        dut.mode.poke(mode)
        dut.a.poke(a.U)
        dut.b.poke(b.U)
        dut.inValid.poke(true.B)
        dut.clock.step()
        dut.inValid.poke(false.B)
        dut.outValid.expect(false.B)
        for (_ <- 2 until PipelinedF32MulUnit.latency) {
          dut.clock.step()
          dut.outValid.expect(false.B)
        }
        dut.clock.step()
        dut.outValid.expect(true.B)
        dut.result.expect((expected & 0xffffffffL).U)
        dut.clock.step()
        dut.outValid.expect(false.B)
      }

      issue(PipelinedF32MulUnit.UInt24, BigInt("00ffffff", 16), 2, BigInt("01fffffe", 16))
      issue(
        PipelinedF32MulUnit.UInt24,
        BigInt("00ffffff", 16),
        BigInt("00ffffff", 16),
        BigInt("00ffffff", 16) * BigInt("00ffffff", 16)
      )
      issue(PipelinedF32MulUnit.SInt24, BigInt("00fffffd", 16), 7, -21)
      issue(PipelinedF32MulUnit.SInt24, BigInt("00800000", 16), 3, -25165824)
      issue(PipelinedF32MulUnit.SInt24, BigInt("00ffffff", 16), BigInt("00800000", 16), 8388608)
    }
  }

  it should "preserve consecutive FP32 and 24-bit products through the split multiplier" in {
    case class Transaction(mode: Int, a: BigInt, b: BigInt, expected: BigInt)
    val random = new scala.util.Random(0xf32b007L)
    val mask24 = (BigInt(1) << 24) - 1
    def signed24(value: BigInt): BigInt =
      if (value.testBit(23)) value - (BigInt(1) << 24) else value

    val transactions = Seq.tabulate(384) { index =>
      val a = BigInt(random.nextInt().toLong & 0xffffffffL)
      val b = BigInt(random.nextInt().toLong & 0xffffffffL)
      index % 3 match {
        case 0 => Transaction(0, a, b, floatBits(fromBits(a) * fromBits(b)))
        case 1 =>
          val a24 = a & mask24
          val b24 = b & mask24
          Transaction(1, a24, b24, (a24 * b24) & u32Mask)
        case _ =>
          val a24 = a & mask24
          val b24 = b & mask24
          Transaction(2, a24, b24, (signed24(a24) * signed24(b24)) & u32Mask)
      }
    }

    simulate(new PipelinedF32MulUnit) { dut =>
      dut.inValid.poke(false.B)
      dut.mode.poke(PipelinedF32MulUnit.FP32)
      dut.rm.poke(0.U)
      dut.a.poke(0.U)
      dut.b.poke(0.U)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      for (cycle <- 0 until transactions.length + PipelinedF32MulUnit.latency) {
        if (cycle < transactions.length) {
          val transaction = transactions(cycle)
          dut.inValid.poke(true.B)
          dut.mode.poke(transaction.mode.U)
          dut.a.poke(transaction.a.U)
          dut.b.poke(transaction.b.U)
        } else {
          dut.inValid.poke(false.B)
        }

        dut.clock.step()
        val resultIndex = cycle - PipelinedF32MulUnit.latency + 1
        if (resultIndex >= 0 && resultIndex < transactions.length) {
          dut.outValid.expect(true.B)
          val actual = dut.result.peek().litValue
          val expected = transactions(resultIndex).expected
          if (transactions(resultIndex).mode == 0 && isNaNBits(expected)) {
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
