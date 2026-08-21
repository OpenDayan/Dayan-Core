package rvtng.fpmath.vec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class PipelinedF16F32MulUnitSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "PipelinedF16F32MulUnit"

  private case class Transaction(mode: Int, a: BigInt, b: BigInt, expected: BigInt)

  private def runTransactions(transactions: Seq[Transaction]): Unit = {
    simulate(new PipelinedF16F32MulUnit) { dut =>
      dut.inValid.poke(false.B)
      dut.mode.poke(PipelinedF16F32MulUnit.FP32)
      dut.roundingMode.poke(0.U)
      dut.a.poke(0.U)
      dut.b.poke(0.U)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      for (cycle <- 0 until transactions.length + PipelinedF16F32MulUnit.latency) {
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
        val resultIndex = cycle - PipelinedF16F32MulUnit.latency + 1
        if (resultIndex >= 0 && resultIndex < transactions.length) {
          dut.outValid.expect(true.B)
          dut.result.expect(transactions(resultIndex).expected.U)
          dut.exceptionFlags.expect(0.U)
        } else {
          dut.outValid.expect(false.B)
        }
      }
    }
  }

  it should "interleave floating-point and 25-bit integer products" in {
    val transactions = Seq(
      Transaction(0, 0x3fc00000L, 0xc0100000L, 0xc0580000L),
      Transaction(1, 0x3e00, 0xc080, 0xc2c0),
      Transaction(2, 0x1ffffff, 2, 0x03fffffe),
      Transaction(3, 0x1fffffd, 7, 0xffffffebL),
      Transaction(3, 0x1000000, 0x1ffffff, 0x01000000)
    )

    runTransactions(transactions)
  }

  it should "preserve all 25-bit products through radix-4 Booth recoding" in {
    val random = new scala.util.Random(0xb00725L)
    val mask25 = (BigInt(1) << 25) - 1
    val mask32 = (BigInt(1) << 32) - 1
    def signed25(value: BigInt): BigInt =
      if (value.testBit(24)) value - (BigInt(1) << 25) else value

    val transactions = Seq.tabulate(512) { index =>
      val a = BigInt(random.nextInt() & 0x1ffffff)
      val b = BigInt(random.nextInt() & 0x1ffffff)
      if ((index & 1) == 0) {
        Transaction(2, a, b, (a * b) & mask32)
      } else {
        Transaction(3, a, b, (signed25(a) * signed25(b)) & mask32)
      }
    } ++ Seq(
      Transaction(2, mask25, mask25, (mask25 * mask25) & mask32),
      Transaction(3, BigInt(1) << 24, BigInt(1) << 24, 0)
    )

    runTransactions(transactions)
  }
}
