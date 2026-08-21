package rvtng.fpmath.vec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class PipelinedF16F32AddSubUnitSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "PipelinedF16F32AddSubUnit"

  private case class Transaction(
      isFP32: Boolean,
      subtract: Boolean,
      a: BigInt,
      b: BigInt,
      expected: BigInt
  )

  it should "interleave FP16 and FP32 operations at its declared latency" in {
    val transactions = Seq(
      Transaction(isFP32 = true, subtract = false, 0x3fc00000L, 0x40100000L, 0x40700000L),
      Transaction(isFP32 = false, subtract = false, 0x3e00, 0x4080, 0x4380),
      Transaction(isFP32 = true, subtract = true, 0x3fc00000L, 0x40100000L, 0xbf400000L),
      Transaction(isFP32 = false, subtract = true, 0x3e00, 0x4080, 0xba00)
    )

    simulate(new PipelinedF16F32AddSubUnit) { dut =>
      dut.inValid.poke(false.B)
      dut.isFP32.poke(false.B)
      dut.sub.poke(false.B)
      dut.roundingMode.poke(0.U)
      dut.a.poke(0.U)
      dut.b.poke(0.U)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      for (cycle <- 0 until transactions.length + PipelinedF16F32AddSubUnit.latency) {
        if (cycle < transactions.length) {
          val transaction = transactions(cycle)
          dut.inValid.poke(true.B)
          dut.isFP32.poke(transaction.isFP32.B)
          dut.sub.poke(transaction.subtract.B)
          dut.a.poke(transaction.a.U)
          dut.b.poke(transaction.b.U)
        } else {
          dut.inValid.poke(false.B)
        }

        dut.clock.step()
        val resultIndex = cycle - PipelinedF16F32AddSubUnit.latency + 1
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
}
