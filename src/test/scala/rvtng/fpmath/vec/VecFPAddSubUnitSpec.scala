package rvtng.fpmath.vec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util.{Cat, ShiftRegister}
import hardfloat._
import org.scalatest.flatspec.AnyFlatSpec

private[vec] class FP32AddSubPrecisionHarness extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val subtract = Input(Bool())
    val roundingMode = Input(UInt(3.W))
    val a = Input(UInt(32.W))
    val b = Input(UInt(32.W))
    val outValid = Output(Bool())
    val actual = Output(UInt(32.W))
    val expected = Output(UInt(32.W))
  })

  private val dut = Module(new PipelinedF32AddSubUnit)
  dut.inValid := io.inValid
  dut.inOp := Cat(io.roundingMode, 0.U(1.W), io.subtract)
  dut.a := io.a
  dut.b := io.b
  io.outValid := dut.outValid
  io.actual := dut.c

  private val reference = Module(new AddRecFN(8, 24))
  reference.io.subOp := io.subtract
  reference.io.a := recFNFromFN(8, 24, io.a)
  reference.io.b := recFNFromFN(8, 24, io.b)
  reference.io.roundingMode := io.roundingMode
  reference.io.detectTininess := false.B
  io.expected := ShiftRegister(
    fNFromRecFN(8, 24, reference.io.out),
    PipelinedF32AddSubUnit.latency
  )
}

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

  it should "match HardFloat in every supported IEEE rounding mode" in {
    case class Transaction(a: BigInt, b: BigInt, subtract: Boolean, roundingMode: Int)

    val directed = Seq(
      (BigInt("3f800000", 16), BigInt("33800000", 16), false),
      (BigInt("3f800001", 16), BigInt("33800000", 16), false),
      (BigInt("00800000", 16), BigInt("007fffff", 16), true),
      (BigInt("007fffff", 16), BigInt("00000001", 16), false),
      (BigInt("00000001", 16), BigInt("00000001", 16), false),
      (BigInt("3f800001", 16), BigInt("3f800000", 16), true),
      (BigInt("7f7fffff", 16), BigInt("7f7fffff", 16), false),
      (BigInt("7f800000", 16), BigInt("ff800000", 16), false),
      (BigInt("7fa00001", 16), BigInt("3f800000", 16), false),
      (BigInt("80000000", 16), BigInt("00000000", 16), false)
    )
    val directedTransactions = for {
      roundingMode <- 0 until 5
      (a, b, subtract) <- directed
    } yield Transaction(a, b, subtract, roundingMode)

    val random = new scala.util.Random(0xf32addL)
    val randomTransactions = Seq.tabulate(4096) { index =>
      Transaction(
        BigInt(random.nextInt().toLong & 0xffffffffL),
        BigInt(random.nextInt().toLong & 0xffffffffL),
        subtract = (index & 1) != 0,
        roundingMode = index % 5
      )
    }
    val transactions = directedTransactions ++ randomTransactions

    simulate(new FP32AddSubPrecisionHarness) { dut =>
      dut.io.inValid.poke(false.B)
      dut.io.subtract.poke(false.B)
      dut.io.roundingMode.poke(0.U)
      dut.io.a.poke(0.U)
      dut.io.b.poke(0.U)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      for (cycle <- 0 until transactions.length + PipelinedF32AddSubUnit.latency) {
        if (cycle < transactions.length) {
          val transaction = transactions(cycle)
          dut.io.a.poke(transaction.a.U)
          dut.io.b.poke(transaction.b.U)
          dut.io.subtract.poke(transaction.subtract.B)
          dut.io.roundingMode.poke(transaction.roundingMode.U)
          dut.io.inValid.poke(true.B)
        } else {
          dut.io.inValid.poke(false.B)
        }

        dut.clock.step()
        val resultIndex = cycle - PipelinedF32AddSubUnit.latency + 1
        if (resultIndex >= 0 && resultIndex < transactions.length) {
          dut.io.outValid.expect(true.B)
          val actual = dut.io.actual.peek().litValue
          val expected = dut.io.expected.peek().litValue
          if (isNaNBits(expected)) {
            assert(isNaNBits(actual), f"transaction $resultIndex produced 0x$actual%08x")
          } else {
            assert(
              actual == expected,
              f"transaction $resultIndex expected 0x$expected%08x, got 0x$actual%08x"
            )
          }
        } else {
          dut.io.outValid.expect(false.B)
        }
      }
    }
  }
}
