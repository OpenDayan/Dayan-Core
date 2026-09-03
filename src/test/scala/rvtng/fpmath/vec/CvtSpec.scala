package rvtng.fpmath.vec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util.Cat
import hardfloat._
import hardfloat.consts.tininess_afterRounding
import org.scalatest.flatspec.AnyFlatSpec

private class FP32ToFP16DifferentialHarness extends Module {
  val io = IO(new Bundle {
    val in = Input(UInt(32.W))
    val roundingMode = Input(UInt(3.W))
    val actual = Output(UInt(16.W))
    val reference = Output(UInt(16.W))
  })

  private val direct = Module(new FP32ToFP16Round)
  direct.io.in := io.in
  direct.io.roundingMode := io.roundingMode
  io.actual := direct.io.out

  private val hardFloat = Module(new RecFNToRecFN(8, 24, 5, 11))
  hardFloat.io.in := recFNFromFN(8, 24, io.in)
  hardFloat.io.roundingMode := io.roundingMode
  hardFloat.io.detectTininess := tininess_afterRounding
  private val converted = fNFromRecFN(5, 11, hardFloat.io.out)
  private val isNaN = io.in(30, 23).andR && io.in(22, 0).orR
  private val quietPayload = io.in(22, 13) | "h200".U(10.W)
  io.reference := Mux(
    isNaN,
    Cat(io.in(31), "h1f".U(5.W), quietPayload),
    converted
  )
}

class CvtSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "shared FP32/BF16 conversion"

  it should "preserve NaN sign and high payload bits while forcing quiet" in {
    simulate(new CvtFP32_BF16) { dut =>
      dut.io.mode.poke(0.U)
      dut.io.func.poke(0.U)

      Seq(
        BigInt("7f812345", 16) -> BigInt("7fc1", 16),
        BigInt("ff812345", 16) -> BigInt("ffc1", 16),
        BigInt("ffc54321", 16) -> BigInt("ffc5", 16),
        BigInt("3f808000", 16) -> BigInt("3f80", 16)
      ).foreach { case (input, expected) =>
        dut.io.in.poke(input.U)
        dut.io.out.expect(expected.U)
      }
    }
  }

  it should "match HardFloat for direct FP32-to-FP16 rounding" in {
    val roundingModes = Seq(0, 1, 2, 3, 4, 6)
    val boundaryFractions = Seq(
      BigInt(0), BigInt(1), BigInt("000fff", 16), BigInt("001000", 16),
      BigInt("001001", 16), BigInt("3fffff", 16), BigInt("7fefff", 16),
      BigInt("7fffff", 16)
    )
    val boundaryInputs = for {
      sign <- Seq(BigInt(0), BigInt(1))
      exponent <- 0 until 256
      fraction <- boundaryFractions
    } yield (sign << 31) | (BigInt(exponent) << 23) | fraction
    val random = new scala.util.Random(0xf3216L)
    val randomInputs = Seq.fill(32768)(BigInt(random.nextInt().toLong & 0xffffffffL))

    simulate(new FP32ToFP16DifferentialHarness) { dut =>
      (boundaryInputs ++ randomInputs).zipWithIndex.foreach { case (input, index) =>
        val mode = roundingModes(index % roundingModes.length)
        dut.io.in.poke(input.U)
        dut.io.roundingMode.poke(mode.U)
        val actual = dut.io.actual.peek().litValue
        val reference = dut.io.reference.peek().litValue
        assert(
          actual == reference,
          f"input 0x$input%08x mode=$mode expected 0x$reference%04x, got 0x$actual%04x"
        )
      }
    }
  }

  it should "convert one K32 BF16 block to MXFP8" in {
    simulate(new CvtBF16_MXFP8) { dut =>
      dut.enable.poke(true.B)
      dut.io.mode.poke(0.U)
      dut.io.func.poke(0.U)

      val input = Vector.fill(32)(BigInt("3f80", 16))
      dut.io.in.poke(input.zipWithIndex.foldLeft(BigInt(0)) {
        case (packed, (value, index)) => packed | (value << (16 * index))
      }.U)
      dut.clock.step(CvtLatency.BF16ToMXFP8)

      val output = dut.io.out.peek().litValue
      for (index <- 0 until 32) {
        assert(((output >> (8 * index)) & 0xff) == 0x78)
      }
      assert(((output >> 256) & 0xff) == 0x77)
    }
  }

  it should "apply MXFP8 truncation and special-value rules" in {
    simulate(new CvtBF16_MXFP8) { dut =>
      dut.enable.poke(true.B)
      dut.io.func.poke(0.U)

      def convert(input: Vector[BigInt], mode: Int): BigInt = {
        dut.io.in.poke(input.zipWithIndex.foldLeft(BigInt(0)) {
          case (packed, (value, index)) => packed | (value << (16 * index))
        }.U)
        dut.io.mode.poke(mode.U)
        dut.clock.step(CvtLatency.BF16ToMXFP8)
        dut.io.out.peek().litValue
      }

      val special = Vector(
        BigInt("43e0", 16), BigInt("c3e0", 16), BigInt("3f80", 16),
        BigInt("7f80", 16), BigInt("7fc1", 16)
      ) ++ Vector.fill(27)(BigInt(0))
      val specialOutput = convert(special, mode = 0)
      assert((specialOutput & 0xff) == 0x7e)
      assert(((specialOutput >> 8) & 0xff) == 0xfe)
      assert(((specialOutput >> 16) & 0xff) == 0x38)
      assert(((specialOutput >> 24) & 0xff) == 0x7e)
      assert(((specialOutput >> 32) & 0xff) == 0x7f)
      assert(((specialOutput >> 256) & 0xff) == 0x7f)
      assert(((convert(Vector.fill(32)(BigInt(0)), mode = 0) >> 256) & 0xff) == 0x7f)

      val ties = Vector.fill(32)(BigInt("3f88", 16))
      assert((convert(ties, mode = 0) & 0xff) == 0x78)
      assert((convert(ties, mode = 4) & 0xff) == 0x78)
    }
  }

  it should "accept one MXFP8 block every cycle" in {
    simulate(new CvtBF16_MXFP8) { dut =>
      dut.enable.poke(true.B)
      dut.io.mode.poke(0.U)
      dut.io.func.poke(0.U)

      val inputs = Vector(
        BigInt("3f80", 16) -> 0x77,
        BigInt("4000", 16) -> 0x78,
        BigInt("3f00", 16) -> 0x76,
        BigInt("4080", 16) -> 0x79
      )
      def pokeBlock(value: BigInt): Unit = {
        val packed = Vector.fill(32)(value).zipWithIndex.foldLeft(BigInt(0)) {
          case (bits, (lane, index)) => bits | (lane << (16 * index))
        }
        dut.io.in.poke(packed.U)
      }
      def expectBlock(scale: Int): Unit = {
        val output = dut.io.out.peek().litValue
        assert(((output >> 256) & 0xff) == scale)
        for (index <- 0 until 32) {
          assert(((output >> (8 * index)) & 0xff) == 0x78)
        }
      }

      inputs.zipWithIndex.foreach { case ((value, _), cycle) =>
        pokeBlock(value)
        dut.clock.step()
        if (cycle >= CvtLatency.BF16ToMXFP8 - 1) {
          expectBlock(inputs(cycle - CvtLatency.BF16ToMXFP8 + 1)._2)
        }
      }
      for (cycle <- 1 until CvtLatency.BF16ToMXFP8) {
        dut.clock.step()
        expectBlock(inputs(inputs.length - CvtLatency.BF16ToMXFP8 + cycle)._2)
      }
    }
  }
}
