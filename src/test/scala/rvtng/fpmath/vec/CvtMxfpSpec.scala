package rvtng.fpmath.vec

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

class CvtMxfpSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "shared BF16 to MXFP conversion"

  private val fp4Magnitudes = Vector(0.0, 0.5, 1.0, 1.5, 2.0, 3.0, 4.0, 6.0)
  private val fp8Magnitudes = Vector.tabulate(127) { bits =>
    val exp = bits >> 3
    val frac = bits & 7
    if (exp == 0) Math.scalb(frac.toDouble, -9)
    else Math.scalb(1.0 + frac / 8.0, exp - 7)
  }

  private def pack(values: Seq[Int], width: Int): BigInt =
    values.zipWithIndex.foldLeft(BigInt(0)) { case (bits, (value, lane)) =>
      bits | (BigInt(value) << (width * lane))
    }

  private def magnitude(bits: Int): Double =
    java.lang.Float.intBitsToFloat((bits & 0x7fff) << 16).toDouble

  // Choose the smallest scale that contains all finite normal inputs, then
  // search the representable value set. This does not mirror the RTL's
  // exponent/threshold arithmetic or mantissa slicing.
  private def reference(input: Vector[Int], fp4: Boolean): BigInt = {
    val values = if (fp4) fp4Magnitudes else fp8Magnitudes
    val finiteNormals = input.filter { bits =>
      val exp = (bits >> 7) & 255
      exp != 0 && exp != 255
    }
    val scale = if (finiteNormals.isEmpty) 127 else {
      val max = finiteNormals.map(magnitude).max
      (0 to 254).find(code => max <= Math.scalb(values.last, code - 127)).get
    }
    val width = if (fp4) 4 else 8
    val output = input.map { bits =>
      val exp = (bits >> 7) & 255
      val sign = (bits >> 15) << (width - 1)
      val encodedMagnitude = if (exp == 0) 0
      else if (exp == 255) {
        if (!fp4 && (bits & 127) != 0) 127 else values.size - 1
      } else {
        val scaled = Math.scalb(magnitude(bits), 127 - scale)
        values.lastIndexWhere(_ <= scaled)
      }
      sign | encodedMagnitude
    }
    (BigInt(scale) << 256) | pack(output, width)
  }

  it should "match a value-set reference for both formats across all BF16 encodings" in {
    simulate(new CvtBF16_MXFP) { dut =>
      val pending = scala.collection.mutable.Queue.fill[Option[BigInt]](
        CvtLatency.BF16ToMXFP - 1)(None)
      var lastOutput = Option.empty[BigInt]
      var cycle = 0

      def tick(input: Vector[Int], fp4: Boolean, enable: Boolean = true): Unit = {
        dut.enable.poke(enable.B)
        dut.io.in.poke(pack(input, 16).U)
        dut.io.func.poke((if (fp4) 1 else 0).U)
        dut.io.mode.poke((cycle % 5).U)
        pending.enqueue(if (enable) Some(reference(input, fp4)) else None)
        dut.clock.step()
        pending.dequeue().foreach(expected => lastOutput = Some(expected))
        lastOutput.foreach(expected => dut.io.out.expect(expected.U, s"cycle=$cycle"))
        cycle += 1
      }

      // Every BF16 encoding in both formats, alternating format every cycle.
      for (base <- 0 until 65536 by 32; fp4 <- Seq(false, true)) {
        tick(Vector.tabulate(32)(base + _), fp4)
      }

      // Exercise scale selection at both significand thresholds, every max
      // lane, the E8M0 lower clamp, and blocks without any finite normal.
      val special = Vector(0, 0x8000, 1, 0x807f, 0x7f80, 0xff80, 0x7fc1, 0xffc1)
      for (fp4 <- Seq(false, true)) {
        tick(Vector.fill(32)(0), fp4)
        tick(Vector.tabulate(32)(lane => special(lane % special.size)), fp4)
        for (maximum <- Seq(0x0080, 0x00ff, 0x3fc0, 0x3fc1, 0x3fe0, 0x3fe1, 0x7f7f);
             lane <- 0 until 32) {
          tick(Vector.fill(32)(0).updated(lane, maximum | ((lane & 1) << 15)), fp4)
          tick(Vector.fill(32)(0x7f7f), !fp4, enable = false)
        }
      }

      // A fixed maximum allows smaller lanes to cover target normal/subnormal
      // transitions and discarded mantissa bits at every source exponent.
      val fractions = Vector(0, 1, 0x3f, 0x40, 0x41, 0x5f, 0x60, 0x61, 0x7f)
      for (exp <- 0 until 256; fp4 <- Seq(false, true)) {
        val input = Vector.tabulate(32) { lane =>
          (exp << 7) | fractions(lane % fractions.size) | ((lane & 1) << 15)
        }.updated(0, if (fp4) 0x40c0 else 0x43e0)
        tick(input, fp4)
      }

      val random = new scala.util.Random(0xbf1648L)
      for (block <- 0 until 512) {
        val input = Vector.fill(32)(random.nextInt(65536))
        tick(input, fp4 = (block & 1) != 0, enable = block % 7 != 0)
      }
      for (_ <- 0 until CvtLatency.BF16ToMXFP + 2) {
        tick(Vector.fill(32)(0), fp4 = false, enable = false)
      }
    }
  }

  it should "encode E2M1 values, truncation boundaries and signed special values" in {
    simulate(new CvtBF16_MXFP) { dut =>
      dut.enable.poke(true.B)
      dut.io.func.poke(1.U)
      // The maximum finite input is 6, so the shared scale is exactly one.
      val positive = Vector(
        0x0000, 0x3eff, 0x3f00, 0x3f7f, 0x3f80, 0x3fbf, 0x3fc0, 0x3fff,
        0x4000, 0x403f, 0x4040, 0x407f, 0x4080, 0x40c0, 0x7f80, 0x7fc1)
      val expected = Vector(0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 7, 7, 7)
      val input = positive ++ positive.map(_ | 0x8000)
      val output = (BigInt(127) << 256) | pack(expected ++ expected.map(_ | 8), 4)
      for (mode <- 0 to 4) {
        dut.io.mode.poke(mode.U)
        dut.io.in.poke(pack(input, 16).U)
        dut.clock.step(CvtLatency.BF16ToMXFP4)
        dut.io.out.expect(output.U)
      }
    }
  }
}
