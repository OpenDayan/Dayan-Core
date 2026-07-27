package rvtng.neovec.cvt

import chisel3._
import chisel3.util._
import hardfloat._
import hardfloat.consts._

class CvtIO(inWidth: Int, outWidth: Int) extends Bundle {
  val in   = Input(UInt(inWidth.W))
  val mode = Input(UInt(3.W))
  val func = Input(UInt(3.W))
  val out  = Output(UInt(outWidth.W))
}

object CvtUtils {
  def signedSaturate(in: UInt, outWidth: Int): UInt = {
    require(in.getWidth > outWidth)
    val inS = in.asSInt
    val max = ((BigInt(1) << (outWidth - 1)) - 1).S(in.getWidth.W)
    val min = (-(BigInt(1) << (outWidth - 1))).S(in.getWidth.W)
    Mux(inS > max, max.asUInt(outWidth - 1, 0),
      Mux(inS < min, min.asUInt(outWidth - 1, 0), in(outWidth - 1, 0)))
  }

  def signExtend(in: UInt, outWidth: Int): UInt = {
    require(in.getWidth < outWidth)
    Cat(Fill(outWidth - in.getWidth, in(in.getWidth - 1)), in)
  }

  def sIntToFN(in: UInt, intWidth: Int, expWidth: Int, sigWidth: Int, mode: UInt): UInt = {
    val cvt = Module(new INToRecFN(intWidth, expWidth, sigWidth))
    cvt.io.signedIn := true.B
    cvt.io.in := in
    cvt.io.roundingMode := mode
    cvt.io.detectTininess := tininess_afterRounding
    fNFromRecFN(expWidth, sigWidth, cvt.io.out)
  }

  def uIntToFN(in: UInt, intWidth: Int, expWidth: Int, sigWidth: Int, mode: UInt): UInt = {
    val cvt = Module(new INToRecFN(intWidth, expWidth, sigWidth))
    cvt.io.signedIn := false.B
    cvt.io.in := in
    cvt.io.roundingMode := mode
    cvt.io.detectTininess := tininess_afterRounding
    fNFromRecFN(expWidth, sigWidth, cvt.io.out)
  }

  def fnToSInt(in: UInt, expWidth: Int, sigWidth: Int, intWidth: Int, mode: UInt): UInt = {
    val cvt = Module(new RecFNToIN(expWidth, sigWidth, intWidth))
    cvt.io.in := recFNFromFN(expWidth, sigWidth, in)
    cvt.io.roundingMode := mode
    cvt.io.signedOut := true.B
    cvt.io.out.asUInt
  }

  def fnToFN(
      in: UInt,
      inExpWidth: Int,
      inSigWidth: Int,
      outExpWidth: Int,
      outSigWidth: Int,
      mode: UInt
  ): UInt = {
    val cvt = Module(new RecFNToRecFN(inExpWidth, inSigWidth, outExpWidth, outSigWidth))
    cvt.io.in := recFNFromFN(inExpWidth, inSigWidth, in)
    cvt.io.roundingMode := mode
    cvt.io.detectTininess := tininess_afterRounding
    fNFromRecFN(outExpWidth, outSigWidth, cvt.io.out)
  }

  def roundIncrement(truncated: UInt, guard: Bool, sticky: Bool, sign: Bool, mode: UInt): UInt = {
    val inexact = guard || sticky
    val lsb = truncated(0)
    val increment = MuxLookup(mode, false.B)(Seq(
      round_near_even   -> (guard && (sticky || lsb)),
      round_minMag      -> false.B,
      round_min         -> (sign && inexact),
      round_max         -> (!sign && inexact),
      round_near_maxMag -> guard
    ))
    val rounded = Cat(0.U(1.W), truncated) + increment.asUInt
    Mux(mode === round_odd && inexact, Cat(0.U(1.W), truncated | 1.U), rounded)
  }

  def roundedShiftRight(in: UInt, shamt: UInt, outWidth: Int, sign: Bool, mode: UInt): UInt = {
    val width = in.getWidth
    val shifted = Mux(shamt >= width.U, 0.U(width.W), in >> shamt)
    val guardShift = shamt - 1.U
    val guard = shamt =/= 0.U && shamt <= width.U && ((in >> guardShift)(0))
    val stickyMask = (1.U(width.W) << guardShift) - 1.U
    val sticky = shamt > 1.U && Mux(shamt > width.U, in.orR, (in & stickyMask).orR)
    roundIncrement(shifted(outWidth - 1, 0), guard, sticky, sign, mode)
  }

  private def normalizedBF16ExponentAndSig(in: UInt): (SInt, UInt) = {
    val exp = in(14, 7)
    val frac = in(6, 0)
    val subnormalShift = PriorityEncoder(Reverse(frac)) + 1.U
    val subnormalSig = (Cat(0.U(1.W), frac) << subnormalShift)(7, 0)
    val normalExp = exp.zext - 127.S
    val subnormalExp = -126.S - subnormalShift.zext
    (Mux(exp === 0.U, subnormalExp, normalExp), Mux(exp === 0.U, subnormalSig, Cat(1.U(1.W), frac)))
  }

  private def maxScaleForBF16(in: UInt): SInt = {
    val exp = in(14, 7)
    val frac = in(6, 0)
    val isFiniteNonzero = exp =/= "hff".U && (exp =/= 0.U || frac =/= 0.U)
    val (unbiasedExp, sig) = normalizedBF16ExponentAndSig(in)
    val needsMoreScale = sig > "he0".U
    Mux(isFiniteNonzero, unbiasedExp - Mux(needsMoreScale, 7.S, 8.S), -128.S)
  }

  def s4ToFP8E4M3(in: UInt): UInt = {
    MuxLookup(in, 0.U(8.W))(Seq(
      "h1".U -> "h38".U(8.W),
      "h2".U -> "h40".U(8.W),
      "h3".U -> "h44".U(8.W),
      "h4".U -> "h48".U(8.W),
      "h5".U -> "h4a".U(8.W),
      "h6".U -> "h4c".U(8.W),
      "h7".U -> "h4e".U(8.W),
      "h8".U -> "hd0".U(8.W),
      "h9".U -> "hce".U(8.W),
      "ha".U -> "hcc".U(8.W),
      "hb".U -> "hca".U(8.W),
      "hc".U -> "hc8".U(8.W),
      "hd".U -> "hc4".U(8.W),
      "he".U -> "hc0".U(8.W),
      "hf".U -> "hb8".U(8.W)
    ))
  }

  def u4ToFP8E4M3(in: UInt): UInt = {
    MuxLookup(in, 0.U(8.W))(Seq(
      "h1".U -> "h38".U(8.W),
      "h2".U -> "h40".U(8.W),
      "h3".U -> "h44".U(8.W),
      "h4".U -> "h48".U(8.W),
      "h5".U -> "h4a".U(8.W),
      "h6".U -> "h4c".U(8.W),
      "h7".U -> "h4e".U(8.W),
      "h8".U -> "h50".U(8.W),
      "h9".U -> "h51".U(8.W),
      "ha".U -> "h52".U(8.W),
      "hb".U -> "h53".U(8.W),
      "hc".U -> "h54".U(8.W),
      "hd".U -> "h55".U(8.W),
      "he".U -> "h56".U(8.W),
      "hf".U -> "h57".U(8.W)
    ))
  }
}

class CvtS32_FP32 extends Module {
  val io = IO(new CvtIO(32, 32))
  io.out := CvtUtils.sIntToFN(io.in, 32, 8, 24, io.mode)
}

class CvtFP32_S32 extends Module {
  val io = IO(new CvtIO(32, 32))
  io.out := CvtUtils.fnToSInt(io.in, 8, 24, 32, io.mode)
}

class CvtS32_S16 extends Module {
  val io = IO(new CvtIO(32, 16))
  io.out := CvtUtils.signedSaturate(io.in, 16)
}

class CvtFP32_BF16 extends Module {
  val io = IO(new CvtIO(32, 16))
  val converted = CvtUtils.fnToFN(io.in, 8, 24, 8, 8, io.mode)
  val isNaN = io.in(30, 23).andR && io.in(22, 0).orR
  val quietPayload = io.in(22, 16) | "h40".U(7.W)
  io.out := Mux(isNaN, Cat(io.in(31), "hff".U(8.W), quietPayload), converted)
}

class CvtBF16_FP32 extends Module {
  val io = IO(new CvtIO(16, 32))
  io.out := Cat(io.in, 0.U(16.W))
}

class CvtFP32_FP16 extends Module {
  val io = IO(new CvtIO(32, 16))
  val converted = CvtUtils.fnToFN(io.in, 8, 24, 5, 11, io.mode)
  val isNaN = io.in(30, 23).andR && io.in(22, 0).orR
  val quietPayload = io.in(22, 13) | "h200".U(10.W)
  io.out := Mux(isNaN, Cat(io.in(31), "h1f".U(5.W), quietPayload), converted)
}

class CvtFP16_FP32 extends Module {
  val io = IO(new CvtIO(16, 32))
  val converted = CvtUtils.fnToFN(io.in, 5, 11, 8, 24, io.mode)
  val isNaN = io.in(14, 10).andR && io.in(9, 0).orR
  val quietPayload = (io.in(9, 0) << 13) | "h400000".U(23.W)
  io.out := Mux(isNaN, Cat(io.in(15), "hff".U(8.W), quietPayload), converted)
}

class CvtS16_S32 extends Module {
  val io = IO(new CvtIO(16, 32))
  io.out := CvtUtils.signExtend(io.in, 32)
}

class CvtS16_S8 extends Module {
  val io = IO(new CvtIO(16, 8))
  io.out := CvtUtils.signedSaturate(io.in, 8)
}

class CvtS8_S16 extends Module {
  val io = IO(new CvtIO(8, 16))
  io.out := CvtUtils.signExtend(io.in, 16)
}

class CvtS8_BF16 extends Module {
  val io = IO(new CvtIO(8, 16))
  io.out := CvtUtils.sIntToFN(io.in, 8, 8, 8, io.mode)
}

class CvtU8_BF16 extends Module {
  val io = IO(new CvtIO(8, 16))
  io.out := CvtUtils.uIntToFN(io.in, 8, 8, 8, io.mode)
}

class CvtS4_FP8E4M3 extends Module {
  val io = IO(new CvtIO(4, 8))
  io.out := CvtUtils.s4ToFP8E4M3(io.in)
}

class CvtU4_FP8E4M3 extends Module {
  val io = IO(new CvtIO(4, 8))
  io.out := CvtUtils.u4ToFP8E4M3(io.in)
}
