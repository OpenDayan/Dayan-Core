package rvtng.fpmath.vec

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

object CvtLatency {
  // Cycles from sampling io.in to the corresponding io.out value.
  val Combinational = 0
  val PipelinedFloatLane = 2
  val BF16ToMXFP = 5
  val BF16ToMXFP8 = BF16ToMXFP
  val BF16ToMXFP4 = BF16ToMXFP
}

abstract class CvtUnit(inWidth: Int, outWidth: Int, val latency: Int) extends Module {
  val io = IO(new CvtIO(inWidth, outWidth))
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

  def bf16ScaleCandidate(in: UInt, isFP4: Bool = false.B): SInt = {
    val exp = in(14, 7)
    val frac = in(6, 0)
    val isFiniteNormal = exp =/= 0.U && exp =/= "hff".U
    // Smallest power-of-two scale that fits the unrounded magnitude:
    // E4M3 max = 1.75 * 2^8; E2M1 max = 1.5 * 2^2.
    val exceedsMaxSignificand = frac > Mux(isFP4, "h40".U, "h60".U)
    val scaleBias = Mux(isFP4, 129.S(9.W), 135.S(9.W))
    val candidate = exp.zext - (scaleBias - exceedsMaxSignificand.asUInt.zext)
    Mux(isFiniteNormal, candidate, -128.S(9.W))
  }

  def signedMax(values: Seq[SInt]): SInt = {
    require(values.nonEmpty)
    VecInit(values).reduceTree((a, b) => Mux(a > b, a, b))
  }

  def bf16MaxScaleToE8M0(maxScale: SInt, anyFiniteNormal: Bool): UInt = {
    val boundedScale = Mux(maxScale > 127.S(9.W), 127.S(9.W),
      Mux(maxScale < -127.S(9.W), -127.S(9.W), maxScale))
    val scale = Mux(anyFiniteNormal, boundedScale, 0.S(9.W))
    (scale + 127.S(9.W)).asUInt(7, 0)
  }

  // MXFP8 is optimized for inference throughput: fixed truncation, BF16
  // subnormals flushed to zero, and no runtime rounding-mode datapath.
  def bf16ToFP8E4M3(in: UInt, e8m0: UInt): UInt = {
    val sign = in(15)
    val exp = in(14, 7)
    val frac = in(6, 0)
    val isInf = exp === "hff".U && frac === 0.U
    val isNaN = exp === "hff".U && frac =/= 0.U
    val scaledExp = Cat(0.U(1.W), exp).asSInt - Cat(0.U(1.W), e8m0).asSInt

    val normalExp = scaledExp + 7.S(9.W)
    val normalFrac = frac(6, 4)
    val normalOverflow = scaledExp > 8.S || (scaledExp === 8.S && normalFrac.andR)
    val normalOut = Mux(normalOverflow,
      Cat(sign, "b1111110".U(7.W)),
      Cat(sign, normalExp.asUInt(3, 0), normalFrac))

    val sig = Cat(1.U(1.W), frac)
    val subnormalFrac = MuxCase(0.U(3.W), Seq(
      (scaledExp === -7.S) -> sig(7, 5),
      (scaledExp === -8.S) -> Cat(0.U(1.W), sig(7, 6)),
      (scaledExp === -9.S) -> 1.U(3.W)
    ))
    val subnormalOut = Cat(sign, 0.U(4.W), subnormalFrac)

    MuxCase(subnormalOut, Seq(
      (exp === 0.U) -> Cat(sign, 0.U(7.W)),
      isNaN -> Cat(sign, "b1111111".U(7.W)),
      (isInf || scaledExp > 8.S) -> Cat(sign, "b1111110".U(7.W)),
      (scaledExp >= -6.S) -> normalOut
    ))
  }

  // E2M1 magnitudes are 0, 0.5, 1, 1.5, 2, 3, 4, 6. As with MXFP8,
  // flush BF16 subnormals and truncate toward zero. E2M1 has no Inf/NaN
  // encoding, so both saturate to the signed maximum finite value.
  def bf16ToFP4E2M1(in: UInt, e8m0: UInt): UInt = {
    val sign = in(15)
    val exp = in(14, 7)
    val scaledExp = exp.zext - e8m0.zext
    val normalExp = scaledExp + 1.S(9.W)
    val magnitude = MuxCase(0.U(3.W), Seq(
      (exp === 0.U) -> 0.U(3.W),
      (exp === "hff".U || scaledExp > 2.S) -> 7.U(3.W),
      (scaledExp >= 0.S) -> Cat(normalExp.asUInt(1, 0), in(6)),
      (scaledExp === -1.S) -> 1.U(3.W)
    ))
    Cat(sign, magnitude)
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

class CvtS32_FP32 extends CvtUnit(32, 32, CvtLatency.Combinational) {
  io.out := CvtUtils.sIntToFN(io.in, 32, 8, 24, io.mode)
}

class CvtFP32_S32 extends CvtUnit(32, 32, CvtLatency.Combinational) {
  io.out := CvtUtils.fnToSInt(io.in, 8, 24, 32, io.mode)
}

class CvtS32_S16 extends CvtUnit(32, 16, CvtLatency.Combinational) {
  io.out := CvtUtils.signedSaturate(io.in, 16)
}

class CvtFP32_BF16 extends CvtUnit(32, 16, CvtLatency.Combinational) {
  val converted = CvtUtils.fnToFN(io.in, 8, 24, 8, 8, io.mode)
  val isNaN = io.in(30, 23).andR && io.in(22, 0).orR
  val quietPayload = io.in(22, 16) | "h40".U(7.W)
  io.out := Mux(isNaN, Cat(io.in(31), "hff".U(8.W), quietPayload), converted)
}

class CvtBF16_FP32 extends CvtUnit(16, 32, CvtLatency.Combinational) {
  io.out := Cat(io.in, 0.U(16.W))
}

class CvtFP32_FP16 extends CvtUnit(32, 16, CvtLatency.Combinational) {
  val converted = CvtUtils.fnToFN(io.in, 8, 24, 5, 11, io.mode)
  val isNaN = io.in(30, 23).andR && io.in(22, 0).orR
  val quietPayload = io.in(22, 13) | "h200".U(10.W)
  io.out := Mux(isNaN, Cat(io.in(31), "h1f".U(5.W), quietPayload), converted)
}

class CvtFP16_FP32 extends CvtUnit(16, 32, CvtLatency.Combinational) {
  val converted = CvtUtils.fnToFN(io.in, 5, 11, 8, 24, io.mode)
  val isNaN = io.in(14, 10).andR && io.in(9, 0).orR
  val quietPayload = (io.in(9, 0) << 13) | "h400000".U(23.W)
  io.out := Mux(isNaN, Cat(io.in(15), "hff".U(8.W), quietPayload), converted)
}

/** K32 conversion with a shared scale-reduction pipeline. func=0 selects
  * MXFP8 E4M3, func=1 selects MXFP4 E2M1; mode is ignored (fixed truncation).
  * Lane 0 occupies the least-significant byte/nibble. The E8M0 scale remains
  * in out(263, 256) for both formats; MXFP4 zero-fills out(255, 128).
  */
class CvtBF16_MXFP extends CvtUnit(32 * 16, 32 * 8 + 8, CvtLatency.BF16ToMXFP) {
  val enable = IO(Input(Bool()))

  private val in = io.in.asTypeOf(Vec(32, UInt(16.W)))
  private val isFP4 = io.func === 1.U
  private val s1Valid = RegNext(enable, false.B)
  private val s2Valid = RegNext(s1Valid, false.B)
  private val s3Valid = RegNext(s2Valid, false.B)
  private val s4Valid = RegNext(s3Valid, false.B)

  private val s1In = RegEnable(in, enable)
  private val s1IsFP4 = RegEnable(isFP4, enable)
  private val s1Candidates = RegEnable(
    VecInit(in.map(x => CvtUtils.bf16ScaleCandidate(x, isFP4))),
    enable
  )
  private val s1AnyFiniteNormal = RegEnable(
    VecInit(in.map { x =>
      x(14, 7) =/= 0.U && x(14, 7) =/= "hff".U
    }).asUInt.orR,
    enable
  )

  private val s2In = RegEnable(s1In, s1Valid)
  private val s2IsFP4 = RegEnable(s1IsFP4, s1Valid)
  private val s2GroupMax = RegEnable(
    VecInit.tabulate(8) { group =>
      CvtUtils.signedMax((0 until 4).map(lane => s1Candidates(group * 4 + lane)))
    },
    s1Valid
  )
  private val s2AnyFiniteNormal = RegEnable(s1AnyFiniteNormal, s1Valid)

  private val s3In = RegEnable(s2In, s2Valid)
  private val s3IsFP4 = RegEnable(s2IsFP4, s2Valid)
  private val s3MaxScale = RegEnable(CvtUtils.signedMax(s2GroupMax), s2Valid)
  private val s3AnyFiniteNormal = RegEnable(s2AnyFiniteNormal, s2Valid)

  private val s4In = RegEnable(s3In, s3Valid)
  private val s4IsFP4 = RegEnable(s3IsFP4, s3Valid)
  private val s4Scale = RegEnable(
    CvtUtils.bf16MaxScaleToE8M0(s3MaxScale, s3AnyFiniteNormal),
    s3Valid
  )

  private val fp8 = VecInit(s4In.map(x => CvtUtils.bf16ToFP8E4M3(x, s4Scale)))
  private val fp4 = VecInit(s4In.map(x => CvtUtils.bf16ToFP4E2M1(x, s4Scale)))
  private val payload = Mux(s4IsFP4, fp4.asUInt.pad(256), fp8.asUInt)
  io.out := RegEnable(Cat(s4Scale, payload), s4Valid)
}

// Retain the existing module name and MXFP8 func=0 interface for callers.
class CvtBF16_MXFP8 extends CvtBF16_MXFP

class CvtS16_S32 extends CvtUnit(16, 32, CvtLatency.Combinational) {
  io.out := CvtUtils.signExtend(io.in, 32)
}

class CvtS16_S8 extends CvtUnit(16, 8, CvtLatency.Combinational) {
  io.out := CvtUtils.signedSaturate(io.in, 8)
}

class CvtS8_S16 extends CvtUnit(8, 16, CvtLatency.Combinational) {
  io.out := CvtUtils.signExtend(io.in, 16)
}

class CvtS8_BF16 extends CvtUnit(8, 16, CvtLatency.Combinational) {
  io.out := CvtUtils.sIntToFN(io.in, 8, 8, 8, io.mode)
}

class CvtU8_BF16 extends CvtUnit(8, 16, CvtLatency.Combinational) {
  io.out := CvtUtils.uIntToFN(io.in, 8, 8, 8, io.mode)
}

class CvtS4_FP8E4M3 extends CvtUnit(4, 8, CvtLatency.Combinational) {
  io.out := CvtUtils.s4ToFP8E4M3(io.in)
}

class CvtU4_FP8E4M3 extends CvtUnit(4, 8, CvtLatency.Combinational) {
  io.out := CvtUtils.u4ToFP8E4M3(io.in)
}
