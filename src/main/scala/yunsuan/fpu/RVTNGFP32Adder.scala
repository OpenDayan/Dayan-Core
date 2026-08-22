package yunsuan.fpu

import chisel3._
import chisel3.util._
import yunsuan.vector.{ClosePathF32WidenF16MixedPipeline, FarPathF32WidenF16MixedPipeline}

/** Public adapter around YunSuan's package-private F32/F16 shared adder. */
class RVTNGF16F32Adder extends Module {
  val io = IO(new Bundle {
    val fire = Input(Bool())
    val a = Input(UInt(32.W))
    val b = Input(UInt(32.W))
    val isFP32 = Input(Bool())
    val sub = Input(Bool())
    val roundingMode = Input(UInt(3.W))
    val result = Output(UInt(32.W))
    val exceptionFlags = Output(UInt(5.W))
  })

  private val core = Module(
    new FloatAdderF32F16MixedPipeline(
      is_print = false,
      hasMinMaxCompare = false
    )
  )
  core.io.fire := io.fire
  core.io.fp_a := io.a
  core.io.fp_b := io.b
  core.io.is_sub := io.sub
  core.io.round_mode := io.roundingMode
  core.io.fp_format := io.isFP32
  core.io.op_code := 0.U
  core.io.fp_aIsFpCanonicalNAN := false.B
  core.io.fp_bIsFpCanonicalNAN := false.B

  io.result := core.io.fp_c
  io.exceptionFlags := core.io.fflags
}

/** FP32-only YunSuan adder pipeline.
  *
  * This keeps the optimized close/far paths from YunSuan's mixed adder, but
  * removes its format selection, FP16 expansion, and FP16 result packing. The
  * close/far and special-case candidates are registered separately so the
  * final selection stays out of YunSuan's normalization and rounding stage.
  */
class RVTNGFP32Adder extends Module {
  val io = IO(new Bundle {
    val a = Input(UInt(32.W))
    val b = Input(UInt(32.W))
    val sub = Input(Bool())
    val roundingMode = Input(UInt(3.W))
    val result = Output(UInt(32.W))
    val exceptionFlags = Output(UInt(5.W))
  })

  private val significandWidth = 24

  private val effectiveSubtract = io.a(31) ^ io.sub ^ io.b(31)
  private val farPath = Module(new FarPathF32WidenF16MixedPipeline(
    is_print = false,
    hasMinMaxCompare = false
  ))
  farPath.io.fire := true.B
  farPath.io.fp_a := io.a
  farPath.io.fp_b := io.b
  farPath.io.is_sub := io.sub
  farPath.io.round_mode := io.roundingMode
  farPath.io.res_is_f32 := true.B

  private val closePath = Module(new ClosePathF32WidenF16MixedPipeline(
    is_print = false,
    hasMinMaxCompare = false
  ))
  closePath.io.fire := true.B
  closePath.io.fp_a := io.a
  closePath.io.fp_b := io.b
  closePath.io.round_mode := io.roundingMode
  closePath.res_is_f32 := true.B

  private val aFractionNonZero = io.a(22, 0).orR
  private val bFractionNonZero = io.b(22, 0).orR
  private val aExponent = io.a(30, 23)
  private val bExponent = io.b(30, 23)
  private val aExponentZero = !aExponent.orR
  private val bExponentZero = !bExponent.orR
  private val aExponentOnes = aExponent.andR
  private val bExponentOnes = bExponent.andR
  private val aIsNaN = aExponentOnes && aFractionNonZero
  private val bIsNaN = bExponentOnes && bFractionNonZero
  private val aIsSignalingNaN = aIsNaN && !io.a(significandWidth - 2)
  private val bIsSignalingNaN = bIsNaN && !io.b(significandWidth - 2)
  private val aIsInfinite = aExponentOnes && !aFractionNonZero
  private val bIsInfinite = bExponentOnes && !bFractionNonZero
  private val aIsZero = aExponentZero && !aFractionNonZero
  private val bIsZero = bExponentZero && !bFractionNonZero

  private val exponentDifference = farPath.io.absEaSubEb
  private val useFarPath =
    !effectiveSubtract ||
      (effectiveSubtract && exponentDifference(exponentDifference.getWidth - 1, 1).orR) ||
      (exponentDifference === 1.U && (aExponentZero ^ bExponentZero))
  private val useFarPathReg = RegNext(useFarPath)

  private val invalid =
    aIsSignalingNaN || bIsSignalingNaN ||
      (effectiveSubtract && aIsInfinite && bIsInfinite)
  private val special = aIsNaN || bIsNaN || aIsInfinite || bIsInfinite || aIsZero || bIsZero
  private val invalidReg = RegNext(invalid)
  private val specialReg = RegNext(special)
  private val exceptionFlags = Mux(
    invalidReg,
    "b10000".U,
    Mux(specialReg, 0.U, Mux(useFarPathReg, farPath.io.fflags, closePath.io.fflags))
  )

  private val roundToNegative = io.roundingMode === "b010".U && effectiveSubtract
  private val resultNegative = io.a(31) && !effectiveSubtract
  private val zeroZeroResult = Cat(
    RegNext(roundToNegative || resultNegative),
    0.U(31.W)
  )
  private val zeroAResult = RegNext(Cat(io.sub ^ io.b(31), io.b(30, 0)))
  private val zeroBResult = RegNext(io.a)
  private val canonicalNaN = "h7fc00000".U(32.W)
  private val infiniteSign = Mux(aIsInfinite, io.a(31), io.sub ^ io.b(31))
  private val infiniteResult = Cat(RegNext(infiniteSign), "hff".U(8.W), 0.U(23.W))
  private val normalResult = Mux(useFarPathReg, farPath.io.fp_c, closePath.io.fp_c)

  private val nanResultReg = RegNext(aIsNaN || bIsNaN ||
    (effectiveSubtract && aIsInfinite && bIsInfinite))
  private val infiniteResultReg = RegNext(aIsInfinite || bIsInfinite)
  private val bothZeroReg = RegNext(aIsZero && bIsZero)
  private val aZeroReg = RegNext(aIsZero)
  private val bZeroReg = RegNext(bIsZero)

  private val specialResult = MuxCase(canonicalNaN, Seq(
    nanResultReg -> canonicalNaN,
    infiniteResultReg -> infiniteResult,
    bothZeroReg -> zeroZeroResult,
    aZeroReg -> zeroAResult,
    bZeroReg -> zeroBResult
  ))

  private val resultCandidatesReg = RegNext(Cat(specialResult, normalResult))
  private val specialReg2 = RegNext(specialReg)
  io.result := Mux(specialReg2, resultCandidatesReg(63, 32), resultCandidatesReg(31, 0))
  io.exceptionFlags := RegNext(exceptionFlags)
}
