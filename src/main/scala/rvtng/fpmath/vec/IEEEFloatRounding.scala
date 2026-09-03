package rvtng.fpmath.vec

import chisel3._
import chisel3.util.{Cat, MuxLookup}
import hardfloat.consts._

private[vec] object IEEEFloatRounding {
  def inexact(guard: Bool, sticky: Bool): Bool = guard || sticky

  def shiftRightJam(in: UInt, distance: UInt): (UInt, Bool) = {
    require((1 << (distance.getWidth - 1)) < in.getWidth)
    var shifted = in
    var sticky = false.B
    for (stage <- 0 until distance.getWidth) {
      val amount = 1 << stage
      val shiftThisStage = distance(stage)
      sticky = sticky || (shiftThisStage && shifted(amount - 1, 0).orR)
      shifted = Mux(shiftThisStage, shifted >> amount, shifted)
    }
    (shifted, sticky)
  }

  def increment(
    sign: Bool,
    retainedLSB: Bool,
    guard: Bool,
    sticky: Bool,
    roundingMode: UInt
  ): Bool = {
    val discarded = inexact(guard, sticky)
    MuxLookup(roundingMode, false.B)(Seq(
      round_near_even -> (guard && (sticky || retainedLSB)),
      round_minMag -> false.B,
      round_min -> (sign && discarded),
      round_max -> (!sign && discarded),
      round_near_maxMag -> guard
    ))
  }

  def rounded(
    base: UInt,
    sign: Bool,
    guard: Bool,
    sticky: Bool,
    roundingMode: UInt
  ): UInt = {
    val discarded = inexact(guard, sticky)
    val incremented = base + increment(sign, base(0), guard, sticky, roundingMode)
    Mux(roundingMode === round_odd && discarded, base | 1.U, incremented)
  }

  def overflowToInf(sign: Bool, roundingMode: UInt): Bool =
    roundingMode === round_near_even ||
      roundingMode === round_near_maxMag ||
      (roundingMode === round_min && sign) ||
      (roundingMode === round_max && !sign)
}

/** Direct IEEE FP32-to-FP16 rounding and packing.
  *
  * FP32 values below exponent 102 cannot reach half of the minimum FP16
  * subnormal. Exponents 102 through 112 use the only variable-position
  * rounding required by the conversion; normal values round in place.
  */
private[vec] class FP32ToFP16Round extends Module {
  val io = IO(new Bundle {
    val in = Input(UInt(32.W))
    val roundingMode = Input(UInt(3.W))
    val out = Output(UInt(16.W))
  })

  private val sign = io.in(31)
  private val exponent = io.in(30, 23)
  private val fraction = io.in(22, 0)
  private val significand = Cat(1.U(1.W), fraction)
  private val isSpecial = exponent.andR
  private val isNaN = isSpecial && fraction.orR
  private val isInf = isSpecial && !fraction.orR

  private val halfExponent = exponent - 112.U
  private val normalBase = Cat(halfExponent(4, 0), fraction(22, 13))
  private val normalRounded = IEEEFloatRounding.rounded(
    normalBase,
    sign,
    fraction(12),
    fraction(11, 0).orR,
    io.roundingMode
  )

  private val isSubnormalRange = exponent >= 102.U && exponent <= 112.U
  private val subnormalDistance = (125.U - exponent)(4, 0)
  private val (subnormalWindow, subnormalSticky) =
    IEEEFloatRounding.shiftRightJam(significand, subnormalDistance)
  private val subnormalBase = Mux(isSubnormalRange, subnormalWindow(10, 1), 0.U)
  private val subnormalGuard = subnormalWindow(0)
  private val tinyInexact = exponent.orR || fraction.orR
  private val subnormalRounded = IEEEFloatRounding.rounded(
    subnormalBase.pad(15),
    sign,
    isSubnormalRange && subnormalGuard,
    Mux(isSubnormalRange, subnormalSticky, tinyInexact),
    io.roundingMode
  )

  private val overflowMagnitude = Mux(
    IEEEFloatRounding.overflowToInf(sign, io.roundingMode),
    "h7c00".U(15.W),
    "h7bff".U(15.W)
  )
  private val finiteMagnitude = Mux(
    exponent >= 143.U,
    overflowMagnitude,
    Mux(exponent >= 113.U, normalRounded, subnormalRounded)
  )
  private val quietNaNPayload = fraction(22, 13) | "h200".U(10.W)
  private val magnitude = Mux(
    isNaN,
    Cat("h1f".U(5.W), quietNaNPayload),
    Mux(isInf, "h7c00".U(15.W), finiteMagnitude)
  )
  io.out := Cat(sign, magnitude)
}

/** Direct IEEE packing for the exact 24x24-bit significand product. */
private[vec] class F32MulRoundToIEEE extends Module {
  val io = IO(new Bundle {
    val product = Input(UInt(48.W))
    val sExp = Input(SInt(10.W))
    val isNaN = Input(Bool())
    val isInf = Input(Bool())
    val isZero = Input(Bool())
    val invalidExc = Input(Bool())
    val sign = Input(Bool())
    val roundingMode = Input(UInt(3.W))
    val out = Output(UInt(32.W))
  })

  private val productMSB = io.product(47)
  private val normalizedExponent = Wire(SInt(11.W))
  normalizedExponent := io.sExp.pad(11) + productMSB.asUInt.zext - 129.S

  private val normalRetained = Mux(productMSB, io.product(47, 24), io.product(46, 23))
  private val normalGuard = Mux(productMSB, io.product(23), io.product(22))
  private val normalSticky = Mux(
    productMSB,
    io.product(22, 0).orR,
    io.product(21, 0).orR
  )
  private val normalExponentBits = normalizedExponent.asUInt(7, 0)
  private val normalBase = Cat(normalExponentBits, normalRetained(22, 0))
  private val normalRounded = IEEEFloatRounding.rounded(
    normalBase,
    io.sign,
    normalGuard,
    normalSticky,
    io.roundingMode
  )

  // In units of the minimum FP32 subnormal, product >> (153 - sExp)
  // is the truncated result. Only sExp 105 through 129 can round to a
  // nonzero subnormal; smaller exponents matter only for directed rounding.
  private val isSubnormalRange = io.sExp >= 105.S && io.sExp <= 129.S
  private val subnormalDistance = (152.S - io.sExp).asUInt(5, 0)
  private val (subnormalWindow, subnormalSticky) =
    IEEEFloatRounding.shiftRightJam(io.product, subnormalDistance)
  private val subnormalBase = Mux(isSubnormalRange, subnormalWindow(23, 1), 0.U)
  private val subnormalGuard = subnormalWindow(0)
  private val subnormalRounded = IEEEFloatRounding.rounded(
    subnormalBase.pad(31),
    io.sign,
    isSubnormalRange && subnormalGuard,
    Mux(isSubnormalRange, subnormalSticky, true.B),
    io.roundingMode
  )

  private val overflowMagnitude = Mux(
    IEEEFloatRounding.overflowToInf(io.sign, io.roundingMode),
    "h7f800000".U(31.W),
    "h7f7fffff".U(31.W)
  )
  private val finiteMagnitude = Mux(
    normalizedExponent >= 255.S,
    overflowMagnitude,
    Mux(normalizedExponent >= 1.S, normalRounded, subnormalRounded)
  )
  private val isNaNOut = io.invalidExc || io.isNaN
  private val magnitude = Mux(
    isNaNOut,
    "h7fc00000".U(31.W),
    Mux(io.isInf, "h7f800000".U(31.W), Mux(io.isZero, 0.U, finiteMagnitude))
  )
  io.out := Cat(Mux(isNaNOut, false.B, io.sign), magnitude)
}
