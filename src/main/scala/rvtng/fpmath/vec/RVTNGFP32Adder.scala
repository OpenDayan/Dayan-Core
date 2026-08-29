package rvtng.fpmath.vec

import chisel3._
import chisel3.util._

private object FP32AdderShifts {
  def farRight(src: UInt, amount: UInt, subtract: Bool): UInt = {
    val stages = Wire(Vec(amount.getWidth + 1, UInt(src.getWidth.W)))
    stages(0) := src
    for (index <- 0 until amount.getWidth) {
      val distance = 1 << index
      stages(index + 1) := Mux(
        amount(index),
        Cat(Fill(distance, subtract), stages(index) >> distance),
        stages(index)
      )
    }
    stages.last
  }

  def closeLeft(src: UInt, amount: UInt): UInt = {
    val stages = Wire(Vec(amount.getWidth + 1, UInt(src.getWidth.W)))
    stages(0) := src
    for (stage <- 0 until amount.getWidth) {
      val index = amount.getWidth - 1 - stage
      stages(stage + 1) := Mux(
        amount(index),
        stages(stage) << (1 << index),
        stages(stage)
      )
    }
    stages.last
  }
}

/** FP32 add/subtract pipeline specialized from YunSuan's close/far design.
  *
  * S0 classifies both operands and prepares the close and far candidates.
  * S1 normalizes and rounds the selected arithmetic path.
  * S2 registers the normal/special result selection, and S3 registers the
  * final result and exception flags.
  */
class RVTNGFP32Adder extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val a = Input(UInt(32.W))
    val b = Input(UInt(32.W))
    val sub = Input(Bool())
    val roundingMode = Input(UInt(3.W))
    val outValid = Output(Bool())
    val result = Output(UInt(32.W))
    val exceptionFlags = Output(UInt(5.W))
  })

  // Valid always advances so bubbles clear; datapath registers use the
  // preceding stage's valid as a shared clock-gating enable.
  private val s1Valid = RegNext(io.inValid, false.B)
  private val s2Valid = RegNext(s1Valid, false.B)
  private val s3Valid = RegNext(s2Valid, false.B)
  io.outValid := s3Valid

  // --------------------------------------------------------------------------
  // S0: shared operand decode, classification, and path selection
  // --------------------------------------------------------------------------

  private val s0ASign = io.a(31)
  private val s0BSign = io.b(31)
  private val s0EffectiveBSign = s0BSign ^ io.sub
  private val s0EffectiveSubtract = s0ASign ^ s0EffectiveBSign
  private val s0AFraction = io.a(22, 0)
  private val s0BFraction = io.b(22, 0)
  private val s0AExponent = io.a(30, 23)
  private val s0BExponent = io.b(30, 23)
  private val s0AExponentNonZero = s0AExponent.orR
  private val s0BExponentNonZero = s0BExponent.orR
  private val s0AExponentOnes = s0AExponent.andR
  private val s0BExponentOnes = s0BExponent.andR
  private val s0AFractionNonZero = s0AFraction.orR
  private val s0BFractionNonZero = s0BFraction.orR
  private val s0ASignificand = Cat(s0AExponentNonZero, s0AFraction)
  private val s0BSignificand = Cat(s0BExponentNonZero, s0BFraction)

  private val s0AdjustedAExponent = Mux(
    s0AExponentNonZero,
    s0AExponent,
    1.U
  )
  private val s0AdjustedBExponent = Mux(
    s0BExponentNonZero,
    s0BExponent,
    1.U
  )
  private val s0AMinusBExponent =
    s0AdjustedAExponent - s0AdjustedBExponent
  private val s0BMinusAExponent =
    s0AdjustedBExponent - s0AdjustedAExponent
  private val s0BExponentGreater = s0BExponent > s0AExponent
  private val s0AbsExponentDifference = Mux(
    s0BExponentGreater,
    s0BMinusAExponent,
    s0AMinusBExponent
  )
  private val s0GreaterExponent = Mux(
    s0BExponentGreater,
    s0BExponent,
    s0AExponent
  )
  private val s0GreaterSignificand = Mux(
    s0BExponentGreater,
    s0BSignificand,
    s0ASignificand
  )
  private val s0SmallerSignificand = Mux(
    s0BExponentGreater,
    s0ASignificand,
    s0BSignificand
  )

  private val s0AIsNaN = s0AExponentOnes && s0AFractionNonZero
  private val s0BIsNaN = s0BExponentOnes && s0BFractionNonZero
  private val s0AIsSignalingNaN = s0AIsNaN && !s0AFraction(22)
  private val s0BIsSignalingNaN = s0BIsNaN && !s0BFraction(22)
  private val s0AIsInfinite = s0AExponentOnes && !s0AFractionNonZero
  private val s0BIsInfinite = s0BExponentOnes && !s0BFractionNonZero
  private val s0AIsZero = !s0AExponentNonZero && !s0AFractionNonZero
  private val s0BIsZero = !s0BExponentNonZero && !s0BFractionNonZero
  private val s0Invalid =
    s0AIsSignalingNaN || s0BIsSignalingNaN ||
      (s0EffectiveSubtract && s0AIsInfinite && s0BIsInfinite)
  private val s0Special =
    s0AIsNaN || s0BIsNaN ||
      s0AIsInfinite || s0BIsInfinite ||
      s0AIsZero || s0BIsZero
  private val s0UseFarPath =
    !s0EffectiveSubtract ||
      s0AbsExponentDifference(7, 1).orR ||
      (s0AbsExponentDifference === 1.U &&
        (!s0AExponentNonZero ^ !s0BExponentNonZero))

  private val s0RoundNearestEven = io.roundingMode === "b000".U
  private val s0RoundTowardZero = io.roundingMode === "b001".U
  private val s0RoundDown = io.roundingMode === "b010".U
  private val s0RoundUp = io.roundingMode === "b011".U
  private val s0RoundNearestMaxMagnitude = io.roundingMode === "b100".U

  // Shared S0 -> S1 control registers.
  private val s1EffectiveSubtract = RegEnable(s0EffectiveSubtract, io.inValid)
  private val s1UseFarPath = RegEnable(s0UseFarPath, io.inValid)
  private val s1Invalid = RegEnable(s0Invalid, io.inValid)
  private val s1Special = RegEnable(s0Special, io.inValid)
  private val s1RoundNearestEven = RegEnable(s0RoundNearestEven, io.inValid)
  private val s1RoundTowardZero = RegEnable(s0RoundTowardZero, io.inValid)
  private val s1RoundDown = RegEnable(s0RoundDown, io.inValid)
  private val s1RoundUp = RegEnable(s0RoundUp, io.inValid)
  private val s1RoundNearestMaxMagnitude = RegEnable(
    s0RoundNearestMaxMagnitude,
    io.inValid
  )

  // --------------------------------------------------------------------------
  // S0 far path: alignment, GRS generation, and split 25-bit additions
  // --------------------------------------------------------------------------

  private val s0FarExponent = Mux(
    s0EffectiveSubtract,
    s0GreaterExponent - 1.U,
    s0GreaterExponent
  )
  private val s0FarExponentPlusOne = s0FarExponent + 1.U
  private val s0FarAddendA = Mux(
    s0EffectiveSubtract,
    Cat(s0GreaterSignificand, 0.U),
    Cat(0.U, s0GreaterSignificand)
  )
  private val s0FarBShiftSource = Mux(
    s0EffectiveSubtract,
    Cat(~s0BSignificand, 1.U, Fill(27, 1.U)),
    Cat(0.U, s0BSignificand, 0.U(27.W))
  )
  private val s0FarShiftedB = FP32AdderShifts.farRight(
    s0FarBShiftSource,
    s0AMinusBExponent(4, 0),
    s0EffectiveSubtract
  )
  private val s0FarAShiftSource = Mux(
    s0EffectiveSubtract,
    Cat(~s0ASignificand, 1.U, Fill(27, 1.U)),
    Cat(0.U, s0ASignificand, 0.U(27.W))
  )
  private val s0FarShiftedA = FP32AdderShifts.farRight(
    s0FarAShiftSource,
    s0BMinusAExponent(4, 0),
    s0EffectiveSubtract
  )
  private val s0FarShiftedSmaller = Mux(
    s0BExponentGreater,
    s0FarShiftedA,
    s0FarShiftedB
  )
  private val s0FarExponentDifferenceLarge =
    s0AbsExponentDifference > 27.U
  private val s0FarAddendB = Mux(
    s0FarExponentDifferenceLarge,
    Fill(25, s0EffectiveSubtract),
    s0FarShiftedSmaller(51, 27)
  )
  private val s0FarGuard = Mux(
    s0FarExponentDifferenceLarge,
    false.B,
    Mux(
      s0EffectiveSubtract,
      !s0FarShiftedSmaller(26),
      s0FarShiftedSmaller(26)
    )
  )
  private val s0FarRound = Mux(
    s0FarExponentDifferenceLarge,
    false.B,
    Mux(
      s0EffectiveSubtract,
      !s0FarShiftedSmaller(25),
      s0FarShiftedSmaller(25)
    )
  )
  private val s0FarSticky = Mux(
    s0FarExponentDifferenceLarge,
    s0SmallerSignificand.orR,
    Mux(
      s0EffectiveSubtract,
      (~s0FarShiftedSmaller(24, 0)).asUInt.orR,
      s0FarShiftedSmaller(24, 0).orR
    )
  )
  private val s0FarRoundSticky = s0FarRound || s0FarSticky

  private val s0FarSum0Low =
    s0FarAddendA(17, 0) +& s0FarAddendB(17, 0)
  private val s0FarSum0High =
    s0FarAddendA(24, 18) + s0FarAddendB(24, 18)
  private val s0FarAddendAPlusTwo = s0FarAddendA + 2.U
  private val s0FarSum1Low =
    s0FarAddendAPlusTwo(17, 0) +& s0FarAddendB(17, 0)
  private val s0FarSum1High =
    s0FarAddendAPlusTwo(24, 18) + s0FarAddendB(24, 18)

  // The two split adders share the same S0 -> S1 pipeline boundary.
  private val s1FarSum0Low = RegEnable(s0FarSum0Low, io.inValid)
  private val s1FarSum0High = RegEnable(s0FarSum0High, io.inValid)
  private val s1FarSum1Low = RegEnable(s0FarSum1Low, io.inValid)
  private val s1FarSum1High = RegEnable(s0FarSum1High, io.inValid)
  private val s1FarSum0 = Cat(
    s1FarSum0High + s1FarSum0Low(18),
    s1FarSum0Low(17, 0)
  )
  private val s1FarSum1 = Cat(
    s1FarSum1High + s1FarSum1Low(18),
    s1FarSum1Low(17, 0)
  )

  private val s1FarNormalGrs = RegEnable(
    Mux(
      s0EffectiveSubtract,
      (~Cat(s0FarGuard, s0FarRoundSticky)).asUInt + 1.U,
      Cat(s0FarGuard, s0FarRoundSticky)
    ),
    io.inValid
  )
  private val s0FarOverflowGrsSubtract = Cat(
    s0FarAddendA(0) ^ !s0FarAddendB(0) ^
      (s0FarGuard || s0FarRoundSticky),
    s0FarGuard ^ s0FarRoundSticky,
    s0FarRoundSticky
  )
  private val s0FarOverflowGrsAdd = Cat(
    s0FarAddendA(0) ^ s0FarAddendB(0),
    s0FarGuard,
    s0FarRoundSticky
  )
  private val s1FarOverflowGrs = RegEnable(
    Mux(
      s0EffectiveSubtract,
      s0FarOverflowGrsSubtract,
      s0FarOverflowGrsAdd
    ),
    io.inValid
  )
  private val s1FarResultSign = RegEnable(
    Mux(s0BExponentGreater, s0EffectiveBSign, s0ASign),
    io.inValid
  )
  private val s1FarExponent = RegEnable(s0FarExponent, io.inValid)
  private val s1FarExponentPlusOne = RegEnable(s0FarExponentPlusOne, io.inValid)
  private val s1FarExponentZero = RegEnable(!s0FarExponent.orR, io.inValid)

  // --------------------------------------------------------------------------
  // S0 close path: candidate differences, rounding cases, and LZC preparation
  // --------------------------------------------------------------------------

  private val s0CloseExponentsEquivalent =
    !(s0AExponent(0) ^ s0BExponent(0)) ||
      (!s0AExponentNonZero ^ !s0BExponentNonZero)
  private val s0CloseGuard = Mux(
    s0BExponentGreater,
    Mux(s0AExponentNonZero, s0AFraction(0), false.B),
    Mux(s0BExponentNonZero, s0BFraction(0), false.B)
  )
  private val s0CloseAExponentMask = Cat(
    s0AExponent === 0.U || s0AExponent === 1.U,
    (for (index <- 2 until 25) yield (s0AExponent === index.U).asUInt)
      .reduce(Cat(_, _))
  )
  private val s0CloseBExponentMask = Cat(
    s0BExponent === 0.U || s0BExponent === 1.U,
    (for (index <- 2 until 25) yield (s0BExponent === index.U).asUInt)
      .reduce(Cat(_, _))
  )

  private val s0CloseCs0Full =
    Cat(0.U(1.W), s0ASignificand) - Cat(0.U(1.W), s0BSignificand)
  private val s0CloseCs1Full =
    Cat(0.U(1.W), s0BSignificand) - Cat(0.U(1.W), s0ASignificand)
  private val s0CloseCs2Full =
    Cat(1.U(1.W), s0AFraction, 0.U(1.W)) -
      Cat(0.U(1.W), 1.U(1.W), s0BFraction)
  private val s0CloseCs3Full =
    Cat(1.U(1.W), s0BFraction, 0.U(1.W)) -
      Cat(0.U(1.W), 1.U(1.W), s0AFraction)

  private val s0CloseCs2RoundUp = s0BSignificand(0) && (
    (s0RoundUp && !s0ASign) ||
      (s0RoundDown && s0ASign) ||
      (s0RoundNearestEven && s0CloseCs2Full(1) && s0CloseCs2Full(0)) ||
      s0RoundNearestMaxMagnitude
  )
  private val s0CloseCs3RoundUp = s0ASignificand(0) && (
    (s0RoundUp && s0ASign) ||
      (s0RoundDown && !s0ASign) ||
      (s0RoundNearestEven && s0CloseCs3Full(1) && s0CloseCs3Full(0)) ||
      s0RoundNearestMaxMagnitude
  )
  private val s0CloseSelectCs0 =
    s0CloseExponentsEquivalent && !s0CloseCs0Full(24)
  private val s0CloseSelectCs1 =
    s0CloseExponentsEquivalent && s0CloseCs0Full(24)
  private val s0CloseSelectCs2 =
    !s0CloseExponentsEquivalent && !s0BExponentGreater &&
      ((!s0CloseCs2Full(24) || !s0CloseCs2Full(0)) ||
        !s0CloseCs2RoundUp)
  private val s0CloseSelectCs3 =
    !s0CloseExponentsEquivalent && s0BExponentGreater &&
      ((!s0CloseCs3Full(24) || !s0CloseCs3Full(0)) ||
        !s0CloseCs3RoundUp)
  private val s0CloseSelectCs4 = !s0CloseExponentsEquivalent && (
    (!s0BExponentGreater &&
      s0CloseCs2Full(24) && s0CloseCs2Full(0) && s0CloseCs2RoundUp) ||
      (s0BExponentGreater &&
        s0CloseCs3Full(24) && s0CloseCs3Full(0) && s0CloseCs3RoundUp)
  )

  private val s0CloseCs0123Result = Wire(UInt(25.W))
  s0CloseCs0123Result := Mux1H(
    Seq(
      s0CloseSelectCs0,
      s0CloseSelectCs1,
      s0CloseSelectCs2,
      s0CloseSelectCs3
    ),
    Seq(
      Cat(s0CloseCs0Full(23, 0), 0.U),
      Cat(s0CloseCs1Full(23, 0), 0.U),
      s0CloseCs2Full,
      s0CloseCs3Full
    )
  )
  private val s0CloseExponentMask = Wire(UInt(25.W))
  s0CloseExponentMask := Mux1H(
    Seq(
      s0CloseSelectCs0,
      s0CloseSelectCs1,
      s0CloseSelectCs2,
      s0CloseSelectCs3
    ),
    Seq(
      Cat(s0CloseAExponentMask, 1.U),
      Cat(s0CloseBExponentMask, 1.U),
      Cat(s0CloseAExponentMask, s0AExponent === 25.U),
      Cat(s0CloseBExponentMask, s0BExponent === 25.U)
    )
  )
  private val s0ClosePriorityMask =
    s0CloseCs0123Result | s0CloseExponentMask
  private val s0CloseLeadingZeroCount = Wire(UInt(5.W))
  s0CloseLeadingZeroCount := PriorityEncoder(
    Reverse(Cat(s0ClosePriorityMask, 1.U))
  )

  private val s1CloseCs0123Result = RegEnable(s0CloseCs0123Result, io.inValid)
  private val s1CloseLeadingZeroCount = RegEnable(s0CloseLeadingZeroCount, io.inValid)
  private val s1CloseGreaterSignificand = RegEnable(s0GreaterSignificand, io.inValid)
  private val s1CloseShiftedSmallerSignificand = RegEnable(
    Cat(0.U(1.W), s0SmallerSignificand(23, 1)),
    io.inValid
  )
  private val s1CloseExponent = RegEnable(s0GreaterExponent, io.inValid)
  private val s1CloseSelectCs4 = RegEnable(s0CloseSelectCs4, io.inValid)
  private val s1CloseCs0123NonZero = RegEnable(s0CloseCs0123Result.orR, io.inValid)
  private val s1CloseMaskOverlap = RegEnable(
    (s0CloseExponentMask & s0CloseCs0123Result).orR,
    io.inValid
  )
  private val s1CloseInexact = RegEnable(
    Mux(
      (s0CloseSelectCs2 &&
        s0CloseCs2Full(24) && s0CloseCs2Full(0) &&
        !s0CloseCs2RoundUp) ||
        (s0CloseSelectCs3 &&
          s0CloseCs3Full(24) && s0CloseCs3Full(0) &&
          !s0CloseCs3RoundUp) ||
        s0CloseSelectCs4,
      s0CloseGuard,
      false.B
    ),
    io.inValid
  )
  private val s1CloseResultSign = RegEnable(
    Mux1H(
      Seq(
        s0CloseSelectCs0 && s0CloseExponentsEquivalent &&
          (s0CloseCs0Full(24) || s0CloseCs1Full(24)),
        s0CloseSelectCs0 && s0CloseExponentsEquivalent &&
          !s0CloseCs0Full(24) && !s0CloseCs1Full(24),
        s0CloseSelectCs1,
        s0CloseSelectCs2,
        s0CloseSelectCs3,
        s0CloseSelectCs4
      ),
      Seq(
        s0ASign,
        s0RoundDown,
        !s0ASign,
        s0ASign,
        !s0ASign,
        Mux(s0BExponentGreater, !s0ASign, s0ASign)
      )
    ),
    io.inValid
  )

  // --------------------------------------------------------------------------
  // S0 special-value preparation, sharing the same S0 -> S1 boundary
  // --------------------------------------------------------------------------

  private val s0NanResult =
    s0AIsNaN || s0BIsNaN ||
      (s0EffectiveSubtract && s0AIsInfinite && s0BIsInfinite)
  private val s0InfiniteResult = s0AIsInfinite || s0BIsInfinite
  private val s0BothZero = s0AIsZero && s0BIsZero
  private val s0ZeroZeroSign =
    (s0RoundDown && s0EffectiveSubtract) ||
      (s0ASign && !s0EffectiveSubtract)
  private val s0InfiniteSign = Mux(
    s0AIsInfinite,
    s0ASign,
    io.sub ^ s0BSign
  )

  private val s1NanResult = RegEnable(s0NanResult, io.inValid)
  private val s1InfiniteResult = RegEnable(s0InfiniteResult, io.inValid)
  private val s1BothZero = RegEnable(s0BothZero, io.inValid)
  private val s1AIsZero = RegEnable(s0AIsZero, io.inValid)
  private val s1BIsZero = RegEnable(s0BIsZero, io.inValid)
  private val s1ZeroZeroSign = RegEnable(s0ZeroZeroSign, io.inValid)
  private val s1ZeroAResult = RegEnable(
    Cat(io.sub ^ s0BSign, io.b(30, 0)),
    io.inValid
  )
  private val s1ZeroBResult = RegEnable(io.a, io.inValid)
  private val s1InfiniteSign = RegEnable(s0InfiniteSign, io.inValid)

  // --------------------------------------------------------------------------
  // S1 far path: carry merge, normalization, rounding, and exception flags
  // --------------------------------------------------------------------------

  private val s1FarNormalCase = !s1FarSum0(24)
  private val s1FarOverflowCase = s1FarSum0(24)
  private val s1FarNormalLgs = Cat(s1FarSum0(0), s1FarNormalGrs)
  private val s1FarNormalRoundUp =
    (s1EffectiveSubtract && !s1FarNormalLgs(1) && !s1FarNormalLgs(0)) ||
      (s1RoundNearestEven && s1FarNormalLgs(1) &&
        (s1FarNormalLgs(2) || s1FarNormalLgs(0))) ||
      (s1RoundDown && s1FarResultSign &&
        (s1FarNormalLgs(1) || s1FarNormalLgs(0))) ||
      (s1RoundUp && !s1FarResultSign &&
        (s1FarNormalLgs(1) || s1FarNormalLgs(0))) ||
      (s1RoundNearestMaxMagnitude && s1FarNormalLgs(1))
  private val s1FarNormalSelect0 =
    (!s1FarSum0(0) && s1FarNormalRoundUp) || !s1FarNormalRoundUp
  private val s1FarNormalSelect1 =
    s1FarSum0(0) && s1FarNormalRoundUp

  private val s1FarOverflowLgs = Cat(
    s1FarSum0(1),
    s1FarOverflowGrs(2),
    s1FarOverflowGrs(1) || s1FarOverflowGrs(0)
  )
  private val s1FarOverflowRoundUp =
    (s1EffectiveSubtract && !s1FarOverflowLgs(1) && !s1FarOverflowLgs(0)) ||
      (s1RoundNearestEven && s1FarOverflowLgs(1) &&
        (s1FarOverflowLgs(2) || s1FarOverflowLgs(0))) ||
      (s1RoundDown && s1FarResultSign &&
        (s1FarOverflowLgs(1) || s1FarOverflowLgs(0))) ||
      (s1RoundUp && !s1FarResultSign &&
        (s1FarOverflowLgs(1) || s1FarOverflowLgs(0))) ||
      (s1RoundNearestMaxMagnitude && s1FarOverflowLgs(1))
  private val s1FarOverflowSelect0 =
    (!s1FarSum0(1) && s1FarOverflowRoundUp) || !s1FarOverflowRoundUp
  private val s1FarOverflowSelect1 =
    s1FarSum0(1) && s1FarOverflowRoundUp

  private val s1FarRoundedExponent = Mux(
    s1FarOverflowCase ||
      (s1FarSum1(24) && s1FarSum0(0) && s1FarNormalRoundUp) ||
      (s1FarExponentZero && s1FarSum0(23)),
    s1FarExponentPlusOne,
    s1FarExponent
  )
  private val s1FarOverflow =
    s1FarExponentPlusOne.andR &&
      (s1FarOverflowCase ||
        (s1FarSum1(24) && s1FarSum0(0) && s1FarNormalRoundUp))
  private val s1FarInexact = Mux(
    s1FarNormalCase,
    s1FarNormalLgs(1, 0).orR,
    s1FarOverflowLgs(1, 0).orR
  ) || s1FarOverflow
  private val s1FarFraction = Mux1H(
    Seq(
      s1FarNormalCase && s1FarNormalSelect0,
      s1FarNormalCase && s1FarNormalSelect1,
      s1FarOverflowCase && s1FarOverflowSelect0,
      s1FarOverflowCase && s1FarOverflowSelect1
    ),
    Seq(
      Cat(s1FarSum0(22, 1), s1FarSum0(0) ^ s1FarNormalRoundUp),
      Cat(s1FarSum1(22, 1), 0.U),
      Cat(s1FarSum0(23, 2), s1FarSum0(1) ^ s1FarOverflowRoundUp),
      s1FarSum1(23, 1)
    )
  )
  private val s1FarOverflowResult = Mux(
    s1RoundTowardZero ||
      (s1RoundDown && !s1FarResultSign) ||
      (s1RoundUp && s1FarResultSign),
    Cat(s1FarResultSign, "hfe".U(8.W), Fill(23, 1.U)),
    Cat(s1FarResultSign, "hff".U(8.W), 0.U(23.W))
  )
  private val s1FarResult = Mux(
    s1FarOverflow,
    s1FarOverflowResult,
    Cat(s1FarResultSign, s1FarRoundedExponent, s1FarFraction)
  )
  private val s1FarExceptionFlags = Cat(
    false.B,
    false.B,
    s1FarOverflow,
    false.B,
    s1FarInexact
  )

  // --------------------------------------------------------------------------
  // S1 close path: leading-zero shift, exponent correction, and result packing
  // --------------------------------------------------------------------------

  private val s1CloseCs4 =
    Cat(0.U(1.W), s1CloseGreaterSignificand) -
      Cat(0.U(1.W), s1CloseShiftedSmallerSignificand)
  private val s1CloseShiftedCs0123 = FP32AdderShifts.closeLeft(
    s1CloseCs0123Result,
    s1CloseLeadingZeroCount
  )
  private val s1CloseFraction = Mux(
    s1CloseSelectCs4,
    s1CloseCs4(22, 0),
    s1CloseShiftedCs0123(23, 1)
  )
  private val s1CloseShiftedHeadNonZero =
    ((s1CloseExponent - 1.U > s1CloseLeadingZeroCount) &&
      s1CloseCs0123NonZero) ||
      s1CloseMaskOverlap
  private val s1CloseExponentSubtract = Mux(
    s1CloseSelectCs4,
    0.U(8.W),
    Mux(
      s1CloseShiftedHeadNonZero,
      s1CloseLeadingZeroCount.asTypeOf(s1CloseExponent),
      s1CloseExponent
    )
  )
  private val s1CloseRoundedExponent =
    s1CloseExponent - s1CloseExponentSubtract
  private val s1CloseResult = Cat(
    s1CloseResultSign,
    s1CloseRoundedExponent,
    s1CloseFraction
  )
  private val s1CloseExceptionFlags = Cat(
    false.B,
    false.B,
    false.B,
    false.B,
    s1CloseInexact
  )

  // --------------------------------------------------------------------------
  // S1 -> S2: arithmetic-path selection and special-value override
  // --------------------------------------------------------------------------

  private val canonicalNaN = "h7fc00000".U(32.W)
  private val s1NormalResult = Mux(
    s1UseFarPath,
    s1FarResult,
    s1CloseResult
  )
  private val s1ExceptionFlags = Mux(
    s1Invalid,
    "b10000".U,
    Mux(
      s1Special,
      0.U,
      Mux(
        s1UseFarPath,
        s1FarExceptionFlags,
        s1CloseExceptionFlags
      )
    )
  )
  private val s1SpecialResult = MuxCase(
    canonicalNaN,
    Seq(
      s1NanResult -> canonicalNaN,
      s1InfiniteResult -> Cat(s1InfiniteSign, "hff".U(8.W), 0.U(23.W)),
      s1BothZero -> Cat(s1ZeroZeroSign, 0.U(31.W)),
      s1AIsZero -> s1ZeroAResult,
      s1BIsZero -> s1ZeroBResult
    )
  )

  private val s2ResultCandidates = RegEnable(
    Cat(s1SpecialResult, s1NormalResult),
    s1Valid
  )
  private val s2Special = RegEnable(s1Special, s1Valid)
  private val s2ExceptionFlags = RegEnable(s1ExceptionFlags, s1Valid)

  // --------------------------------------------------------------------------
  // S2 -> S3: final result and exception registers
  // --------------------------------------------------------------------------

  private val s3Result = RegEnable(
    Mux(
      s2Special,
      s2ResultCandidates(63, 32),
      s2ResultCandidates(31, 0)
    ),
    s2Valid
  )
  private val s3ExceptionFlags = RegEnable(s2ExceptionFlags, s2Valid)
  io.result := s3Result
  io.exceptionFlags := s3ExceptionFlags
}
