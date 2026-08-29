package rvtng.fpmath.vec

import chisel3._
import chisel3.util._
import hardfloat._

object PipelinedF32MulUnit {
  val latency = 4

  val FP32 = 0.U(2.W)
  val UInt24 = 1.U(2.W)
  val SInt24 = 2.U(2.W)
}

/** YunSuan-style 4:2 carry-save compressor.
  *
  * The bit-local carry is interleaved between the two output rows, avoiding a
  * carry-propagate path while reducing four rows to two in one tree level.
  */
private class YunSuanCSA4to2(width: Int) extends Module {
  val in = IO(Input(Vec(4, UInt(width.W))))
  val out = IO(Output(Vec(2, UInt(width.W))))

  private val abcCarry = Wire(Vec(width, Bool()))
  private val sum = Wire(Vec(width, Bool()))
  private val carry = Wire(Vec(width, Bool()))

  for (bit <- 0 until width) {
    val abDifferent = in(0)(bit) ^ in(1)(bit)
    val parity = abDifferent ^ in(2)(bit) ^ in(3)(bit)
    abcCarry(bit) := Mux(abDifferent, in(2)(bit), in(0)(bit))
    if (bit == 0) {
      sum(bit) := parity
      carry(bit) := !parity && in(3)(bit)
    } else {
      sum(bit) := parity ^ abcCarry(bit - 1)
      carry(bit) := Mux(parity, abcCarry(bit - 1), in(3)(bit))
    }
  }

  private val outSum = Wire(Vec(width, Bool()))
  private val outCarry = Wire(Vec(width, Bool()))
  outSum(0) := sum(0)
  outCarry(0) := false.B
  for (bit <- 1 until width) {
    if (bit % 2 == 1) {
      outSum(bit) := carry(bit - 1)
      outCarry(bit) := sum(bit)
    } else {
      outSum(bit) := sum(bit)
      outCarry(bit) := carry(bit - 1)
    }
  }

  out(0) := outSum.asUInt
  out(1) := outCarry.asUInt
}

/** Four-stage FP32/U24/S24 multiplier.
  *
  * FP32 and 24-bit integer operations share an unsigned 24-bit multiplier.
  * S1 performs YunSuan-style Booth recoding and one CSA level, S2 finishes the
  * 3:2/4:2 compression tree, S3 adds the rows, and S4 rounds. Signed integer
  * products are corrected in the output byte without extending the Booth path.
  */
class PipelinedF32MulUnit extends Module {
  val inValid = IO(Input(Bool()))
  val mode = IO(Input(UInt(2.W)))
  val rm = IO(Input(UInt(3.W)))
  val a = IO(Input(UInt(32.W)))
  val b = IO(Input(UInt(32.W)))
  val outValid = IO(Output(Bool()))
  val result = IO(Output(UInt(32.W)))

  private val s1Valid = RegNext(inValid, false.B)
  private val s2Valid = RegNext(s1Valid, false.B)
  private val s3Valid = RegNext(s2Valid, false.B)
  private val s4Valid = RegNext(s3Valid, false.B)
  private val inputIsFP32 = mode === PipelinedF32MulUnit.FP32
  private val inputIsSigned24 = mode === PipelinedF32MulUnit.SInt24
  private val s1IsFP32 = RegEnable(inputIsFP32, inValid)
  private val s2IsFP32 = RegEnable(s1IsFP32, s1Valid)
  private val s3IsFP32 = RegEnable(s2IsFP32, s2Valid)
  private val s1RoundingMode = RegEnable(rm, inValid)
  private val s2RoundingMode = RegEnable(s1RoundingMode, s1Valid)
  private val s3RoundingMode = RegEnable(s2RoundingMode, s2Valid)
  outValid := s4Valid

  val inputRawA = rawFloatFromFN(8, 24, a)
  val inputRawB = rawFloatFromFN(8, 24, b)
  val inputSharedA = Mux(inputIsFP32, inputRawA.sig(23, 0), a(23, 0))
  val inputSharedB = Mux(inputIsFP32, inputRawB.sig(23, 0), b(23, 0))

  // For S24, A_s * B_s == A_u * B_u - (sa * B_u + sb * A_u) * 2^24.
  // Only the low eight bits of each correction operand affect the 32-bit result.
  val signedCorrectionA = Mux(inputIsSigned24 && a(23), b(7, 0), 0.U(8.W))
  val signedCorrectionB = Mux(inputIsSigned24 && b(23), a(7, 0), 0.U(8.W))
  val inputSignedCorrection = (signedCorrectionA +& signedCorrectionB)(7, 0)

  val invalidExc =
    isSigNaNRawFloat(inputRawA) ||
      isSigNaNRawFloat(inputRawB) ||
      (inputRawA.isInf && inputRawB.isZero) ||
      (inputRawA.isZero && inputRawB.isInf)
  val commonSExp = inputRawA.sExp + inputRawB.sExp - (1 << 8).S

  private val productWidth = 48
  private val boothDigitCount = 13
  private val multiplier = Cat(0.U(2.W), inputSharedB, 0.U(1.W))

  // Match YunSuan FloatFMA's FP32 Booth encoding. Negative corrections and
  // sign extension are embedded between adjacent rows, leaving 13 rows total.
  private val boothPartialsAndSigns = Seq.tabulate(boothDigitCount) { index =>
    val digit = multiplier(2 * index + 2, 2 * index)
    val selectOne = digit(1) ^ digit(0)
    val selectTwo = digit(1) === digit(0)
    val selectPositive = !digit(2) && (digit(1) || digit(0))
    val selectNegative = digit(2) && (!digit(1) || !digit(0))

    val partial =
      (Fill(25, selectPositive && selectOne) & Cat(0.U(1.W), inputSharedA)) |
        (Fill(25, selectPositive && selectTwo) & Cat(inputSharedA, 0.U(1.W))) |
        (Fill(25, selectNegative && selectOne) & Cat(1.U(1.W), ~inputSharedA)) |
        (Fill(25, selectNegative && selectTwo) & Cat(~inputSharedA, 1.U(1.W)))
    (partial, selectNegative)
  }

  private val boothRows = Seq.tabulate(boothDigitCount) { index =>
    val partial = boothPartialsAndSigns(index)._1
    val negative = boothPartialsAndSigns(index)._2
    val addend = Wire(UInt(49.W))
    index match {
      case 0 =>
        addend := Cat(0.U(20.W), !negative, negative, negative, partial)
      case 1 =>
        addend := Cat(1.U(20.W), !negative, partial, 0.U(1.W), boothPartialsAndSigns(0)._2)
      case 11 =>
        addend := Cat(1.U(1.W), !negative, partial, 0.U(1.W), boothPartialsAndSigns(10)._2, 0.U(20.W))
      case 12 =>
        addend := Cat(partial(23, 0), 0.U(1.W), boothPartialsAndSigns(11)._2, 0.U(22.W))
      case _ =>
        val leadingWidth = 20 - 2 * (index - 1)
        val trailingWidth = 2 * (index - 1)
        addend := Cat(
          1.U(leadingWidth.W),
          !negative,
          partial,
          0.U(1.W),
          boothPartialsAndSigns(index - 1)._2,
          0.U(trailingWidth.W)
        )
    }
    addend(productWidth - 1, 0)
  }

  private def csa3(a: UInt, b: UInt, c: UInt): Seq[UInt] = {
    val sum = a ^ b ^ c
    val carryBits = (a & b) | (a & c) | (b & c)
    Seq(sum, Cat(carryBits(productWidth - 2, 0), 0.U(1.W)))
  }

  private def csaLayer(rows: Seq[UInt]): Seq[UInt] =
    rows.grouped(3).flatMap {
      case Seq(a, b, c) => csa3(a, b, c)
      case remainder => remainder
    }.toSeq

  private val boothCsa0 = csaLayer(boothRows)
  require(boothCsa0.length == 9)

  // S1 stops after one 3:2 level because FP decode precedes Booth selection.
  private val s1Rows = boothCsa0.map(row => RegEnable(row, inValid))
  private val s1SignedCorrection = RegEnable(inputSignedCorrection, inValid)
  val s1InvalidExc = RegEnable(invalidExc, inValid)
  val s1IsInf = RegEnable(inputRawA.isInf || inputRawB.isInf, inValid)
  val s1IsZero = RegEnable(inputRawA.isZero || inputRawB.isZero, inValid)
  val s1IsNaN = RegEnable(inputRawA.isNaN || inputRawB.isNaN, inValid)
  val s1Sign = RegEnable(inputRawA.sign ^ inputRawB.sign, inValid)
  val s1SExp = RegEnable(commonSExp, inValid)

  // S2 follows YunSuan's mixed compressor tree: 9 -> 6 -> 4 -> 2.
  private val remainingCsa0 = csaLayer(s1Rows)
  private val remainingCsa1 = csaLayer(remainingCsa0)
  require(remainingCsa1.length == 4)
  private val finalCompressor = Module(new YunSuanCSA4to2(productWidth))
  finalCompressor.in := VecInit(remainingCsa1)
  val s2ProductSum = RegEnable(finalCompressor.out(0), s1Valid)
  val s2ProductCarry = RegEnable(finalCompressor.out(1), s1Valid)
  private val s2SignedCorrection = RegEnable(s1SignedCorrection, s1Valid)
  val s2IsInf = RegEnable(s1IsInf, s1Valid)
  val s2IsZero = RegEnable(s1IsZero, s1Valid)
  val s2IsNaN = RegEnable(s1IsNaN, s1Valid)
  val s2Sign = RegEnable(s1Sign, s1Valid)
  val s2SExp = RegEnable(s1SExp, s1Valid)
  val s2InvalidExc = RegEnable(s1InvalidExc, s1Valid)

  // S3: perform the only carry-propagate addition in the multiplier core.
  val s3Product = RegEnable(s2ProductSum + s2ProductCarry, s2Valid)
  private val s3SignedCorrection = RegEnable(s2SignedCorrection, s2Valid)
  val s3IsInf = RegEnable(s2IsInf, s2Valid)
  val s3IsZero = RegEnable(s2IsZero, s2Valid)
  val s3IsNaN = RegEnable(s2IsNaN, s2Valid)
  val s3Sign = RegEnable(s2Sign, s2Valid)
  val s3SExp = RegEnable(s2SExp, s2Valid)
  val s3InvalidExc = RegEnable(s2InvalidExc, s2Valid)

  val s3RawOut = Wire(new RawFloat(8, 26))
  s3RawOut.isInf := s3IsInf
  s3RawOut.isZero := s3IsZero
  s3RawOut.sExp := s3SExp
  s3RawOut.isNaN := s3IsNaN
  s3RawOut.sign := s3Sign
  s3RawOut.sig := Cat(s3Product(47, 22), s3Product(21, 0).orR)

  val rounder = Module(new RoundRawFNToRecFN(8, 24, 0)).io
  rounder.invalidExc := s3InvalidExc
  rounder.infiniteExc := false.B
  rounder.in := s3RawOut
  rounder.roundingMode := s3RoundingMode
  rounder.detectTininess := false.B

  private val s3IntegerUpper = Wire(UInt(8.W))
  s3IntegerUpper := s3Product(31, 24) - s3SignedCorrection
  private val s3IntegerResult = Cat(s3IntegerUpper, s3Product(23, 0))

  // S4: terminate rounding, IEEE packing, and signed-integer correction.
  private val s4Result = RegEnable(
    Mux(
      s3IsFP32,
      fNFromRecFN(8, 24, rounder.out),
      s3IntegerResult
    ),
    s3Valid
  )
  result := s4Result
}

/** NeoVec-compatible FP32 wrapper. The upper three inOp bits carry the
  * HardFloat rounding mode.
  */
private[vec] class F32MulLane extends Module with BinaryOpUnit {
  val latency: Int = PipelinedF32MulUnit.latency
  val inValid = IO(Input(Bool()))
  val inOp = IO(Input(UInt(5.W)))
  val a = IO(Input(UInt(32.W)))
  val b = IO(Input(UInt(32.W)))
  val outValid = IO(Output(Bool()))
  val c = IO(Output(UInt(32.W)))

  private val core = Module(new PipelinedF32MulUnit)
  core.inValid := inValid
  core.mode := PipelinedF32MulUnit.FP32
  core.rm := inOp(4, 2)
  core.a := a
  core.b := b
  outValid := core.outValid
  c := core.result
}
