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

/** Four-stage FP32/U24/S24 multiplier.
  *
  * FP32 and 24-bit integer operations share a signed 25-bit representation.
  * S1 stops after two CSA levels because it also performs Booth recoding; S2
  * finishes the four regular CSA levels, S3 adds the rows, and S4 rounds.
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
  private val s1IsFP32 = RegNext(inputIsFP32)
  private val s2IsFP32 = RegNext(s1IsFP32)
  private val s3IsFP32 = RegNext(s2IsFP32)
  private val s1RoundingMode = RegNext(rm)
  private val s2RoundingMode = RegNext(s1RoundingMode)
  private val s3RoundingMode = RegNext(s2RoundingMode)
  outValid := s4Valid

  val inputRawA = rawFloatFromFN(8, 24, a)
  val inputRawB = rawFloatFromFN(8, 24, b)
  val inputSharedA = Cat(
    inputIsSigned24 && a(23),
    Mux(inputIsFP32, inputRawA.sig(23, 0), a(23, 0))
  )
  val inputSharedB = Cat(
    inputIsSigned24 && b(23),
    Mux(inputIsFP32, inputRawB.sig(23, 0), b(23, 0))
  )

  val invalidExc =
    isSigNaNRawFloat(inputRawA) ||
      isSigNaNRawFloat(inputRawB) ||
      (inputRawA.isInf && inputRawB.isZero) ||
      (inputRawA.isZero && inputRawB.isInf)
  val commonSExp = inputRawA.sExp + inputRawB.sExp - (1 << 8).S

  private val productWidth = 50
  private val boothDigitCount = 13
  private val multiplier = Cat(inputSharedB(24), inputSharedB, 0.U(1.W))
  private val multiplicand = Cat(Fill(productWidth - 25, inputSharedA(24)), inputSharedA)
  private val multiplicandNot = ~multiplicand
  private val multiplicandTwice = Cat(multiplicand(productWidth - 2, 0), 0.U(1.W))
  private val multiplicandNotTwice = Cat(multiplicandNot(productWidth - 2, 0), 0.U(1.W))

  // YunSuan-style radix-4 Booth: select A/2A/~A/~2A with one-hot masks.
  // Negative rows carry no adder; their +1 corrections form one extra CSA row.
  private val boothRowsAndCorrections = Seq.tabulate(boothDigitCount) { index =>
    val digit = multiplier(2 * index + 2, 2 * index)
    val selectOne = digit(1) ^ digit(0)
    val selectTwo = digit(1) === digit(0)
    val selectPositive = !digit(2) && (digit(1) || digit(0))
    val selectNegative = digit(2) && (!digit(1) || !digit(0))

    val selected =
      (Fill(productWidth, selectPositive && selectOne) & multiplicand) |
        (Fill(productWidth, selectPositive && selectTwo) & multiplicandTwice) |
        (Fill(productWidth, selectNegative && selectOne) & multiplicandNot) |
        (Fill(productWidth, selectNegative && selectTwo) & multiplicandNotTwice)
    val shifted = (selected << (2 * index))(productWidth - 1, 0)
    val correctionOne = (BigInt(1) << (2 * index)).U(productWidth.W)
    val correctionTwo = (BigInt(1) << (2 * index + 1)).U(productWidth.W)
    val correction =
      (Fill(productWidth, selectNegative && selectOne) & correctionOne) |
        (Fill(productWidth, selectNegative && selectTwo) & correctionTwo)
    (shifted, correction)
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

  private val boothRows = boothRowsAndCorrections.map(_._1) :+
    boothRowsAndCorrections.map(_._2).reduce(_ | _)
  private val boothCsa0 = csaLayer(boothRows)
  private val boothCsa1 = csaLayer(boothCsa0)
  require(boothCsa1.length == 7)

  // S1 includes Booth selection, so stop after two CSA levels to balance the tree.
  private val s1Rows = boothCsa1.map(RegNext(_))
  val s1InvalidExc = RegNext(invalidExc)
  val s1IsInf = RegNext(inputRawA.isInf || inputRawB.isInf)
  val s1IsZero = RegNext(inputRawA.isZero || inputRawB.isZero)
  val s1IsNaN = RegNext(inputRawA.isNaN || inputRawB.isNaN)
  val s1Sign = RegNext(inputRawA.sign ^ inputRawB.sign)
  val s1SExp = RegNext(commonSExp)

  // S2 has no Booth decode and can absorb the remaining four regular CSA levels.
  private val remainingCsa0 = csaLayer(s1Rows)
  private val remainingCsa1 = csaLayer(remainingCsa0)
  private val remainingCsa2 = csaLayer(remainingCsa1)
  private val remainingCsa3 = csaLayer(remainingCsa2)
  require(remainingCsa3.length == 2)
  val s2ProductSum = RegNext(remainingCsa3.head)
  val s2ProductCarry = RegNext(remainingCsa3.last)
  val s2IsInf = RegNext(s1IsInf)
  val s2IsZero = RegNext(s1IsZero)
  val s2IsNaN = RegNext(s1IsNaN)
  val s2Sign = RegNext(s1Sign)
  val s2SExp = RegNext(s1SExp)
  val s2InvalidExc = RegNext(s1InvalidExc)

  // S3: perform the only carry-propagate addition in the multiplier core.
  val s3Product = RegNext(s2ProductSum + s2ProductCarry)
  val s3IsInf = RegNext(s2IsInf)
  val s3IsZero = RegNext(s2IsZero)
  val s3IsNaN = RegNext(s2IsNaN)
  val s3Sign = RegNext(s2Sign)
  val s3SExp = RegNext(s2SExp)
  val s3InvalidExc = RegNext(s2InvalidExc)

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

  // S4: terminate rounding, IEEE packing, and mode selection at the output.
  private val s4Result = RegNext(Mux(
    s3IsFP32,
    fNFromRecFN(8, 24, rounder.out),
    s3Product(31, 0)
  ))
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
