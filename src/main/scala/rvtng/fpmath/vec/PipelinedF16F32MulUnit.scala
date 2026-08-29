package rvtng.fpmath.vec

import chisel3._
import chisel3.util._
import hardfloat._

object PipelinedF16F32MulUnit {
  val latency = 4

  val FP32 = 0.U(2.W)
  val FP16 = 1.U(2.W)
  val UInt25 = 2.U(2.W)
  val SInt25 = 3.U(2.W)
}

/** Unsigned 25x25 radix-4 Booth front end and carry-save compressor tree.
  *
  * This follows YunSuan FloatFMA's multiplier organization at the narrower
  * width: 13 Booth digits are reduced to two rows without propagating carry.
  */
private class Radix4BoothMultiplier25 extends Module {
  private val operandWidth = 25
  private val productWidth = 52
  private val partialCount = (operandWidth + 1) / 2

  val io = IO(new Bundle {
    val a = Input(UInt(operandWidth.W))
    val b = Input(UInt(operandWidth.W))
    val sum = Output(UInt(productWidth.W))
    val carry = Output(UInt(productWidth.W))
  })

  private val multiplier = Cat(0.U(1.W), io.b, 0.U(1.W))
  private val multiplicand = Cat(0.U((productWidth - operandWidth).W), io.a).asSInt
  private val partials = Seq.tabulate(partialCount) { index =>
    val digit = multiplier(2 * index + 2, 2 * index)
    val selected = Wire(SInt(productWidth.W))
    selected := 0.S
    switch(digit) {
      is("b001".U) { selected := multiplicand }
      is("b010".U) { selected := multiplicand }
      is("b011".U) { selected := multiplicand << 1 }
      is("b100".U) { selected := -(multiplicand << 1) }
      is("b101".U) { selected := -multiplicand }
      is("b110".U) { selected := -multiplicand }
    }
    (selected.asUInt << (2 * index))(productWidth - 1, 0)
  }

  private def compress3(a: UInt, b: UInt, c: UInt): Seq[UInt] = {
    val sum = a ^ b ^ c
    val carryBits = (a & b) | (a & c) | (b & c)
    Seq(sum, Cat(carryBits(productWidth - 2, 0), 0.U(1.W)))
  }

  private def compressLayer(inputs: Seq[UInt]): Seq[UInt] =
    inputs.grouped(3).flatMap {
      case Seq(a, b, c) => compress3(a, b, c)
      case remainder => remainder
    }.toSeq

  private val layer1 = compressLayer(partials)
  private val layer2 = compressLayer(layer1)
  private val layer3 = compressLayer(layer2)
  private val layer4 = compressLayer(layer3)
  private val layer5 = compressLayer(layer4)
  require(layer5.length == 2)

  io.sum := layer5.head
  io.carry := layer5.last
}

/** Four-stage FP16/FP32/U25/S25 multiplier.
  *
  * All modes share one radix-4 Booth multiplier and carry-save compression
  * tree. FP16 significands are shifted into the FP32 position; only exponent
  * mapping and final round/pack logic are format-specific. FP16 operands and
  * results occupy the low 16 bits.
  */
class PipelinedF16F32MulUnit extends Module {
  val inValid = IO(Input(Bool()))
  val mode = IO(Input(UInt(2.W)))
  val roundingMode = IO(Input(UInt(3.W)))
  val a = IO(Input(UInt(32.W)))
  val b = IO(Input(UInt(32.W)))
  val outValid = IO(Output(Bool()))
  val result = IO(Output(UInt(32.W)))
  val exceptionFlags = IO(Output(UInt(5.W)))

  private val s1Valid = RegNext(inValid, false.B)
  private val s2Valid = RegNext(s1Valid, false.B)
  private val s3Valid = RegNext(s2Valid, false.B)
  private val s4Valid = RegNext(s3Valid, false.B)
  outValid := s4Valid

  private val s1Mode = RegEnable(mode, inValid)
  private val s2Mode = RegEnable(s1Mode, s1Valid)
  private val s3Mode = RegEnable(s2Mode, s2Valid)
  private val s4Mode = RegEnable(s3Mode, s3Valid)
  private val s1RoundingMode = RegEnable(roundingMode, inValid)
  private val s2RoundingMode = RegEnable(s1RoundingMode, s1Valid)
  private val s3RoundingMode = RegEnable(s2RoundingMode, s2Valid)

  private val inputRaw32A = rawFloatFromFN(8, 24, a)
  private val inputRaw32B = rawFloatFromFN(8, 24, b)
  private val inputRaw16A = rawFloatFromFN(5, 11, a(15, 0))
  private val inputRaw16B = rawFloatFromFN(5, 11, b(15, 0))
  private val inputIsFP32 = mode === PipelinedF16F32MulUnit.FP32
  private val inputIsFP16 = mode === PipelinedF16F32MulUnit.FP16
  private val inputIsFloat = inputIsFP32 || inputIsFP16
  private val inputIsSigned25 = mode === PipelinedF16F32MulUnit.SInt25

  private val inputIntA = Mux(inputIsSigned25 && a(24), -a(24, 0), a(24, 0))
  private val inputIntB = Mux(inputIsSigned25 && b(24), -b(24, 0), b(24, 0))
  private val inputFloatSigA = Mux(inputIsFP32, inputRaw32A.sig, Cat(inputRaw16A.sig, 0.U(13.W)))
  private val inputFloatSigB = Mux(inputIsFP32, inputRaw32B.sig, Cat(inputRaw16B.sig, 0.U(13.W)))
  private val inputSharedA = Mux(inputIsFloat, inputFloatSigA, inputIntA)
  private val inputSharedB = Mux(inputIsFloat, inputFloatSigB, inputIntB)

  // Adding 112 maps the FP16 signed exponent into the FP32 multiplication
  // domain: (a + 112) + (b + 112) - 256 == a + b - 32.
  private val inputSExpA = Mux(
    inputIsFP32,
    inputRaw32A.sExp,
    inputRaw16A.sExp.pad(10) + 112.S(10.W)
  )
  private val inputSExpB = Mux(
    inputIsFP32,
    inputRaw32B.sExp,
    inputRaw16B.sExp.pad(10) + 112.S(10.W)
  )
  private val inputInvalid = Mux(
    inputIsFP32,
    isSigNaNRawFloat(inputRaw32A) || isSigNaNRawFloat(inputRaw32B) ||
      (inputRaw32A.isInf && inputRaw32B.isZero) ||
      (inputRaw32A.isZero && inputRaw32B.isInf),
    isSigNaNRawFloat(inputRaw16A) || isSigNaNRawFloat(inputRaw16B) ||
      (inputRaw16A.isInf && inputRaw16B.isZero) ||
      (inputRaw16A.isZero && inputRaw16B.isInf)
  )
  private val inputIsInf = Mux(inputIsFP32, inputRaw32A.isInf || inputRaw32B.isInf, inputRaw16A.isInf || inputRaw16B.isInf)
  private val inputIsZero = Mux(inputIsFP32, inputRaw32A.isZero || inputRaw32B.isZero, inputRaw16A.isZero || inputRaw16B.isZero)
  private val inputIsNaN = Mux(inputIsFP32, inputRaw32A.isNaN || inputRaw32B.isNaN, inputRaw16A.isNaN || inputRaw16B.isNaN)
  private val inputSign = Mux(inputIsFP32, inputRaw32A.sign ^ inputRaw32B.sign, inputRaw16A.sign ^ inputRaw16B.sign)

  // S1: decode the selected format and capture the shared operands.
  private val s1SharedA = RegEnable(inputSharedA, inValid)
  private val s1SharedB = RegEnable(inputSharedB, inValid)
  private val s1SExpA = RegEnable(inputSExpA, inValid)
  private val s1SExpB = RegEnable(inputSExpB, inValid)
  private val s1Invalid = RegEnable(inputInvalid, inValid)
  private val s1IsInf = RegEnable(inputIsInf, inValid)
  private val s1IsZero = RegEnable(inputIsZero, inValid)
  private val s1IsNaN = RegEnable(inputIsNaN, inValid)
  private val s1Sign = RegEnable(inputSign, inValid)
  private val s1IntNegative = RegEnable(
    inputIsSigned25 && (a(24) ^ b(24)),
    inValid
  )

  private val boothMultiplier = Module(new Radix4BoothMultiplier25)
  boothMultiplier.io.a := s1SharedA
  boothMultiplier.io.b := s1SharedB

  // S2: terminate Booth encoding, carry-save compression, and exponent add.
  private val s2ProductSum = RegEnable(boothMultiplier.io.sum, s1Valid)
  private val s2ProductCarry = RegEnable(boothMultiplier.io.carry, s1Valid)
  private val s2SExp = RegEnable(s1SExpA + s1SExpB - 256.S(10.W), s1Valid)
  private val s2Invalid = RegEnable(s1Invalid, s1Valid)
  private val s2IsInf = RegEnable(s1IsInf, s1Valid)
  private val s2IsZero = RegEnable(s1IsZero, s1Valid)
  private val s2IsNaN = RegEnable(s1IsNaN, s1Valid)
  private val s2Sign = RegEnable(s1Sign, s1Valid)
  private val s2IntNegative = RegEnable(s1IntNegative, s1Valid)

  private val sharedProduct = s2ProductSum + s2ProductCarry
  private val commonSig = Cat(sharedProduct(47, 22), sharedProduct(21, 0).orR)

  // S3: terminate the final carry-propagate add. Both floating-point rounders
  // consume the same registered product and metadata.
  private val s3Sig = RegEnable(commonSig, s2Valid)
  private val s3SExp = RegEnable(s2SExp, s2Valid)
  private val s3Invalid = RegEnable(s2Invalid, s2Valid)
  private val s3IsInf = RegEnable(s2IsInf, s2Valid)
  private val s3IsZero = RegEnable(s2IsZero, s2Valid)
  private val s3IsNaN = RegEnable(s2IsNaN, s2Valid)
  private val s3Sign = RegEnable(s2Sign, s2Valid)
  private val s3IntMagnitude = RegEnable(sharedProduct(31, 0), s2Valid)
  private val s3IntNegative = RegEnable(s2IntNegative, s2Valid)

  private val fp32Raw = Wire(new RawFloat(8, 26))
  fp32Raw.isInf := s3IsInf
  fp32Raw.isZero := s3IsZero
  fp32Raw.sExp := s3SExp
  fp32Raw.isNaN := s3IsNaN
  fp32Raw.sign := s3Sign
  fp32Raw.sig := s3Sig

  private val fp16Raw = Wire(new RawFloat(5, 13))
  fp16Raw.isInf := s3IsInf
  fp16Raw.isZero := s3IsZero
  fp16Raw.sExp := s3SExp.asUInt(6, 0).asSInt
  fp16Raw.isNaN := s3IsNaN
  fp16Raw.sign := s3Sign
  fp16Raw.sig := Cat(s3Sig(26, 14), s3Sig(13, 0).orR)

  private val fp32Rounder = Module(new RoundRawFNToRecFN(8, 24, 0)).io
  fp32Rounder.invalidExc := s3Invalid
  fp32Rounder.infiniteExc := false.B
  fp32Rounder.in := fp32Raw
  fp32Rounder.roundingMode := s3RoundingMode
  fp32Rounder.detectTininess := false.B

  private val fp16Rounder = Module(new RoundRawFNToRecFN(5, 11, 0)).io
  fp16Rounder.invalidExc := s3Invalid
  fp16Rounder.infiniteExc := false.B
  fp16Rounder.in := fp16Raw
  fp16Rounder.roundingMode := s3RoundingMode
  fp16Rounder.detectTininess := false.B

  private val signedIntResult = Mux(s3IntNegative, -s3IntMagnitude, s3IntMagnitude)

  // S4: terminate rounding and integer sign restoration.
  private val s4FP32Result = RegEnable(
    fNFromRecFN(8, 24, fp32Rounder.out),
    s3Valid
  )
  private val s4FP16Result = RegEnable(
    fNFromRecFN(5, 11, fp16Rounder.out),
    s3Valid
  )
  private val s4FP32Flags = RegEnable(fp32Rounder.exceptionFlags, s3Valid)
  private val s4FP16Flags = RegEnable(fp16Rounder.exceptionFlags, s3Valid)
  private val s4IntResult = RegEnable(signedIntResult, s3Valid)

  result := MuxLookup(s4Mode, s4IntResult)(Seq(
    PipelinedF16F32MulUnit.FP32 -> s4FP32Result,
    PipelinedF16F32MulUnit.FP16 -> Cat(0.U(16.W), s4FP16Result)
  ))
  exceptionFlags := MuxLookup(s4Mode, 0.U)(Seq(
    PipelinedF16F32MulUnit.FP32 -> s4FP32Flags,
    PipelinedF16F32MulUnit.FP16 -> s4FP16Flags
  ))
}
