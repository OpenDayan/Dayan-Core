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

private class F16F32MulCtrl extends Bundle {
  val mode = UInt(2.W)
  val roundingMode = UInt(3.W)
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

  private val ctrl = Seq.tabulate(PipelinedF16F32MulUnit.latency + 1) { _ =>
    Wire(Valid(new F16F32MulCtrl))
  }
  ctrl.head.valid := inValid
  ctrl.head.bits.mode := mode
  ctrl.head.bits.roundingMode := roundingMode
  for (stage <- 1 to PipelinedF16F32MulUnit.latency) {
    val reg = RegInit(0.U.asTypeOf(Valid(new F16F32MulCtrl)))
    reg := ctrl(stage - 1)
    ctrl(stage) := reg
  }
  outValid := ctrl(PipelinedF16F32MulUnit.latency).valid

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
  private val s1SharedA = RegNext(inputSharedA)
  private val s1SharedB = RegNext(inputSharedB)
  private val s1SExpA = RegNext(inputSExpA)
  private val s1SExpB = RegNext(inputSExpB)
  private val s1Invalid = RegNext(inputInvalid)
  private val s1IsInf = RegNext(inputIsInf)
  private val s1IsZero = RegNext(inputIsZero)
  private val s1IsNaN = RegNext(inputIsNaN)
  private val s1Sign = RegNext(inputSign)
  private val s1IntNegative = RegNext(inputIsSigned25 && (a(24) ^ b(24)))

  private val boothMultiplier = Module(new Radix4BoothMultiplier25)
  boothMultiplier.io.a := s1SharedA
  boothMultiplier.io.b := s1SharedB

  // S2: terminate Booth encoding, carry-save compression, and exponent add.
  private val s2ProductSum = RegNext(boothMultiplier.io.sum)
  private val s2ProductCarry = RegNext(boothMultiplier.io.carry)
  private val s2SExp = RegNext(s1SExpA + s1SExpB - 256.S(10.W))
  private val s2Invalid = RegNext(s1Invalid)
  private val s2IsInf = RegNext(s1IsInf)
  private val s2IsZero = RegNext(s1IsZero)
  private val s2IsNaN = RegNext(s1IsNaN)
  private val s2Sign = RegNext(s1Sign)
  private val s2IntNegative = RegNext(s1IntNegative)

  private val sharedProduct = s2ProductSum + s2ProductCarry
  private val commonSig = Cat(sharedProduct(47, 22), sharedProduct(21, 0).orR)

  // S3: terminate the final carry-propagate add. Both floating-point rounders
  // consume the same registered product and metadata.
  private val s3Sig = RegNext(commonSig)
  private val s3SExp = RegNext(s2SExp)
  private val s3Invalid = RegNext(s2Invalid)
  private val s3IsInf = RegNext(s2IsInf)
  private val s3IsZero = RegNext(s2IsZero)
  private val s3IsNaN = RegNext(s2IsNaN)
  private val s3Sign = RegNext(s2Sign)
  private val s3IntMagnitude = RegNext(sharedProduct(31, 0))
  private val s3IntNegative = RegNext(s2IntNegative)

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
  fp32Rounder.roundingMode := ctrl(3).bits.roundingMode
  fp32Rounder.detectTininess := false.B

  private val fp16Rounder = Module(new RoundRawFNToRecFN(5, 11, 0)).io
  fp16Rounder.invalidExc := s3Invalid
  fp16Rounder.infiniteExc := false.B
  fp16Rounder.in := fp16Raw
  fp16Rounder.roundingMode := ctrl(3).bits.roundingMode
  fp16Rounder.detectTininess := false.B

  private val signedIntResult = Mux(s3IntNegative, -s3IntMagnitude, s3IntMagnitude)

  // S4: terminate rounding and integer sign restoration.
  private val s4FP32Result = RegNext(fNFromRecFN(8, 24, fp32Rounder.out))
  private val s4FP16Result = RegNext(fNFromRecFN(5, 11, fp16Rounder.out))
  private val s4FP32Flags = RegNext(fp32Rounder.exceptionFlags)
  private val s4FP16Flags = RegNext(fp16Rounder.exceptionFlags)
  private val s4IntResult = RegNext(signedIntResult)

  result := MuxLookup(ctrl(4).bits.mode, s4IntResult)(Seq(
    PipelinedF16F32MulUnit.FP32 -> s4FP32Result,
    PipelinedF16F32MulUnit.FP16 -> Cat(0.U(16.W), s4FP16Result)
  ))
  exceptionFlags := MuxLookup(ctrl(4).bits.mode, 0.U)(Seq(
    PipelinedF16F32MulUnit.FP32 -> s4FP32Flags,
    PipelinedF16F32MulUnit.FP16 -> s4FP16Flags
  ))
}
