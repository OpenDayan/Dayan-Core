package rvtng.fpmath.vec

import chisel3._
import chisel3.util._
import hardfloat._

object PipelinedF32MulUnit {
  val latency = 3

  val FP32 = 0.U(2.W)
  val UInt24 = 1.U(2.W)
  val SInt24 = 2.U(2.W)
}

/** FP32-width radix-4 Booth encoder and carry-save compressor tree.
  *
  * The structure follows YunSuan's FMA multiplier: Booth recoding produces
  * 13 signed partial products, then a CSA tree reduces them to two rows. The
  * carry-propagate addition is deliberately left to the next pipeline stage.
  */
private class F32BoothMultiplier extends Module {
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
  private val rows = compressLayer(layer4)
  require(rows.length == 2)

  io.sum := rows.head
  io.carry := rows.last
}

/** Three-stage FP32/U24/S24 multiplier based on YunSuan's Booth/CSA structure.
  *
  * FP32 and 24-bit integer operations share one 25-bit multiplier tree. The
  * floating-point path is FP32-only; no FP16 formatting hardware is present.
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
  private val s1Mode = RegEnable(mode, inValid)
  private val s2Mode = RegEnable(s1Mode, s1Valid)
  private val s1RoundingMode = RegEnable(rm, inValid)
  private val s2RoundingMode = RegEnable(s1RoundingMode, s1Valid)
  outValid := s3Valid

  val inputRawA = rawFloatFromFN(8, 24, a)
  val inputRawB = rawFloatFromFN(8, 24, b)
  val isSigned24 = mode === PipelinedF32MulUnit.SInt24
  val inputIntA = Cat(0.U(1.W), Mux(isSigned24 && a(23), -a(23, 0), a(23, 0)))
  val inputIntB = Cat(0.U(1.W), Mux(isSigned24 && b(23), -b(23, 0), b(23, 0)))
  val inputSharedA = Mux(mode === PipelinedF32MulUnit.FP32, inputRawA.sig, inputIntA)
  val inputSharedB = Mux(mode === PipelinedF32MulUnit.FP32, inputRawB.sig, inputIntB)

  private val booth = Module(new F32BoothMultiplier)
  booth.io.a := inputSharedA
  booth.io.b := inputSharedB

  val invalidExc =
    isSigNaNRawFloat(inputRawA) ||
      isSigNaNRawFloat(inputRawB) ||
      (inputRawA.isInf && inputRawB.isZero) ||
      (inputRawA.isZero && inputRawB.isInf)
  val commonSExp = inputRawA.sExp + inputRawB.sExp - (1 << 8).S

  // S1: terminate Booth recoding and carry-save compression.
  val s1ProductSum = RegNext(booth.io.sum)
  val s1ProductCarry = RegNext(booth.io.carry)
  val s1IntNegative = RegNext(isSigned24 && (a(23) ^ b(23)))
  val s1InvalidExc = RegNext(invalidExc)
  val s1IsInf = RegNext(inputRawA.isInf || inputRawB.isInf)
  val s1IsZero = RegNext(inputRawA.isZero || inputRawB.isZero)
  val s1IsNaN = RegNext(inputRawA.isNaN || inputRawB.isNaN)
  val s1Sign = RegNext(inputRawA.sign ^ inputRawB.sign)
  val s1SExp = RegNext(commonSExp)

  val sharedProduct = s1ProductSum + s1ProductCarry

  val accumulatedRawOut = Wire(new RawFloat(8, 26))
  accumulatedRawOut.isInf := s1IsInf
  accumulatedRawOut.isZero := s1IsZero
  accumulatedRawOut.sExp := s1SExp
  accumulatedRawOut.isNaN := s1IsNaN
  accumulatedRawOut.sign := s1Sign
  accumulatedRawOut.sig := Cat(sharedProduct(47, 22), sharedProduct(21, 0).orR)

  // S2: terminate the final carry-propagate addition.
  val s2RawOut = RegNext(accumulatedRawOut)
  val s2InvalidExc = RegNext(s1InvalidExc)
  val s2IntMagnitude = RegNext(sharedProduct(31, 0))
  val s2IntNegative = RegNext(s1IntNegative)

  val rounder = Module(new RoundRawFNToRecFN(8, 24, 0)).io
  rounder.invalidExc := s2InvalidExc
  rounder.infiniteExc := false.B
  rounder.in := s2RawOut
  rounder.roundingMode := s2RoundingMode
  rounder.detectTininess := false.B

  val intResult = Mux(s2IntNegative, -s2IntMagnitude, s2IntMagnitude)

  // S3: terminate rounding, IEEE packing, and mode selection at the output.
  private val s3Result = RegNext(Mux(
    s2Mode === PipelinedF32MulUnit.FP32,
    fNFromRecFN(8, 24, rounder.out),
    intResult
  ))
  result := s3Result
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
