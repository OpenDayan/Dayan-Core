package rvtng.fpmath.vec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import hardfloat._

object PipelinedMulUnit {
  val latency = 4

  val FP32 = 0.U(2.W)
  val UInt24 = 1.U(2.W)
  val SInt24 = 2.U(2.W)
}

private class MulCtrl extends Bundle {
  val mode = UInt(2.W)
  val rm = UInt(3.W)
}

/** Four-stage FP32/U24/S24 multiplier.
  *
  * FP32 and 24-bit integer operations share the four 13x13 partial-product
  * multipliers. The last stage registers the rounded/selected result so the
  * HardFloat rounder never leaks into the surrounding writeback path.
  */
class PipelinedMulUnit extends Module {
  val stall = IO(Input(Bool()))
  val inValid = IO(Input(Bool()))
  val mode = IO(Input(UInt(2.W)))
  val rm = IO(Input(UInt(3.W)))
  val a = IO(Input(UInt(32.W)))
  val b = IO(Input(UInt(32.W)))
  val outValid = IO(Output(Bool()))
  val result = IO(Output(UInt(32.W)))

  private val ctrl = Seq.tabulate(PipelinedMulUnit.latency + 1) { _ =>
    Wire(Valid(new MulCtrl))
  }
  ctrl.head.valid := inValid
  ctrl.head.bits.mode := mode
  ctrl.head.bits.rm := rm
  for (stage <- 1 to PipelinedMulUnit.latency) {
    val reg = RegInit(0.U.asTypeOf(Valid(new MulCtrl)))
    when(!stall) {
      reg := ctrl(stage - 1)
    }
    ctrl(stage) := reg
  }
  outValid := ctrl(PipelinedMulUnit.latency).valid

  val inputRawA = rawFloatFromFN(8, 24, a)
  val inputRawB = rawFloatFromFN(8, 24, b)
  val isSigned24 = mode === PipelinedMulUnit.SInt24
  val inputIntA = Cat(0.U(1.W), Mux(isSigned24 && a(23), -a(23, 0), a(23, 0)))
  val inputIntB = Cat(0.U(1.W), Mux(isSigned24 && b(23), -b(23, 0), b(23, 0)))
  val inputSharedA = Mux(mode === PipelinedMulUnit.FP32, inputRawA.sig, inputIntA)
  val inputSharedB = Mux(mode === PipelinedMulUnit.FP32, inputRawB.sig, inputIntB)

  // S1: capture decoded operands.
  val s1Enable = inValid && !stall
  val s1RawA = RegEnable(inputRawA, s1Enable)
  val s1RawB = RegEnable(inputRawB, s1Enable)
  val s1SharedA = RegEnable(inputSharedA, s1Enable)
  val s1SharedB = RegEnable(inputSharedB, s1Enable)
  val s1IntNegative = RegEnable(isSigned24 && (a(23) ^ b(23)), s1Enable)

  val partial00 = s1SharedA(12, 0) * s1SharedB(12, 0)
  val partial01 = s1SharedA(12, 0) * s1SharedB(24, 13)
  val partial10 = s1SharedA(24, 13) * s1SharedB(12, 0)
  val partial11 = s1SharedA(24, 13) * s1SharedB(24, 13)

  val invalidExc =
    isSigNaNRawFloat(s1RawA) ||
      isSigNaNRawFloat(s1RawB) ||
      (s1RawA.isInf && s1RawB.isZero) ||
      (s1RawA.isZero && s1RawB.isInf)
  val commonSExp = s1RawA.sExp + s1RawB.sExp - (1 << 8).S

  // S2: register partial products and FP metadata.
  val s2Enable = ctrl(1).valid && !stall
  val s2Partial00 = RegEnable(partial00, s2Enable)
  val s2Partial01 = RegEnable(partial01, s2Enable)
  val s2Partial10 = RegEnable(partial10, s2Enable)
  val s2Partial11 = RegEnable(partial11, s2Enable)
  val s2IntNegative = RegEnable(s1IntNegative, s2Enable)
  val s2InvalidExc = RegEnable(invalidExc, s2Enable)
  val s2IsInf = RegEnable(s1RawA.isInf || s1RawB.isInf, s2Enable)
  val s2IsZero = RegEnable(s1RawA.isZero || s1RawB.isZero, s2Enable)
  val s2IsNaN = RegEnable(s1RawA.isNaN || s1RawB.isNaN, s2Enable)
  val s2Sign = RegEnable(s1RawA.sign ^ s1RawB.sign, s2Enable)
  val s2SExp = RegEnable(commonSExp, s2Enable)

  val term00 = s2Partial00.pad(50)
  val term01 = (s2Partial01 << 13).pad(50)
  val term10 = (s2Partial10 << 13).pad(50)
  val term11 = (s2Partial11 << 26).pad(50)
  val sharedProduct = (term00 + term01) + (term10 + term11)

  val accumulatedRawOut = Wire(new RawFloat(8, 26))
  accumulatedRawOut.isInf := s2IsInf
  accumulatedRawOut.isZero := s2IsZero
  accumulatedRawOut.sExp := s2SExp
  accumulatedRawOut.isNaN := s2IsNaN
  accumulatedRawOut.sign := s2Sign
  accumulatedRawOut.sig := Cat(sharedProduct(47, 22), sharedProduct(21, 0).orR)

  // S3: register the accumulated product.
  val s3Enable = ctrl(2).valid && !stall
  val s3RawOut = RegEnable(accumulatedRawOut, s3Enable)
  val s3InvalidExc = RegEnable(s2InvalidExc, s3Enable)
  val s3IntMagnitude = RegEnable(sharedProduct(31, 0), s3Enable)
  val s3IntNegative = RegEnable(s2IntNegative, s3Enable)

  val rounder = Module(new RoundRawFNToRecFN(8, 24, 0)).io
  rounder.invalidExc := s3InvalidExc
  rounder.infiniteExc := false.B
  rounder.in := s3RawOut
  rounder.roundingMode := ctrl(3).bits.rm
  rounder.detectTininess := false.B

  val fpResult = fNFromRecFN(8, 24, rounder.out)
  val intResult = Mux(s3IntNegative, -s3IntMagnitude, s3IntMagnitude)
  val selectedResult = Mux(ctrl(3).bits.mode === PipelinedMulUnit.FP32, fpResult, intResult)

  // S4: isolate the rounder and result selection from group writeback.
  val s4Result = RegEnable(selectedResult, ctrl(3).valid && !stall)
  result := s4Result
}

/** NeoVec-compatible FP32 wrapper. The upper three inOp bits carry the
  * HardFloat rounding mode.
  */
class MulUnit extends Module with BinaryOpUnit {
  val latency: Int = PipelinedMulUnit.latency
  val stall = IO(Input(Bool()))
  val inValid = IO(Input(Bool()))
  val inOp = IO(Input(UInt(5.W)))
  val a = IO(Input(UInt(32.W)))
  val b = IO(Input(UInt(32.W)))
  val outValid = IO(Output(Bool()))
  val c = IO(Output(UInt(32.W)))

  private val core = Module(new PipelinedMulUnit)
  core.stall := stall
  core.inValid := inValid
  core.mode := PipelinedMulUnit.FP32
  core.rm := inOp(4, 2)
  core.a := a
  core.b := b
  outValid := core.outValid
  c := core.result
}

object VecElemMulArray extends App {
  ChiselStage.emitSystemVerilog(
    new VecElemReduceArray(
      ElemReduceArrayParams(
        latency = PipelinedMulUnit.latency,
        log2N = 5,
        dataWidth = 32,
        opWidth = 5,
        fixedMode = 1
      ),
      () => new MulUnit,
      "VecElemMulArray"
    ),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/VecElemMulArray"
    )
  )
}
