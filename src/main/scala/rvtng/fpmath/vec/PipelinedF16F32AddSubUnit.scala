package rvtng.fpmath.vec

import chisel3._
import chisel3.util.RegEnable
import yunsuan.fpu.RVTNGF16F32Adder

object PipelinedF16F32AddSubUnit {
  val latency = 3
}

/** Three-stage FP16/FP32 add/subtract lane using YunSuan's mixed datapath.
  *
  * FP16 operands and results use the low 16 bits; the result upper half is
  * zero. YunSuan contributes the middle pipeline stage.
  */
class PipelinedF16F32AddSubUnit extends Module {
  val inValid = IO(Input(Bool()))
  val isFP32 = IO(Input(Bool()))
  val sub = IO(Input(Bool()))
  val roundingMode = IO(Input(UInt(3.W)))
  val a = IO(Input(UInt(32.W)))
  val b = IO(Input(UInt(32.W)))
  val outValid = IO(Output(Bool()))
  val result = IO(Output(UInt(32.W)))
  val exceptionFlags = IO(Output(UInt(5.W)))

  private val s1Valid = RegNext(inValid, false.B)
  private val s2Valid = RegNext(s1Valid, false.B)
  private val s3Valid = RegNext(s2Valid, false.B)
  outValid := s3Valid

  private val s1A = RegEnable(a, inValid)
  private val s1B = RegEnable(b, inValid)
  private val s1IsFP32 = RegEnable(isFP32, inValid)
  private val s1Sub = RegEnable(sub, inValid)
  private val s1RoundingMode = RegEnable(roundingMode, inValid)

  private val adder = Module(new RVTNGF16F32Adder)
  adder.io.fire := s1Valid
  adder.io.a := s1A
  adder.io.b := s1B
  adder.io.isFP32 := s1IsFP32
  adder.io.sub := s1Sub
  adder.io.roundingMode := s1RoundingMode

  result := RegEnable(adder.io.result, s2Valid)
  exceptionFlags := RegEnable(adder.io.exceptionFlags, s2Valid)
}
