package rvtng.fpmath.vec

import chisel3._
import yunsuan.fpu.RVTNGFP32Adder

object PipelinedF32AddSubUnit {
  val latency = 2
}

/** Two-stage FP32 add/subtract unit based on YunSuan's close/far datapaths.
  *
  * S1 uses YunSuan's close/far pipeline boundary. S2 registers the normalized
  * and rounded result, so no combinational result path escapes this unit.
  */
class PipelinedF32AddSubUnit extends Module with BinaryOpUnit {
  val latency: Int = PipelinedF32AddSubUnit.latency
  val inValid = IO(Input(Bool()))
  val inOp = IO(Input(UInt(5.W)))
  val a = IO(Input(UInt(32.W)))
  val b = IO(Input(UInt(32.W)))
  val outValid = IO(Output(Bool()))
  val c = IO(Output(UInt(32.W)))

  private val s1Valid = RegNext(inValid, false.B)
  private val s2Valid = RegNext(s1Valid, false.B)
  outValid := s2Valid

  private val adder = Module(new RVTNGFP32Adder)
  adder.io.fire := inValid
  adder.io.a := a
  adder.io.b := b
  adder.io.sub := inOp(0)
  adder.io.roundingMode := inOp(4, 2)

  private val s2Result = RegNext(adder.io.result)
  c := s2Result
}
