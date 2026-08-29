package rvtng.fpmath.vec

import chisel3._

object PipelinedF32AddSubUnit {
  val latency = 3
}

/** Three-stage FP32 add/subtract unit based on YunSuan's close/far datapaths.
  *
  * S0 prepares the fused close/far candidates, S1 normalizes and rounds them,
  * S2 registers the normal/special selection, and S3 registers the final result
  * inside [[RVTNGFP32Adder]].
  */
class PipelinedF32AddSubUnit extends Module with BinaryOpUnit {
  val latency: Int = PipelinedF32AddSubUnit.latency
  val inValid = IO(Input(Bool()))
  val inOp = IO(Input(UInt(5.W)))
  val a = IO(Input(UInt(32.W)))
  val b = IO(Input(UInt(32.W)))
  val outValid = IO(Output(Bool()))
  val c = IO(Output(UInt(32.W)))

  private val adder = Module(new RVTNGFP32Adder)
  adder.io.inValid := inValid
  adder.io.a := a
  adder.io.b := b
  adder.io.sub := inOp(0)
  adder.io.roundingMode := inOp(4, 2)
  outValid := adder.io.outValid
  c := adder.io.result
}
