package rvtng.fpmath.vec

import chisel3._
import chisel3.util._
import yunsuan.fpu.RVTNGF16F32Adder

object PipelinedF16F32AddSubUnit {
  val latency = 3
}

private class F16F32AddSubCtrl extends Bundle {
  val isFP32 = Bool()
  val sub = Bool()
  val roundingMode = UInt(3.W)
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

  private val ctrl = Seq.tabulate(PipelinedF16F32AddSubUnit.latency + 1) { _ =>
    Wire(Valid(new F16F32AddSubCtrl))
  }
  ctrl.head.valid := inValid
  ctrl.head.bits.isFP32 := isFP32
  ctrl.head.bits.sub := sub
  ctrl.head.bits.roundingMode := roundingMode
  for (stage <- 1 to PipelinedF16F32AddSubUnit.latency) {
    val reg = RegInit(0.U.asTypeOf(Valid(new F16F32AddSubCtrl)))
    reg := ctrl(stage - 1)
    ctrl(stage) := reg
  }
  outValid := ctrl(PipelinedF16F32AddSubUnit.latency).valid

  private val s1A = RegNext(a)
  private val s1B = RegNext(b)

  private val adder = Module(new RVTNGF16F32Adder)
  adder.io.fire := ctrl(1).valid
  adder.io.a := s1A
  adder.io.b := s1B
  adder.io.isFP32 := ctrl(1).bits.isFP32
  adder.io.sub := ctrl(1).bits.sub
  adder.io.roundingMode := ctrl(1).bits.roundingMode

  result := RegNext(adder.io.result)
  exceptionFlags := RegNext(adder.io.exceptionFlags)
}
