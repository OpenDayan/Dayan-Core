package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

import hardfloat._

/* 3 Stages Latency
* OP List:
*  0 - FP32 Multiplier
*  2 - INT32 Multiplier (TODO: Add support for INT32 Multiplication)
*/

class MulUnit extends Module with BinaryOpUnit {
    val latency: Int = 3
    // PipeCtrlIn
    val stall = IO(Input(Bool()))
    // Input
    val inValid = IO(Input(Bool()))
    val inOp = IO(Input(UInt(2.W)))
    val a = IO(Input(UInt(32.W)))
    val b = IO(Input(UInt(32.W)))
    // Output
    val outValid = IO(Output(Bool()))
    val c = IO(Output(UInt(32.W)))

    // 有效信号及控制信号处理（移位寄存器）
    private val ctrl = Seq.tabulate(latency + 1)(idx => Wire(Valid(UInt(2.W))))
    ctrl(0).valid := inValid
    ctrl(0).bits := inOp
    for(i <- 1 until (latency + 1)) {
        val r = RegInit(0.U.asTypeOf(Valid(UInt(2.W))))
        when(!stall) {
            r := ctrl(i-1)
        }
        ctrl(i) := r
    }
    private val oCtrl = ctrl(latency)
    outValid := oCtrl.valid

    // 输入打一拍，再送入运算器


}

object ElemMulArray extends App {
  ChiselStage.emitSystemVerilog(
    new ElemReduceArray(ElemReduceArrayParams(
        latency = 1,
        log2N = 5,
        dataWidth = 32,
        opWidth = 2
    ),
    () => new MaxMinUnit,
    "ElemReduceMaxMinArray"
    ),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/ElemReduceMaxMinArray"
    )
  )
}
