package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

/* 3 Stages Latency
* OP List:
*  0 - FP32 Multiplier
*  2 - INT32 Multiplier (TODO: Add support for INT32 Multiplication)
* 
* OP 的高三位是舍入模式
* 
*/

class SFUUnit extends Module with UnaryOpUnit {
    val latency: Int = 3
    // PipeCtrlIn
    val stall = IO(Input(Bool()))
    // Input
    val inValid = IO(Input(Bool()))
    val inOp = IO(Input(UInt(5.W)))
    val a = IO(Input(UInt(32.W)))
    // Output
    val outValid = IO(Output(Bool()))
    val c = IO(Output(UInt(32.W)))

    // 有效信号及控制信号处理（移位寄存器）
    private val ctrl = Seq.tabulate(latency + 1)(idx => Wire(Valid(UInt(5.W))))
    ctrl(0).valid := inValid
    ctrl(0).bits := inOp
    for(i <- 1 until (latency + 1)) {
        val r = RegInit(0.U.asTypeOf(Valid(UInt(5.W))))
        when(!stall) {
            r := ctrl(i-1)
        }
        ctrl(i) := r
    }
    private val oCtrl = ctrl(latency)
    outValid := oCtrl.valid

}
