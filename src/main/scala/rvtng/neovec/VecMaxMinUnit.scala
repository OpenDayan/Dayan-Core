package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.fpmath.vec.{BinaryOpUnit, ElemReduceArrayParams, VecElemReduceArray}

import hardfloat._

/* 1 Stages Latency
* OP List:
*  000 - FP32 Max
*  001 - FP32 Min
*  010 - S32 Max
*  011 - S32 Min
*  100 - U32 Max
*  101 - U32 Min
*/

class VecMaxMinUnit extends Module with BinaryOpUnit {
    val latency: Int = 1
    // PipeCtrlIn
    val stall = IO(Input(Bool()))
    // Input
    val inValid = IO(Input(Bool()))
    val inOp = IO(Input(UInt(2.W)))
    // 额外附带 32 bits 的额外信息
    val a = IO(Input(UInt(64.W)))
    val b = IO(Input(UInt(64.W)))
    // Output
    val outValid = IO(Output(Bool()))
    val c = IO(Output(UInt(64.W)))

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

    // 最大/最小值处理
    private val a_is_neg = a(31).asBool
    private val b_is_neg = b(31).asBool
    private val a_bigger = a(30, 0) > b(30, 0)
    private val s1MinMaxValue = Reg(UInt(64.W))
    // Min
    val a_is_smaller = 
        (!b_is_neg && a_is_neg) ||
        (b_is_neg && a_is_neg && a_bigger) ||
        (!b_is_neg && !a_is_neg && !a_bigger)
    // Max
    val a_is_bigger =
        (!a_is_neg && b_is_neg) ||
        (a_is_neg && b_is_neg && !a_bigger) ||
        (!a_is_neg && !b_is_neg && a_bigger)
    private val a_u32_is_bigger = a(31, 0) > b(31, 0)
    private val a_s32_is_bigger = (a_is_neg === b_is_neg) && a_bigger
    private val a_u32_is_smaller = a(31, 0) < b(31, 0)
    private val a_s32_is_smaller = (a_is_neg === b_is_neg) && !a_bigger
    private val s0MinMaxSelA = MuxLookup(ctrl(0).bits, 0.B)(Seq(
        "b000".U -> a_is_bigger,
        "b001".U -> a_is_smaller,
        "b010".U -> a_s32_is_bigger,
        "b011".U -> a_s32_is_smaller,
        "b100".U -> a_u32_is_bigger,
        "b101".U -> a_u32_is_smaller
    ))
    when(inValid && !stall) {
        s1MinMaxValue := Mux(s0MinMaxSelA, a, b)
    }

    c := s1MinMaxValue
}

object VecElemReduceMaxMinArray extends App {
  ChiselStage.emitSystemVerilog(
    new VecElemReduceArray(ElemReduceArrayParams(
        latency = 1,
        log2N = 5,
        dataWidth = 64,
        opWidth = 2
    ),
    () => new VecMaxMinUnit,
    "VecElemReduceMaxMinArray"
    ),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/VecElemReduceMaxMinArray"
    )
  )
}
