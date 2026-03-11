package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

import hardfloat._

/* 2 Stages Latency
* OP List:
*  00 - Add
*  01 - Sub
*  10 - Max
*  11 - Min
*/

class FPAddSubMaxMinUnit extends Module with BinaryOpUnit {
    val latency: Int = 2
    // PipeCtrlIn
    val stall = IO(Input(Bool()))
    // Input
    val inValid = IO(Input(Bool()))
    val inOp = IO(Input(UInt(5.W)))
    val a = IO(Input(UInt(32.W)))
    val b = IO(Input(UInt(32.W)))
    // Output
    val outValid = IO(Output(Bool()))
    val c = IO(Output(UInt(32.W)))

    // 有效信号及控制信号处理（移位寄存器）
    private val ctrl = Seq.tabulate(latency + 1)(idx => Wire(Valid(UInt(5.W))))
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

    // S0 输入处理
    // 对于减法，反转 B
    private val s1A = RegEnable(rawFloatFromFN(8, 24, a), inValid && !stall && !inOp(1).asBool)
    private val s1B = RegEnable(rawFloatFromFN(8, 24, b), inValid && !stall && !inOp(1).asBool)
    
    // S1 运算处理
    val adder = Module(new AddRawFN(8, 24)).io
    adder.subOp := ctrl(1).bits(0).asBool
    adder.a := s1A
    adder.b := s1B
    adder.roundingMode := ctrl(1).bits(4, 2)

    // Rounding
    val rounder =
        Module(new RoundRawFNToRecFN(8, 24, 0)).io
    rounder.invalidExc   := adder.invalidExc
    rounder.infiniteExc  := false.B
    rounder.in           := adder.rawOut
    rounder.roundingMode := ctrl(1).bits(4, 2)
    rounder.detectTininess := false.B

    // Output FN
    val s1AddSub = fNFromRecFN(8, 24, rounder.out)

    // 最大/最小值处理
    private val a_is_neg = a(31).asBool
    private val b_is_neg = b(31).asBool
    private val a_bigger = a(30, 0) > b(30, 0)
    private val s1MinMaxValue = Reg(UInt(32.W))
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
    private val s0MinMaxSelA = Mux(inOp(0).asBool, a_is_smaller, a_is_bigger)
    when(inValid && !stall && inOp(1).asBool) {
        s1MinMaxValue := Mux(s0MinMaxSelA, a, b)
    }

    // S2 输出处理
    val s2C = RegEnable(Mux(ctrl(1).bits(1).asBool, s1MinMaxValue, s1AddSub), ctrl(1).valid && !stall)
    // val s2C = Mux(ctrl(2).bits(1).asBool, s2MinMaxValue, s2AddSub)
    c := s2C
}

object ElemReduceFPArray extends App {
  ChiselStage.emitSystemVerilog(
    new ElemReduceArray(ElemReduceArrayParams(
        latency = 2,
        log2N = 3,
        dataWidth = 32,
        opWidth = 5
    ),
    () => new FPAddSubMaxMinUnit,
    "ElemReduceFPArray"
    ),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/ElemReduceFPArray"
    )
  )
}
