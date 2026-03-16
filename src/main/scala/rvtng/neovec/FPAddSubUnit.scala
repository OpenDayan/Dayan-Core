package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

import hardfloat._

/* 2 Stages Latency
* OP List:
*  00 - Add
*  01 - Sub
* 
* OP 的高三位是舍入模式
* 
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
        val r = RegInit(0.U.asTypeOf(Valid(UInt(5.W))))
        when(!stall) {
            r := ctrl(i-1)
        }
        ctrl(i) := r
    }
    private val oCtrl = ctrl(latency)
    outValid := oCtrl.valid

    // S0 输入处理
    private val s1A = RegEnable(rawFloatFromFN(8, 24, a), inValid && !stall)
    private val s1B = RegEnable(rawFloatFromFN(8, 24, b), inValid && !stall)
    
    // S1 运算处理
    val adder = Module(new AddRawFN(8, 24)).io
    adder.subOp := ctrl(1).bits(0).asBool
    adder.a := s1A
    adder.b := s1B
    adder.roundingMode := ctrl(1).bits(4, 2)

    val s2RawOut = RegEnable(adder.rawOut, ctrl(1).valid && !stall)
    val s2InvalidExc = RegEnable(adder.invalidExc, ctrl(1).valid && !stall)
    // S2 Rounding
    val rounder =
        Module(new RoundRawFNToRecFN(8, 24, 0)).io
    rounder.invalidExc   := s2InvalidExc
    rounder.infiniteExc  := false.B
    rounder.in           := s2RawOut
    rounder.roundingMode := ctrl(2).bits(4, 2)
    rounder.detectTininess := false.B

    // Output FN
    val s2AddSub = fNFromRecFN(8, 24, rounder.out)
    c := s2AddSub
}

class BFAddSubMaxMinUnit extends Module with BinaryOpUnit {
    val latency: Int = 2
    // PipeCtrlIn
    val stall = IO(Input(Bool()))
    // Input
    val inValid = IO(Input(Bool()))
    val inOp = IO(Input(UInt(5.W)))
    val a = IO(Input(UInt(16.W)))
    val b = IO(Input(UInt(16.W)))
    // Output
    val outValid = IO(Output(Bool()))
    val c = IO(Output(UInt(16.W)))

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

    // S0 输入处理
    // private val s1A = RegEnable(rawFloatFromFN(8, 24, Cat(a, 0.U(16.W))), inValid && !stall)
    // private val s1B = RegEnable(rawFloatFromFN(8, 24, Cat(b, 0.U(16.W))), inValid && !stall)
    private val s1A = RegEnable(rawFloatFromFN(8, 8, a), inValid && !stall)
    private val s1B = RegEnable(rawFloatFromFN(8, 8, b), inValid && !stall)
    
    // S1 运算处理
    val adder = Module(new AddRawFN(8, 8)).io
    adder.subOp := ctrl(1).bits(0).asBool
    adder.a := s1A
    adder.b := s1B
    adder.roundingMode := ctrl(1).bits(4, 2)

    val s2RawOut = RegEnable(adder.rawOut, ctrl(1).valid && !stall)
    val s2InvalidExc = RegEnable(adder.invalidExc, ctrl(1).valid && !stall)
    // S2 Rounding
    // val rounder = Module(new RoundRawFNToRecFN(8, 24, 0)).io
    val rounder = Module(new RoundRawFNToRecFN(8, 8, 0)).io
    rounder.invalidExc   := s2InvalidExc
    rounder.infiniteExc  := false.B
    rounder.in           := s2RawOut
    rounder.roundingMode := ctrl(2).bits(4, 2)
    rounder.detectTininess := false.B

    // Output FN
    // val s2AddSub = fNFromRecFN(8, 24, rounder.out)(31, 16)
    val s2AddSub = fNFromRecFN(8, 8, rounder.out)
    c := s2AddSub
}

object ElemReduceFPAddSubArray extends App {
  ChiselStage.emitSystemVerilog(
    new ElemReduceArray(ElemReduceArrayParams(
        latency = 2,
        log2N = 5,
        dataWidth = 32,
        opWidth = 5
    ),
    () => new FPAddSubMaxMinUnit,
    "ElemReduceFPAddSubArray"
    ),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "--throw-on-first-error",
      "-o=generated/ElemReduceFPAddSubArray"
    )
  )
}

object ElemReduceBFAddSubArray extends App {
  ChiselStage.emitSystemVerilog(
    new ElemReduceArray(ElemReduceArrayParams(
        latency = 2,
        log2N = 6,
        dataWidth = 16,
        opWidth = 5
    ),
    () => new BFAddSubMaxMinUnit,
    "ElemReduceBFAddSubArray"
    ),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/ElemReduceBFAddSubArray"
    )
  )
}
