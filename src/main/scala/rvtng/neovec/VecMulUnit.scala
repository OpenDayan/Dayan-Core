package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

import hardfloat._

/* 3 Stages Latency
* OP List:
*  0 - FP32 Multiplier
*  2 - INT32 Multiplier (TODO: Add support for INT32 Multiplication)
* 
* OP 的高三位是舍入模式
* 
*/

class MulUnit extends Module with BinaryOpUnit {
    val latency: Int = 3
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
    val muler = Module(new MulRawFN(8, 24)).io
    muler.a := s1A
    muler.b := s1B

    // S2 运算打拍
    val s2InvalidExc = RegEnable(muler.invalidExc, /*ctrl(1).valid &&*/ !stall)
    val s2RawOut = RegEnable(muler.rawOut, /*ctrl(1).valid &&*/ !stall)

    // S3 Rounding
    val s3InvalidExc = RegEnable(s2InvalidExc, /*ctrl(2).valid &&*/ !stall)
    val s3RawOut = RegEnable(s2RawOut, /*ctrl(2).valid &&*/ !stall)
    val rounder =
        Module(new RoundRawFNToRecFN(8, 24, 0)).io
    rounder.invalidExc   := s3InvalidExc
    rounder.infiniteExc  := false.B
    rounder.in           := s3RawOut
    rounder.roundingMode := ctrl(3).bits(4, 2)
    rounder.detectTininess := false.B

    // Output FN
    val s3Mul = fNFromRecFN(8, 24, rounder.out)
    c := s3Mul
}

object VecElemMulArray extends App {
  ChiselStage.emitSystemVerilog(
    new VecElemReduceArray(ElemReduceArrayParams(
        latency = 3,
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
