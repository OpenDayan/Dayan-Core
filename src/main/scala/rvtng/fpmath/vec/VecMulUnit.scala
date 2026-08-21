package rvtng.fpmath.vec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

import hardfloat._

/* 4 Stages Latency
* OP List:
*  0 - FP32 Multiplier
*  2 - INT32 Multiplier (TODO: Add support for INT32 Multiplication)
* 
* OP 的高三位是舍入模式
* 
*/

class MulUnit extends Module with BinaryOpUnit {
    val latency: Int = 4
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
    
    // S1 四路部分积
    val partial00 = s1A.sig(12, 0) * s1B.sig(12, 0)
    val partial01 = s1A.sig(12, 0) * s1B.sig(24, 13)
    val partial10 = s1A.sig(24, 13) * s1B.sig(12, 0)
    val partial11 = s1A.sig(24, 13) * s1B.sig(24, 13)

    val notSigNaNInvalidExc = (s1A.isInf && s1B.isZero) || (s1A.isZero && s1B.isInf)
    val commonSExpOut = s1A.sExp + s1B.sExp - (1 << 8).S

    // S2 部分积及浮点元数据打拍
    val s2Partial00 = RegEnable(partial00, ctrl(1).valid && !stall)
    val s2Partial01 = RegEnable(partial01, ctrl(1).valid && !stall)
    val s2Partial10 = RegEnable(partial10, ctrl(1).valid && !stall)
    val s2Partial11 = RegEnable(partial11, ctrl(1).valid && !stall)
    val s2InvalidExc = RegEnable(
        isSigNaNRawFloat(s1A) || isSigNaNRawFloat(s1B) || notSigNaNInvalidExc,
        ctrl(1).valid && !stall
    )
    val s2IsInf = RegEnable(s1A.isInf || s1B.isInf, ctrl(1).valid && !stall)
    val s2IsZero = RegEnable(s1A.isZero || s1B.isZero, ctrl(1).valid && !stall)
    val s2IsNaN = RegEnable(s1A.isNaN || s1B.isNaN, ctrl(1).valid && !stall)
    val s2Sign = RegEnable(s1A.sign ^ s1B.sign, ctrl(1).valid && !stall)
    val s2SExp = RegEnable(commonSExpOut, ctrl(1).valid && !stall)

    // S3 移位累加
    val term00 = s2Partial00.pad(50)
    val term01 = (s2Partial01 << 13).pad(50)
    val term10 = (s2Partial10 << 13).pad(50)
    val term11 = (s2Partial11 << 26).pad(50)
    val fullProduct = (term00 + term01) + (term10 + term11)

    val accumulatedRawOut = Wire(new RawFloat(8, 26))
    accumulatedRawOut.isInf := s2IsInf
    accumulatedRawOut.isZero := s2IsZero
    accumulatedRawOut.sExp := s2SExp
    accumulatedRawOut.isNaN := s2IsNaN
    accumulatedRawOut.sign := s2Sign
    accumulatedRawOut.sig := Cat(fullProduct(47, 22), fullProduct(21, 0).orR)

    val s3InvalidExc = RegEnable(s2InvalidExc, ctrl(2).valid && !stall)
    val s3RawOut = RegEnable(accumulatedRawOut, ctrl(2).valid && !stall)

    // S4 Rounding
    val rounder =
        Module(new RoundRawFNToRecFN(8, 24, 0)).io
    rounder.invalidExc   := s3InvalidExc
    rounder.infiniteExc  := false.B
    rounder.in           := s3RawOut
    rounder.roundingMode := ctrl(3).bits(4, 2)
    rounder.detectTininess := false.B

    // Output FN
    val s4Rounded = RegEnable(rounder.out, ctrl(3).valid && !stall)
    c := fNFromRecFN(8, 24, s4Rounded)
}

object VecElemMulArray extends App {
  ChiselStage.emitSystemVerilog(
    new VecElemReduceArray(ElemReduceArrayParams(
        latency = 4,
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
