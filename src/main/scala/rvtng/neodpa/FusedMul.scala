package rvtng.neodpa

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

// 支持 TF32, FP16, BF16, 2xFP8(E4M3/E5M2), 2xINT8, 4xFP4, 4xS4 的融合乘法器
// 注意，U8 不考虑支持，U8 转为 BF16 计算；
// 注意，U4 不考虑支持，U4 转为 FP8 计算。
class FusedMul extends Module {
    val io = IO(new Bundle {
        val validIn = Input(Bool())
        val mode = Input(UInt(3.W)) // 0: FP8(E4M3), 1: FP8(E5M2), 2: FP4, 3: S4, 4: FP16, 5: BF16
        val a = Input(UInt(19.W))
        val b = Input(UInt(19.W))

        // 输出结果
        val validOut = Output(Bool())
        val p0Signal = Output(Bool()) // Nan 或者 Inf
        val p0Result = Output(new SignedFP(8, 1, 23))
        val p1Signal = Output(Bool()) // Nan 或者 Inf
        val p1Result = Output(new SignedFP(6, 1, 23))

        // 外部乘法器调用，二拍
        val mulValid = Output(Bool())
        val mulU11 = Output(Bool())
        val mulU11A = Output(UInt(11.W))
        val mulU11B = Output(UInt(11.W))
        val mulU11C = Input(UInt(22.W))
        val mulU4A = Output(Vec(4, UInt(4.W)))
        val mulU4B = Output(Vec(4, UInt(4.W)))
        val mulU4C = Input(Vec(4, UInt(8.W)))
    })
    // 第一拍接包输入请求，发起乘法器调用
    io.mulValid := io.validIn

}

