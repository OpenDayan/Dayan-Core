package rvtng.network

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

// 计算前缀 Pop 的模块，纯组合逻辑
class PrefixPop(N: Int) extends Module {
    private val width = log2Ceil(2 * N + 1)
    val io = IO(new Bundle {
        val inValid = Input(Bool())
        val inInit = Input(UInt(log2Ceil(N + 1).W))
        val in = Input(Vec(N, Bool()))
        val outValid = Output(Bool())
        val out = Output(Vec(N, UInt(log2Ceil(2 * N).W)))
        val count = Output(UInt(log2Ceil(2 * N + 1).W))
    })
    // 对输入进行预处理
    val in = VecInit(Seq(io.inInit.asTypeOf(UInt(width.W))) ++ io.in.map(x => x.asTypeOf(UInt(width.W))))

    // 调用 PrefixALU
    val prefixCore = Module(new PrefixALU(N + 1, UInt(1.W), UInt(width.W), (l: UInt, r: UInt, op: UInt) => l + r,
        Seq.fill(PrefixAluStage(N + 1))(false), "PrefixPopCore")).io
    prefixCore.opIn.valid := io.inValid
    prefixCore.opIn.bits := 0.U
    prefixCore.in := in
    io.outValid := prefixCore.opOut.valid
    io.out := prefixCore.out.slice(0, N)
    io.count := prefixCore.out.last
}
