package rvtng.network

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.utils

// BenesNet
class BenesNet[T <: Data](gen: T, N: Int /* 元素个数 */, InDepth: Int = 0 /* 输入逻辑深度 */,
    InLatency: Int = 0 /* 输入流水级级数 */, MaxDepth: Int = 3 /* 每级流水线最深逻辑级数 */, Name: String = "BenesNet") extends Module {
    override def desiredName: String = Name
    // 层数：
    private val layerCount = log2Ceil(N) * 2 - 1
    val io = IO(new Bundle {
        val inValid = Input(Bool())
        val in = Input(Vec(N, gen))
        val inControl = Input(UInt((layerCount * N / 2).W))
        val outValid = Output(Bool())
        val out = Output(Vec(N, gen))
    })
    val inControl = io.inControl.asTypeOf(Vec(layerCount, Vec(N / 2, Bool())))
    def stage[T <: Data](pipe: Int)(data: T, en: Bool): (T, Bool) = {
        if (pipe == 0) {
            (data, en)
        } else {
            stage(pipe - 1)(RegEnable(data,en), RegNext(en))
        }
    }

    // 内部追踪深度、延迟等信息
    var curDepth = InDepth
    var curLatency = InLatency
    var curNeedReg = 0

    // 输入交换网络
    curDepth = curDepth + 1
    if(curDepth - (curLatency + 1) * MaxDepth >= 0) {
        curLatency += 1
        curNeedReg = 1
    } else {
        curNeedReg = 0
    }

    val midRawIn = Wire(Vec(N, gen))
    for(i <- 0 until (N / 2)) {
        val base = i * 2
        midRawIn(i)         := Mux(inControl(0)(i), io.in(base + 1), io.in(base))
        midRawIn(i + N / 2) := Mux(inControl(0)(i), io.in(base), io.in(base + 1))
    }

    // 打拍
    val (midIn, midValid) = stage(curNeedReg)(midRawIn, io.inValid)

    if(N == 2) {
        io.out := midIn
        io.outValid := midValid
    } else {
        val (midControl, _) = stage(curNeedReg)(VecInit(inControl.slice(1, layerCount)), io.inValid)
        // 递归构建
        // 低位部分

        val Nd2 = N / 2
        val lower = Module(new BenesNet(gen, N / 2, curDepth, curLatency, MaxDepth, s"BenesNet${Nd2}"))
        lower.io.inValid := midValid
        lower.io.in := VecInit(midIn.slice(0, N / 2))
        lower.io.inControl := VecInit(midControl.slice(0, layerCount - 2).map(iter => VecInit(iter.slice(0, N / 4)))).asUInt
        // 高位部分
        val upper = Module(new BenesNet(gen, N / 2, curDepth, curLatency, MaxDepth, s"BenesNet${Nd2}"))
        upper.io.inValid := midValid
        upper.io.in := VecInit(midIn.slice(N / 2, N))
        upper.io.inControl := VecInit(midControl.slice(0, layerCount - 2).map(iter => VecInit(iter.slice(N / 4, N / 2)))).asUInt
        lower.suggestName(s"BenesNet${Nd2}Lower")
        upper.suggestName(s"BenesNet{$Nd2}Upper")

        // 继承 Latency 和 Depth

        // 对输出命令打拍
        val (outControl, outRawValid) = stage(lower.curLatency - curLatency)(midControl(layerCount - 2), midValid)
        val outRaw = Wire(Vec(N, gen))
        // 输出交换网络
        for(i <- 0 until (N / 2)) {
            outRaw(i * 2)     := Mux(outControl(i), upper.io.out(i), lower.io.out(i))
            outRaw(i * 2 + 1) := Mux(outControl(i), lower.io.out(i), upper.io.out(i))
        }
    
        curLatency = lower.curLatency
        curDepth = lower.curDepth

        curDepth = curDepth + 1
        if(curDepth - (curLatency + 1) * MaxDepth >= 0) {
            curLatency += 1
            curNeedReg = 1
        } else {
            curNeedReg = 0
        }

        val (out, outValid) = stage(curNeedReg)(outRaw, outRawValid)
        io.out := out
        io.outValid := outValid
    }
}

object BenesNet extends App {
  ChiselStage.emitSystemVerilog(
    new BenesNet(UInt(32.W), 32),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/BenesNet"
    )
  )
}
