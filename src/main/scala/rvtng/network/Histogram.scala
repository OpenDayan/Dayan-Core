package rvtng.network

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

class Histogram(width: Int, Lane: Int, Bucket: Int) extends Module {
    val io = IO(new Bundle {
        val inValid  = Input(Bool())
        val in       = Input(Vec(Lane, UInt(width.W)))
        val inShift  = Input(UInt(log2Ceil(width).W))
        val inMask   = Input(UInt(log2Ceil(Bucket).W))
        val outValid = Output(Bool())
        val out      = Output(Vec(Bucket, UInt(log2Ceil(Lane + 1).W)))
    })
    // 统计每个元素出现的次数
    // 先对输入打一拍
    val preValid = RegNext(io.inValid, false.B)
    val pre = RegEnable(io.in, io.inValid)
    val preShift = RegEnable(io.inShift, io.inValid)
    val preMask = RegEnable(io.inMask, io.inValid)
    // 先对输入做预处理
    val in = pre.map(x => ((x >> preShift) & preMask)(log2Ceil(Bucket) - 1, 0))
    // 每一个输入 in，生成一个 Bucket 位的 one-hot，表示该输入属于哪个桶
    val oneHots = in.map(x => UIntToOH(x, Bucket))
    // 重整 oneHots 排布
    val bucketsOneHots = VecInit.tabulate(Bucket)(i => VecInit(oneHots.map(_(i))))
    // 打一拍，开始规约
    val reduceValid = RegNext(preValid, false.B)
    val reduceIn = RegEnable(bucketsOneHots, preValid)
    // 规约树
    val reduceOut = reduceIn.map(bucket => PopCount(bucket))
    // 打一拍，产生输出
    val outValid = RegNext(reduceValid, false.B)
    val out = RegEnable(VecInit(reduceOut), reduceValid)
    io.outValid := outValid
    io.out := out
}

object Histogram extends App {
  ChiselStage.emitSystemVerilog(
    new Histogram(32, 32, 64),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/Histogram"
    )
  )
}

