package rvtng.neouram

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

// 注意： Stages 表示每一级流水最大的扇入, N 表示输入元素个数
class MultiStageArbiter[T <: Data](gen: T, stages: Seq[Int], N: Int) extends Module {
    val io = IO(new Bundle {
        val in = Vec(N, Flipped(Decoupled(gen)))
        val out = Decoupled(gen)
    })
    // 永远只处理 stages(0)，递归处理后续层
    // 计算最少需要几个 Arbiter，向上取整
    private val arbCounts = (N + stages(0) - 1) / stages(0)
    // 剩余的输入和 Arb 个数
    private var arbLeft = arbCounts
    private val arbOutputs = new Array[DecoupledIO[T]](arbCounts)
    private var inputLeft = N

    for (i <- 0 until arbCounts) {
        val curInputCount = (inputLeft + arbLeft - 1) / arbLeft
        val arb = Module(new RRArbiter(gen, curInputCount, initLastGrant = true))
        arb.io.in <> io.in.slice(N - inputLeft, N - inputLeft + curInputCount)
        arbOutputs(i) = Queue(arb.io.out, 1, true, false)
        inputLeft -= curInputCount
        arbLeft -= 1
    }
    require(inputLeft == 0)
    private val out = if(stages.size > 1) {
        val nxtStage = Module(new MultiStageArbiter(gen, stages.slice(1, stages.size), arbCounts)).io
        nxtStage.in <> arbOutputs.toIndexedSeq
        nxtStage.out
    } else if(arbCounts != 1) {
        print("MultiStageArbiter with generated Last Stage Fan-in " + arbCounts.toString() + "\n")
        val nxtStage = Module(new MultiStageArbiter(gen, Seq(arbCounts), arbCounts)).io
        nxtStage.in <> arbOutputs.toIndexedSeq
        nxtStage.out
    } else {
        arbOutputs(0)
    }
    io.out <> out
}

object MultiStageArbiter extends App {
  ChiselStage.emitSystemVerilog(
    new MultiStageArbiter(UInt(32.W), Seq(2, 3 ), 16),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/MultiStageArbiter")
  )
}
