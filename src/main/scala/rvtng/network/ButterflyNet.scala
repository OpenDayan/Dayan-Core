package rvtng.network

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.utils

class ButterflyNet[T <: Data](
    gen: T,
    N: Int /* 元素个数 */,
    InDepth: Int = 0 /* 输入逻辑深度 */,
    InLatency: Int = 0 /* 输入流水级级数 */, 
    MaxDepth: Int = 3 /* 每级流水线最深逻辑级数 */, 
    Name: String = "ButterflyNet"
    ) extends Module {
    override def desiredName: String = Name
    require(N >= 2, "ButterflyNet requires N >= 2")
    require((N & (N - 1)) == 0, "ButterflyNet requires power-of-two N")

    private val layerCount = log2Ceil(N)
    val io = IO(new Bundle {
        val inValid = Input(Bool())
        val in = Input(Vec(N, gen))
        val inControl = Input(UInt((layerCount * N ).W))
        val outValid = Output(Bool())
        val out = Output(Vec(N, gen))
    })
    

    val inControl = io.inControl.asTypeOf(Vec(layerCount, Vec(N / 2, UInt(2.W))))
    def stage[T <: Data](pipe: Int)(data: T, en: Bool): (T, Bool) = {
        if (pipe == 0) {
            (data, en)
        } else {
            stage(pipe - 1)(RegEnable(data,en), RegNext(en, false.B))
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
        val ctrl = inControl(0)(i)
        val up = io.in(base)
        val down = io.in(base + 1)

        midRawIn(i) := MuxLookup(ctrl, up)(Seq(
          "b00".U -> up,    // direct: upper output gets upper input
          "b01".U -> down,  // swap
          "b10".U -> up,    // broadcast upper
          "b11".U -> down   // broadcast lower
        ))

        midRawIn(i + N / 2) := MuxLookup(ctrl, down)(Seq(
          "b00".U -> down,  // direct: lower output gets lower input
          "b01".U -> up,    // swap
          "b10".U -> up,    // broadcast upper
          "b11".U -> down   // broadcast lower
        ))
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
        val lower = Module(new ButterflyNet(gen, N / 2, curDepth, curLatency, MaxDepth, s"ButterflyNet${Nd2}"))
        lower.io.inValid := midValid
        lower.io.in := VecInit(midIn.slice(0, N / 2))
        lower.io.inControl :=
            VecInit(midControl.map(iter => VecInit(iter.slice(0, N / 4)))).asUInt
        // 高位部分
        val upper = Module(new ButterflyNet(gen, N / 2, curDepth, curLatency, MaxDepth, s"ButterflyNet${Nd2}"))
        upper.io.inValid := midValid
        upper.io.in := VecInit(midIn.slice(N / 2, N))
        upper.io.inControl :=
            VecInit(midControl.map(iter => VecInit(iter.slice(N / 4, N / 2)))).asUInt
        curLatency = lower.curLatency
        curDepth = lower.curDepth
        val outRaw = VecInit(lower.io.out ++ upper.io.out)
        chisel3.assert(lower.io.outValid === upper.io.outValid)
        io.out := outRaw
        io.outValid := lower.io.outValid

    }

}




object ButterflyNet extends App {
  ChiselStage.emitSystemVerilog(
    new ButterflyNet(UInt(32.W), 32),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/ButterflyNet"
    )
  )
}
