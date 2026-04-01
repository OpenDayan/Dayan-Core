package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

class VecALUCmd(params: VecParams) extends Bundle {
    val group = UInt(3.W)   // 选择运算器集群
    val groupOp = UInt(7.W) // 运算器集群内运算器类型选择信号

    val rm = UInt(3.W) // Rounding Mode
    val is_elemwise = Bool()
    val is_convert = Bool()
    val is_sfu = Bool()
    val is_reduce = Bool()
    val is_pool = Bool()

    // 当某一个请求的最后一个 ALU 命令进入写回队列后，VecCtrl 门控更新，开始接受下一条指令
    val last = Bool()

    // 结果是否需要写回 B 寄存器
    val writeB = Bool()

    // 是否需要读取寄存器 A
    val readA = Bool()
    // 是否需要读取寄存器 B
    val readB = Bool()
    // 是否需要忽略额外寄存器B
    val ignoreB = Bool()

    // 用于 Pool 和 Reduce 操作的额外控制信号，指示额外 A 输入的生成值
    val idxBase = UInt(32.W)
}

class MinMaxGroup(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn  = Flipped(Decoupled(new VecALUCmd(params: VecParams)))
        val ldaIn  = Flipped(Decoupled(Vec(params.lane32Count, UInt(32.W))))
        val ldbIn  = Flipped(Decoupled(Vec(params.lane32Count, UInt(32.W))))
        val stbOut = Decoupled(Vec(params.lane32Count, UInt(32.W)))
        val stcOut = Decoupled(Vec(params.lane32Count, UInt(32.W)))
        val steOut = Output(Vec(params.lane32Count, UInt(32.W)))
    })
    val aIdxGen = Wire(Vec(params.lane32Count, UInt(32.W)))
    for(idx <- 0 until params.lane32Count) {
        aIdxGen(idx) := io.cmdIn.bits.idxBase + Mux(io.cmdIn.bits.is_reduce, idx.U, 0.U)
    }
    val bIdxQ = Module(new Queue(Vec(params.lane32Count, UInt(32.W)), 4, false, false)).io
    val core = Module(new VecElemReduceArray(ElemReduceArrayParams(
        latency = 1,
        log2N = params.log2Lane32Count,
        dataWidth = 64,
        opWidth = 2
    ),
    () => new VecMaxMinUnit,
    "VecElemReduceMaxMinArray"
    )).io
    core.a := aIdxGen.zip(io.ldaIn.bits).map{ case(idx, dat) => Cat(idx, dat) }
    core.b := bIdxQ.deq.bits.zip(io.ldbIn.bits).map{ case(idx, dat) => Cat(idx, dat) }
    val c = VecInit(core.c.map(_(31,  0)))
    val e = VecInit(core.c.map(_(63, 32)))
    io.stcOut.bits    := c
    io.steOut         := e
    io.stcOut.bits(0) := Mux(core.outReduce, c(params.lane32Count - 1), c(0))
    io.steOut(0)      := Mux(core.outReduce, e(params.lane32Count - 1), e(0))
    bIdxQ.enq.bits := e
    bIdxQ.enq.valid := io.stbOut.fire
    bIdxQ.deq.ready := !io.cmdIn.bits.is_elemwise && io.cmdIn.bits.ignoreB && io.ldbIn.fire
    chisel3.assert(!(io.stbOut.fire && !bIdxQ.enq.ready))
    chisel3.assert(!(!io.cmdIn.bits.is_elemwise && io.cmdIn.bits.ignoreB && io.ldbIn.fire && !bIdxQ.deq.valid))
}

class VecALU(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn  = Flipped(Decoupled(new VecALUCmd(params: VecParams)))
        val ldaIn  = Flipped(Decoupled(Vec(params.lane32Count, UInt(32.W))))
        val ldbIn  = Flipped(Decoupled(Vec(params.lane32Count, UInt(32.W))))
        val stbOut = Decoupled(Vec(params.lane32Count, UInt(32.W)))
        val stcOut = Decoupled(Vec(params.lane32Count, UInt(32.W)))
        val steOut = Output(Vec(params.lane32Count, UInt(32.W)))
    })
    // 内部指令流队列
    val cmdIn = Queue(io.cmdIn, 16, false, false)

    val minmax = Module(new MinMaxGroup(params)).io
    cmdIn <> minmax.cmdIn
    io.ldaIn <> minmax.ldaIn
    io.ldbIn <> minmax.ldbIn
    io.stbOut <> minmax.stbOut
    io.stcOut <> minmax.stcOut
    io.steOut <> minmax.steOut
}
