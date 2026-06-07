package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

class VecCreditFIFO(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn  = Flipped(Decoupled(new VecALUCmd(params: VecParams)))
        val ldaIn  = Flipped(Decoupled(Vec(params.lane32Count, UInt(32.W))))
        val ldbIn  = Flipped(Decoupled(Vec(params.lane32Count, UInt(32.W))))
        val stbOut = Decoupled(Vec(params.lane32Count, UInt(32.W)))
        val stcOut = Decoupled(Vec(params.lane32Count, UInt(32.W)))
        val steOut = Output(Vec(params.lane32Count, UInt(32.W)))

        // 内部 Valid 硬流水接口
        val aluBusy = Input(Bool()) // ALU 部件需要多拍处理时，拉高 busy
        val aluReq = Output(Valid(new VecALUCmd(params: VecParams)))
        val a = Output(Vec(params.lane32Count, UInt(32.W)))
        val b = Output(Vec(params.lane32Count, UInt(32.W)))
        val aluResp = Input(Valid(new VecALUCmd(params: VecParams)))
        val c = Input(Vec(params.lane32Count, UInt(32.W)))
        val e = Input(Vec(params.lane32Count, UInt(32.W)))
    })

    // 内部使用 8 项的 Queue，实现 Credit FIFO。
    val ceFifo = Module(new Queue(new Bundle {
        val cmd = new VecALUCmd(params)
        val dat = Vec(params.lane32Count * 2, UInt(32.W))
    }, 8, false, false)).io
    ceFifo.enq.bits.cmd := io.aluResp.bits
    ceFifo.enq.bits.dat := io.c ++ io.e
    io.stbOut.bits := ceFifo.deq.bits.dat.slice(0, params.lane32Count)
    io.stcOut.bits := ceFifo.deq.bits.dat.slice(0, params.lane32Count)
    io.steOut := ceFifo.deq.bits.dat.slice(params.lane32Count, 2 * params.lane32Count)
    // Reduce 时候的特殊处理
    when(ceFifo.deq.bits.cmd.is_reduce) {
        // For 4Bytes write
        io.stcOut.bits := VecInit.tabulate(params.lane32Count)(i => ceFifo.deq.bits.dat(params.lane32Count - 1))
        io.steOut := VecInit.tabulate(params.lane32Count)(i => ceFifo.deq.bits.dat(2 * params.lane32Count - 1))
    }

    // Credit 计数器
    val credit = RegInit(8.U) // 初始化为 8 项
    credit := credit - io.aluReq.valid + ceFifo.deq.fire.asUInt

    // Credit 空了
    val emptyCredit = credit === 0.U

    ceFifo.enq.valid := io.aluResp.valid
    chisel3.assert(!(ceFifo.enq.valid & !ceFifo.enq.ready))

    // 指令传递
    io.aluReq.valid := io.cmdIn.fire
    io.aluReq.bits := io.cmdIn.bits
    io.a := io.ldaIn.bits
    io.b := io.ldbIn.bits

    // 输入流控处理
    io.ldaIn.ready := io.cmdIn.fire & io.cmdIn.bits.readA
    io.ldbIn.ready := io.cmdIn.fire & io.cmdIn.bits.readB
    io.cmdIn.ready := !io.aluBusy && (!io.cmdIn.bits.readA || io.ldaIn.valid) && (!io.cmdIn.bits.readB || io.ldbIn.valid) && !emptyCredit

    // 输出流控处理
    io.stbOut.valid := ceFifo.deq.fire && ceFifo.deq.bits.cmd.writeB
    io.stcOut.valid := ceFifo.deq.fire && ceFifo.deq.bits.cmd.writeC
    ceFifo.deq.ready := (io.stbOut.ready || !ceFifo.deq.bits.cmd.writeB) && (io.stcOut.ready || !ceFifo.deq.bits.cmd.writeC)
}

class VecALUCmd(params: VecParams) extends Bundle {
    val group = UInt(4.W)   // 选择运算器集群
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
    // 结果是否需要写入 C
    val writeC = Bool()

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
        // 内部 Valid 硬流水接口
        val aluBusy = Output(Bool()) // ALU 部件需要多拍处理时，拉高 busy
        val aluReq = Input(Valid(new VecALUCmd(params: VecParams)))
        val a = Input(Vec(params.lane32Count, UInt(32.W)))
        val b = Input(Vec(params.lane32Count, UInt(32.W)))
        val aluResp = Output(Valid(new VecALUCmd(params: VecParams)))
        val c = Output(Vec(params.lane32Count, UInt(32.W)))
        val e = Output(Vec(params.lane32Count, UInt(32.W)))
    })
    val aIdxGen = Wire(Vec(params.lane32Count, UInt(32.W)))
    for(idx <- 0 until params.lane32Count) {
        aIdxGen(idx) := io.aluReq.bits.idxBase + Mux(io.aluReq.bits.is_reduce, idx.U, 0.U)
    }
    val bIdxQ = Module(new Queue(Vec(params.lane32Count, UInt(32.W)), 4, true, false)).io
    io.aluResp := Pipe(io.aluReq, 1)
    // Stallable
    val core = Module(new VecElemReduceArray(ElemReduceArrayParams(
        latency = 1,
        log2N = params.log2Lane32Count,
        dataWidth = 64,
        opWidth = 3
    ),
    () => new VecMaxMinUnit,
    "VecElemReduceMaxMinArray"
    )).io
    core.reduce := io.aluReq.bits.is_pool || io.aluReq.bits.is_reduce
    core.stall := 0.B
    core.inValid := io.aluReq.valid
    core.inOp := io.aluReq.bits.groupOp
    core.a := aIdxGen.zip(io.a).map{ case(idx, dat) => Cat(idx, dat) }
    core.b := bIdxQ.deq.bits.zip(io.b).map{ case(idx, dat) => Cat(idx, dat) }
    val c = VecInit(core.c.map(_(31,  0)))
    val e = VecInit(core.c.map(_(63, 32)))
    io.c    := c
    io.e    := e
    bIdxQ.enq.bits := e
    bIdxQ.enq.valid := io.aluResp.valid && io.aluResp.bits.writeB
    bIdxQ.deq.ready := !io.aluReq.bits.is_elemwise && !io.aluReq.bits.ignoreB && io.aluReq.valid
    chisel3.assert(!(io.aluReq.valid && !bIdxQ.enq.ready))
    chisel3.assert(!(!io.aluReq.bits.is_elemwise && !io.aluReq.bits.ignoreB && io.aluReq.valid && !bIdxQ.deq.valid))

    // 流控
    io.aluBusy := 0.B
}

class AddSubGroup(params: VecParams) extends Module {
    val io = IO(new Bundle {
        // 内部 Valid 硬流水接口
        val aluBusy = Output(Bool()) // ALU 部件需要多拍处理时，拉高 busy
        val aluReq = Input(Valid(new VecALUCmd(params: VecParams)))
        val a = Input(Vec(params.lane32Count, UInt(32.W)))
        val b = Input(Vec(params.lane32Count, UInt(32.W)))
        val aluResp = Output(Valid(new VecALUCmd(params: VecParams)))
        val c = Output(Vec(params.lane32Count, UInt(32.W)))
    })
    io.aluResp := Pipe(io.aluReq, 2)
    // Stallable
    val core = Module(new VecElemReduceArray(ElemReduceArrayParams(
        latency = 2,
        log2N = params.log2Lane32Count,
        dataWidth = 32,
        opWidth = 5
    ),
    () => new FPAddSubUnit,
    "VecElemReduceFPAddSubArray"
    )).io
    core.reduce := io.aluReq.bits.is_pool || io.aluReq.bits.is_reduce
    core.stall := 0.B
    core.inValid := io.aluReq.valid
    core.inOp := io.aluReq.bits.groupOp
    core.a := io.a
    core.b := io.b
    io.c    := core.c
    // 流控
    io.aluBusy := 0.B
}

class MulGroup(params: VecParams) extends Module {
    val io = IO(new Bundle {
        // 内部 Valid 硬流水接口
        val aluBusy = Output(Bool()) // ALU 部件需要多拍处理时，拉高 busy
        val aluReq = Input(Valid(new VecALUCmd(params: VecParams)))
        val a = Input(Vec(params.lane32Count, UInt(32.W)))
        val b = Input(Vec(params.lane32Count, UInt(32.W)))
        val aluResp = Output(Valid(new VecALUCmd(params: VecParams)))
        val c = Output(Vec(params.lane32Count, UInt(32.W)))
    })
    io.aluResp := Pipe(io.aluReq, 3)
    // Stallable
    val core = Module(new VecElemReduceArray(ElemReduceArrayParams(
        latency = 3,
        log2N = params.log2Lane32Count,
        dataWidth = 32,
        opWidth = 5,
        fixedMode = 1
    ),
    () => new MulUnit,
    "VecElemMulArray"
    )).io
    core.reduce := 0.B
    core.stall := 0.B
    core.inValid := io.aluReq.valid
    core.inOp := io.aluReq.bits.groupOp
    core.a := io.a
    core.b := io.b
    io.c    := core.c
    // 流控
    io.aluBusy := 0.B
}

class SFUGroup(params: VecParams) extends Module {
    val sfuLaneWidth = params.lane32Count / params.sfuScale
    val log2SfuLaneWidth = log2Ceil(sfuLaneWidth)
    val io = IO(new Bundle {
        // 内部 Valid 硬流水接口
        val aluBusy = Output(Bool()) // ALU 部件需要多拍处理时，拉高 busy
        val aluReq = Input(Valid(new VecALUCmd(params: VecParams)))
        val a = Input(Vec(params.lane32Count, UInt(32.W)))
        val aluResp = Output(Valid(new VecALUCmd(params: VecParams)))
        val c = Output(Vec(params.lane32Count, UInt(32.W)))
    })
    io.aluResp := Pipe(io.aluReq, 9 + params.sfuScale - 1)
    // 内部打拍逻辑
    val inBeat = RegInit(0.U(params.log2SfuScale.W))
    when(io.aluReq.valid || inBeat =/= 0.U) {
        inBeat := Mux(inBeat === (params.sfuScale - 1).U, 0.U, inBeat + 1.U)
    }
    io.aluBusy := inBeat =/= 0.U
    // 对输入暂存一拍
    val a = Reg(Vec(params.sfuScale - 1, Vec(sfuLaneWidth, UInt(32.W))))
    when(io.aluReq.valid && !io.aluBusy) {
        a := VecInit(io.a.slice(sfuLaneWidth, params.lane32Count)).asTypeOf(a)
    }
    // Stallable
    val core = Module(new VecUnaryArray(UnaryArrayParams(
        latency = 9,
        log2N = params.log2Lane32Count - params.log2SfuScale,
        dataWidth = 32,
        opWidth = 5
    ),
    () => new SFUUnit,
    "UnarySFUArray"
    )).io
    core.stall := 0.B
    core.inValid := io.aluReq.valid || io.aluBusy
    core.inOp := Mux(io.aluReq.valid, io.aluReq.bits.groupOp, RegEnable(io.aluReq.bits.groupOp, io.aluReq.valid))
    when(!io.aluBusy) {
        core.a := io.a.slice(0, sfuLaneWidth)
    }.otherwise {
        core.a := a(inBeat - 1.U)
    }
    // 对输出暂存一拍
    val c = Reg(Vec(params.sfuScale - 1, Vec(sfuLaneWidth, UInt(32.W))))
    val outBeat = RegInit(0.U(params.log2SfuScale.W))
    when(core.outValid || outBeat =/= 0.U) {
        outBeat := Mux(outBeat === (params.sfuScale - 1).U, 0.U, outBeat + 1.U)
    }
    for(b <- 0 until params.sfuScale - 1) {
        when(outBeat === b.U && core.outValid) {
            c(b) := core.c
        }
    }
    io.c := c.asTypeOf(Vec((params.sfuScale - 1) * sfuLaneWidth, UInt(32.W))) ++ core.c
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
    // 软流水 + Credit FIFO -> 硬流水
    val repipe = Module(new VecCreditFIFO(params)).io
    repipe.cmdIn <> cmdIn
    repipe.ldaIn <> io.ldaIn
    repipe.ldbIn <> io.ldbIn
    repipe.stbOut <> io.stbOut
    repipe.stcOut <> io.stcOut
    repipe.steOut <> io.steOut

    val cvt = Module(new VecCVTGroup(params)).io
    cvt.aluReq := repipe.aluReq
    cvt.aluReq.valid := repipe.aluReq.valid && repipe.aluReq.bits.group === VecGroupCode.CVT
    cvt.a := repipe.a
    cvt.b := repipe.b

    val minmax = Module(new MinMaxGroup(params)).io
    minmax.aluReq := repipe.aluReq
    minmax.aluReq.valid := repipe.aluReq.valid && repipe.aluReq.bits.group === VecGroupCode.MINMAX
    minmax.a := repipe.a
    minmax.b := repipe.b

    val addsub = Module(new AddSubGroup(params)).io
    addsub.aluReq := repipe.aluReq
    addsub.aluReq.valid := repipe.aluReq.valid && repipe.aluReq.bits.group === VecGroupCode.ADDSUB
    addsub.a := repipe.a
    addsub.b := repipe.b

    val mul = Module(new MulGroup(params)).io
    mul.aluReq := repipe.aluReq
    mul.aluReq.valid := repipe.aluReq.valid && repipe.aluReq.bits.group === VecGroupCode.MUL
    mul.a := repipe.a
    mul.b := repipe.b

    val sfu = Module(new SFUGroup(params)).io
    sfu.aluReq := repipe.aluReq
    sfu.aluReq.valid := repipe.aluReq.valid && repipe.aluReq.bits.group === VecGroupCode.SFU
    sfu.a := repipe.a

    val unitSeq = Seq(cvt, minmax, addsub, mul, sfu)
    val eSeq = Seq(cvt, minmax)
    
    repipe.c := Mux1H(unitSeq.map(_.aluResp.valid), unitSeq.map(_.c))
    repipe.aluBusy := VecInit(unitSeq.map(_.aluBusy)).reduceTree(_ | _)
    repipe.aluResp.valid := VecInit(unitSeq.map(_.aluResp.valid)).reduceTree(_ | _)
    repipe.aluResp.bits := Mux1H(unitSeq.map(_.aluResp.valid), unitSeq.map(_.aluResp.bits))

    repipe.e := Mux1H(eSeq.map(_.aluResp.valid), eSeq.map(_.e))
}
