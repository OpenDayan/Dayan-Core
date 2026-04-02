package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram.{AdvURAMReq, AdvURAMWResp, SwizzleAddr}

class VecStuCmd(params: VecParams) extends Bundle {
    // 注意：写回允许一个额外通道，写回额外信息
    val req0 = new VecLSUReq(params)
    val req1 = new VecLSUReq(params)
    // 当某一个请求的最后一个 STORE 命令完成后，Scoreboard 逻辑更新，标记着指令执行流程结束
    val last = Bool()
}

class VecStu(params: VecParams) extends Module {
    private val halfPorts = params.vecBytes / 8
    private val uramPorts = 2 * halfPorts
    private val uramChannel = uramPorts / params.uramPortPerChannel
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new VecStuCmd(params)))
        // ALU 数据流入接口
        val aluInC = Flipped(Decoupled(Vec(params.lane32Count, UInt(32.W))))
        val aluInE = Input(Vec(params.lane32Count, UInt(32.W))) // 额外数据通道

        val uramReq  = Vec(uramPorts, Decoupled(
            new AdvURAMReq(params.uramAddrBits, 2, 64)))
        val uramWData = Output(Vec(uramPorts, UInt(64.W)))

        val uramResp = Flipped(Vec(uramChannel, Decoupled(Vec(params.uramPortPerChannel,
            new AdvURAMWResp(params.uramAddrBits, 2, 64)))))
        
        // 返回给前端，指示一条指令执行流程结束
        val finish = Output(Bool())
    })
    // 输入 cmdIn 的队列
    val cmdIn = Queue(io.cmdIn, 16, false, false)
    // 追踪最后的请求组
    val respLastQ = Module(new Queue(Vec(uramChannel, Bool()), 4, false, false)).io
    // 当 cmdIn 和 aluIn 同时就绪时，发起 uramReq
    cmdIn.ready := io.aluInC.fire
    io.aluInC.ready := cmdIn.valid && respLastQ.enq.ready && VecInit.tabulate(uramChannel)(c => io.uramReq(c * params.uramPortPerChannel).ready).reduceTree(_ & _)
    io.uramWData := VecInit(io.aluInC.bits ++ io.aluInE).asTypeOf(io.uramWData)
    for(p <- 0 until halfPorts) {
        // C Ports
        io.uramReq(p).valid := cmdIn.valid && io.aluInC.fire && (cmdIn.bits.req0.sz > (p * 8).U)
        io.uramReq(p).bits.id := cmdIn.bits.last
        val rawAddrC = SwizzleAddr(cmdIn.bits.req0.addr + (p * 8).U, cmdIn.bits.req0.swizzleMBS)
        io.uramReq(p).bits.address := rawAddrC >> 3
        val rawBeC = VecInit.tabulate(8)(b => cmdIn.bits.req0.sz > (p * 8 + b).U).asUInt
        io.uramReq(p).bits.byteEnable := rawBeC
        // E Ports
        io.uramReq(p + halfPorts).valid := cmdIn.valid && io.aluInC.fire && (cmdIn.bits.req1.sz > (p * 8).U)
        io.uramReq(p + halfPorts).bits.id := cmdIn.bits.last
        val rawAddrE = SwizzleAddr(cmdIn.bits.req1.addr + (p * 8).U, cmdIn.bits.req1.swizzleMBS)
        io.uramReq(p + halfPorts).bits.address := rawAddrE >> 3
        val rawBeE = VecInit.tabulate(8)(b => cmdIn.bits.req1.sz > (p * 8 + b).U).asUInt
        io.uramReq(p + halfPorts).bits.byteEnable := rawBeE
        if(p == 0) {
            // UnAligned Address Handling
            // Note: We Only Support Sub-8-Bytes UnAligned Address with boundary aligned to 8B
            io.uramReq(p).bits.byteEnable := rawBeC << rawAddrC(2, 0)
            io.uramReq(p + halfPorts).bits.byteEnable := rawBeE << rawAddrE(2, 0)
            chisel3.assert(!cmdIn.valid || rawAddrC(2, 0) === 0.U || (rawAddrC(2, 0) +& cmdIn.bits.req0.sz) <= 8.U)
            chisel3.assert(!cmdIn.valid || rawAddrE(2, 0) === 0.U || (rawAddrE(2, 0) +& cmdIn.bits.req1.sz) <= 8.U)
        }
    }
    val lastGate = VecInit.tabulate(uramChannel)(c =>
        !respLastQ.deq.bits(c) || (io.uramResp(c).valid && io.uramResp(c).bits(0).id(0)
    )).reduceTree(_ & _)
    for(c <- 0 until uramChannel) {
        respLastQ.enq.bits(c) := io.uramReq(c * params.uramPortPerChannel).valid && io.uramReq(c * params.uramPortPerChannel).bits.id(0)
        io.uramResp(c).ready := !io.uramResp(c).bits(0).id(0) || (lastGate & respLastQ.deq.bits(c))
    }
    respLastQ.deq.ready := lastGate
    respLastQ.enq.valid := cmdIn.fire && cmdIn.bits.last
    io.finish := respLastQ.deq.fire
}
