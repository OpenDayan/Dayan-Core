package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram.{AdvURAMReq, AdvURAMResp, SwizzleAddr}

class VecLduCmd(params: VecParams) extends Bundle {
    val req = new VecLSUReq(params)
    // 仅在 Reduce / Pool 操作中有效
    // - 表示该 Load 是否来自 ALU 的结果
    val is_alu = Bool()
    // 仅在 Elementwise 操作中有效
    val is_broadcast = Bool()
    // Padding Value，对于无效请求的位，返回的值
    val paddingValue = PaddingType()
}

/*
* Vec 加载模块，目前设计中，约束仅支持一组四个 Ports == 4 * 8 == 32Bytes 以简化实现
* */
class VecLdu(params: VecParams) extends Module {
    private val uramPorts = params.vecBytes / 8
    require(uramPorts == 4)
    private val uramChannel = uramPorts / params.uramPortPerChannel
    val io = IO(new Bundle {
        // 指令流
        val cmdIn = Flipped(Decoupled(new VecLduCmd(params)))
        // ALU 数据流入接口
        val aluIn = Flipped(Decoupled(Vec(params.lane32Count, UInt(32.W))))

        // URAM REQ
        val uramReq  = Vec(uramPorts, Decoupled(
           new AdvURAMReq(params.uramAddrBits, 2, 64)))

        // URAM RESP
        val uramResp = Flipped(Vec(uramChannel, Decoupled(Vec(params.uramPortPerChannel,
           new AdvURAMResp(params.uramAddrBits, 2, 64)))))

        // ALU 数据流出接口
        val aluOut = Decoupled(Vec(params.lane32Count, UInt(32.W)))
    })

    // 内部指令流队列
    val cmdIn = Queue(io.cmdIn, 8, false, false)

    // 内部数据队列
    val regQ = Module(new Queue(Vec(params.lane32Count, UInt(32.W)), 8, false, false)).io
    io.aluOut <> regQ.deq

    // 第一部分负责 指令流 -> URAM Req & Resp Info Q
    // 数据来源有三组，真实 URAM 请求、空请求（Padding）、ALU 环回请求
    // 因此需要，记录请求源 Sz，是否来自 Alu 以及 Padding Type
    class UramRespInfo extends Bundle {
        val sz = UInt((log2Ceil(params.vecBytes) + 1).W)
        // - 表示该 Load 是否来自 ALU 的结果
        val is_alu = Bool()
        // 仅在 Elementwise 操作中有效
        val is_broadcast = Bool()
        // Padding Value，对于无效请求的位，返回的值
        val paddingValue = PaddingType()
    }

    // Resp Info Q
    val respInfoQ = Module(new Queue(new UramRespInfo, 16, false, false)).io
    respInfoQ.enq.valid := cmdIn.fire
    respInfoQ.enq.bits.sz := cmdIn.bits.req.sz
    respInfoQ.enq.bits.is_alu := cmdIn.bits.is_alu
    respInfoQ.enq.bits.is_broadcast := cmdIn.bits.is_broadcast
    respInfoQ.enq.bits.paddingValue := cmdIn.bits.paddingValue

    cmdIn.ready := respInfoQ.enq.ready && (io.uramReq(0).ready || cmdIn.bits.is_alu)

    for(p <- 0 until uramPorts) {
        io.uramReq(p).valid := cmdIn.fire && (cmdIn.bits.req.sz > (p * 8).U) && !cmdIn.bits.is_alu
        val rawAddr = SwizzleAddr(cmdIn.bits.req.addr + (p * 8).U, cmdIn.bits.req.swizzleMBS)
        io.uramReq(p).bits.address := rawAddr >> 3
        io.uramReq(p).bits.id := 0.U
        io.uramReq(p).bits.byteEnable := 255.U
    }

    // 第二部分负责根据 respInfoQ，选择合适的数据源，填入写回数据队列 regQ
    for(c <- 0 until uramChannel) {
        io.uramResp(c).ready := regQ.enq.ready && respInfoQ.deq.valid && !respInfoQ.deq.bits.is_alu && (respInfoQ.deq.bits.sz =/= 0.U)
    }
    io.aluIn.ready := regQ.enq.ready && respInfoQ.deq.valid && respInfoQ.deq.bits.is_alu && (respInfoQ.deq.bits.sz =/= 0.U)
    respInfoQ.deq.ready := regQ.enq.fire

    val padMapping: Seq[(PaddingType.Type, UInt)] = Seq(
        PaddingType.MaxFlt32 -> "h7F800000".U(32.W),   // 32-bit 浮点最大正数表示
        PaddingType.MinFlt32 -> "hFF800000".U(32.W),   // 32-bit 浮点最小负数表示
        PaddingType.MaxS32   -> "h7FFFFFFF".U(32.W),   // 有符号 32-bit 最大值
        PaddingType.MinS32   -> "h80000000".U(32.W),   // 有符号 32-bit 最小值
        PaddingType.MaxU32   -> "hFFFFFFFF".U(32.W),   // 无符号 32-bit 最大值
        PaddingType.Zero     -> 0.U(32.W)
    )
    val padValue = MuxLookup(respInfoQ.deq.bits.paddingValue, 0.U(32.W))(padMapping.map { case (k, v) => k -> v})

    val padValues = VecInit.tabulate(params.lane32Count)(idx => {
        val hi = idx % 2
        val gId = idx / 2
        val cId = gId / params.uramPortPerChannel
        val pId = gId % params.uramPortPerChannel
        Mux(respInfoQ.deq.bits.is_broadcast,
            io.uramResp(0).bits(0).data(31, 0),
            Mux(respInfoQ.deq.bits.sz > (idx * 4).U,
                Mux(respInfoQ.deq.bits.is_alu, io.aluIn.bits(idx), io.uramResp(cId).bits(pId).data(hi * 32 + 31, hi * 32)),
                padValue
            )
        )
    })

    // 第三部分入队逻辑
    regQ.enq.bits := padValues
    regQ.enq.valid := respInfoQ.deq.valid && ((respInfoQ.deq.bits.sz === 0.U) || (respInfoQ.deq.bits.is_alu && io.aluIn.valid) || (!respInfoQ.deq.bits.is_alu && io.uramResp(0).valid))
}
