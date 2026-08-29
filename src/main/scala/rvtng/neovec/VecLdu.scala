package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.neouram.{URAMAccessChecker, URAMIf, URAMChannelParms, SwizzleAddr}
import rvtng.utils.URAMRange
import xs.utils.queue.FastQueue

class VecLduCmd(params: VecParams) extends Bundle {
    val req = new VecLSUReq(params)
    val uramRange = new URAMRange
    // 仅在 Reduce / Pool 操作中有效
    // - 表示该 Load 是否来自 ALU 的结果
    val is_alu = Bool()
    // 仅在 Elementwise 操作中有效
    val is_broadcast = Bool()
    val is_data_broadcast = Bool()
    // Padding Value，对于无效请求的位，返回的值
    val paddingValue = PaddingType()
}

/*
* Vec 加载模块，目前设计中，约束仅支持一组四个 Ports == 4 * 8 == 32Bytes 以简化实现
* */
class VecLdu(params: VecParams, interruptSource: String = "neovec_uram_load") extends Module {
    private val uramPorts = params.vecBytes / 32
    private val channelParams = URAMChannelParms(
        portCount = uramPorts,
        portBytes = 32,
        idWidth = 0,
        uramParams = params.uramParms,
        readable = true,
        writeable = false
    )
    val io = IO(new Bundle {
        // 指令流
        val cmdIn = Flipped(Decoupled(new VecLduCmd(params)))
        // ALU 数据流入接口
        val aluIn = Flipped(Decoupled(Vec(params.lane32Count, UInt(32.W))))

        val uramIf = new URAMIf(channelParams)

        // ALU 数据流出接口
        val aluOut = Decoupled(Vec(params.lane32Count, UInt(32.W)))
    })

    private val uramChecker = Module(new URAMAccessChecker(channelParams, interruptSource))
    io.uramIf <> uramChecker.io.out
    private val checkedUram = uramChecker.io.in

    // 内部指令流队列
    val cmdIn = Queue(io.cmdIn, 8, false, false)

    // 内部数据队列
    // Keep the wide ALU datapath behind a registered queue head. A regular
    // Queue exposes its storage-array read directly to the downstream ALU.
    val regQ = Module(new FastQueue(Vec(params.lane32Count, UInt(32.W)), 8)).io
    io.aluOut <> regQ.deq

    // 第一部分负责 指令流 -> URAM Req & Resp Info Q
    // 数据来源包括 URAM、Padding、ALU 环回和本地保存的广播数据。
    // 响应信息随请求排队，以保持数据源和在途响应一一对应。
    class UramRespInfo extends Bundle {
        val sz = UInt((log2Ceil(params.vecBytes + 1)).W)
        // - 表示该 Load 是否来自 ALU 的结果
        val is_alu = Bool()
        // 仅在 Elementwise 操作中有效
        val is_broadcast = Bool()
        val is_data_broadcast = Bool()
        val broadcast_data = UInt(32.W)
        // Padding Value，对于无效请求的位，返回的值
        val paddingValue = PaddingType()
    }

    // Resp Info Q
    val respInfoQ = Module(new Queue(new UramRespInfo, 16, false, false)).io
    respInfoQ.enq.valid := cmdIn.fire
    respInfoQ.enq.bits.sz := cmdIn.bits.req.sz
    respInfoQ.enq.bits.is_alu := cmdIn.bits.is_alu
    respInfoQ.enq.bits.is_broadcast := cmdIn.bits.is_broadcast
    respInfoQ.enq.bits.is_data_broadcast := cmdIn.bits.is_data_broadcast
    respInfoQ.enq.bits.broadcast_data := cmdIn.bits.req.addr
    respInfoQ.enq.bits.paddingValue := cmdIn.bits.paddingValue

    // cmdIn.ready := respInfoQ.enq.ready && (io.uramReq(0).ready || cmdIn.bits.is_alu)
    cmdIn.ready := respInfoQ.enq.ready && (checkedUram.a.ready || cmdIn.bits.is_alu)
    uramChecker.io.range := cmdIn.bits.uramRange

    for(p <- 0 until uramPorts) {
        // io.uramReq(p).valid := cmdIn.fire && (cmdIn.bits.req.sz > (p * 8).U) && !cmdIn.bits.is_alu
        // val rawAddr = SwizzleAddr(cmdIn.bits.req.addr + (p * 8).U, cmdIn.bits.req.swizzleMBS)
        // io.uramReq(p).bits.address := rawAddr >> 3
        // io.uramReq(p).bits.id := 0.U
        // io.uramReq(p).bits.byteEnable := 255.U
        // Data broadcasts use an empty request as an ordered response token.
        checkedUram.a.bits.port(p).valid := cmdIn.fire && (cmdIn.bits.req.sz > (p * 32).U) &&
            !cmdIn.bits.is_alu && !cmdIn.bits.is_data_broadcast
        val rawAddr = SwizzleAddr(cmdIn.bits.req.addr + (p * 32).U, cmdIn.bits.req.swizzleMBS)
        checkedUram.a.bits.port(p).bits.address := rawAddr(params.uramAddrBits - 1, 0)
        checkedUram.a.bits.port(p).bits.byteEnable := VecInit.tabulate(32)(i => cmdIn.bits.req.sz > (i + p * 32).U).asUInt
    }
    checkedUram.a.valid := cmdIn.fire && (cmdIn.bits.req.sz =/= 0.U) && !cmdIn.bits.is_alu
    checkedUram.a.bits.id := 0.U

    // 第二部分负责根据 respInfoQ，选择合适的数据源，填入写回数据队列 regQ
    // for(c <- 0 until uramChannel) {
    //     io.uramResp(c).ready := regQ.enq.ready && respInfoQ.deq.valid && !respInfoQ.deq.bits.is_alu && (respInfoQ.deq.bits.sz =/= 0.U)
    // }
    checkedUram.d.ready := regQ.enq.ready && respInfoQ.deq.valid && !respInfoQ.deq.bits.is_alu && (respInfoQ.deq.bits.sz =/= 0.U)
    io.aluIn.ready    := regQ.enq.ready && respInfoQ.deq.valid &&  respInfoQ.deq.bits.is_alu && (respInfoQ.deq.bits.sz =/= 0.U)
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

    val rawURAMData = checkedUram.d.bits.data.getOrElse(0.U.asTypeOf(Vec(uramPorts, UInt(256.W))))
    val padValues = VecInit.tabulate(params.lane32Count)(idx => {
        val wId = idx % 8
        val pId = idx / 8
        Mux(respInfoQ.deq.bits.is_broadcast,
            Mux(respInfoQ.deq.bits.is_data_broadcast,
                respInfoQ.deq.bits.broadcast_data,
                rawURAMData(0)(31, 0)
            ),
            Mux(respInfoQ.deq.bits.sz > (idx * 4).U,
                Mux(respInfoQ.deq.bits.is_alu, io.aluIn.bits(idx), rawURAMData(pId)(wId * 32 + 31, wId * 32)),
                padValue
            )
        )
    })

    // 第三部分入队逻辑
    regQ.enq.bits := padValues
    regQ.enq.valid := respInfoQ.deq.valid && ((respInfoQ.deq.bits.sz === 0.U) || (respInfoQ.deq.bits.is_alu && io.aluIn.valid) || (!respInfoQ.deq.bits.is_alu && checkedUram.d.valid))
}
