package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.neouram.{URAMAccessChecker, URAMIf, URAMChannelParms, SwizzleAddr}
import rvtng.utils.URAMRange
import xs.utils.queue.FastQueue

class VecStuCmd(params: VecParams) extends Bundle {
    // 注意：写回允许一个额外通道，写回额外信息
    val req0 = new VecLSUReq(params)
    val req1 = new VecLSUReq(params)
    val uramRange = new URAMRange
    // 当某一个请求的最后一个 STORE 命令完成后，Scoreboard 逻辑更新，标记着指令执行流程结束
    val last = Bool()
}

class VecStu(params: VecParams, interruptSource: String = "neovec_uram_store") extends Module {
    private val uramPorts = params.vecBytes / 32
    private val channelParams = URAMChannelParms(
        portCount = 2 * uramPorts,
        portBytes = 32,
        idWidth = 1,
        uramParams = params.uramParms,
        fifoSize = 16,
        readable = false,
        writeable = true
    )
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new VecStuCmd(params)))
        // ALU 数据流入接口
        val aluInC = Flipped(Decoupled(Vec(params.lane32Count, UInt(32.W))))
        val aluInE = Input(Vec(params.lane32Count, UInt(32.W))) // 额外数据通道

        val uramIf = new URAMIf(channelParams)
        
        // 返回给前端，指示一条指令执行流程结束
        val finish = Output(Bool())
    })
    private val uramChecker = Module(new URAMAccessChecker(channelParams, interruptSource))
    io.uramIf <> uramChecker.io.out
    private val checkedUram = uramChecker.io.in
    // 输入 cmdIn 的队列
    val cmdIn = FastQueue(io.cmdIn, 16)
    // 当 cmdIn 和 aluIn 同时就绪时，发起 uramReq
    cmdIn.ready := io.aluInC.fire
    io.aluInC.ready := cmdIn.valid && checkedUram.a.ready
    checkedUram.a.valid := cmdIn.valid && io.aluInC.valid
    uramChecker.io.range := cmdIn.bits.uramRange
    // C 口连线
    checkedUram.a.bits.id := cmdIn.bits.last.asUInt
    checkedUram.a.bits.port.zipWithIndex.foreach{ case(p, ridx) => {
        if(ridx < uramPorts) {
            val idx = ridx
            p.valid := cmdIn.valid && io.aluInC.fire && (cmdIn.bits.req0.sz > (idx * 32).U)
            val rawAddrC = SwizzleAddr(cmdIn.bits.req0.addr + (idx * 32).U, cmdIn.bits.req0.swizzleMBS)
            p.bits.address := Cat(rawAddrC(params.uramAddrBits - 1, 5), 0.U(5.W))
            val rawBeC = VecInit.tabulate(32)(b => cmdIn.bits.req0.sz > (idx * 32 + b).U).asUInt
            p.bits.byteEnable := rawBeC
            p.bits.data.foreach(data => data := VecInit(io.aluInC.bits.slice(8 * idx, 8 * (idx + 1))).asUInt)
            if(idx == 0) {
                // 注意：对于小于 16Bytes 的非对齐访问，要求由外部完成自动填充 Padding
                p.bits.byteEnable := rawBeC << rawAddrC(4, 0) // 32 Bytes
                chisel3.assert(!cmdIn.valid || rawAddrC(4, 0) === 0.U || (rawAddrC(4, 0) +& cmdIn.bits.req0.sz) <= 32.U)
            }
        } else {
            val idx = ridx - uramPorts
            p.valid := cmdIn.valid && io.aluInC.fire && (cmdIn.bits.req1.sz > (idx * 32).U)
            val rawAddrE = SwizzleAddr(cmdIn.bits.req1.addr + (idx * 32).U, cmdIn.bits.req1.swizzleMBS)
            p.bits.address := Cat(rawAddrE(params.uramAddrBits - 1, 5), 0.U(5.W))
            val rawBeE = VecInit.tabulate(32)(b => cmdIn.bits.req1.sz > (idx * 32 + b).U).asUInt
            p.bits.byteEnable := rawBeE
            p.bits.data.foreach(data => data := VecInit(io.aluInE.slice(8 * idx, 8 * (idx + 1))).asUInt)
            if(idx == 0) {
                // 注意：对于小于 16Bytes 的非对齐访问，要求由外部完成自动填充 Padding
                p.bits.byteEnable := rawBeE << rawAddrE(4, 0) // 32 Bytes
                chisel3.assert(!cmdIn.valid || rawAddrE(4, 0) === 0.U || (rawAddrE(4, 0) +& cmdIn.bits.req0.sz) <= 32.U)
            }
        }
    }}
    // 响应信号接回 finish 信号
    checkedUram.d.ready := 1.B
    io.finish := checkedUram.d.valid && checkedUram.d.bits.id(0)
}
