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
    // C/E write ports share byte-mask and data alignment.
    checkedUram.a.bits.id := cmdIn.bits.last.asUInt
    checkedUram.a.bits.port.zipWithIndex.foreach { case (p, port) =>
        val idx = port % uramPorts
        val req = if (port < uramPorts) cmdIn.bits.req0 else cmdIn.bits.req1
        val words = if (port < uramPorts) io.aluInC.bits else io.aluInE
        val address = SwizzleAddr(req.addr + (idx * 32).U, req.swizzleMBS)
        val byteEnable = VecInit.tabulate(32)(b => req.sz > (idx * 32 + b).U).asUInt
        val data = VecInit(words.slice(8 * idx, 8 * (idx + 1))).asUInt
        p.valid := io.aluInC.fire && (req.sz > (idx * 32).U)
        p.bits.address := Cat(address(params.uramAddrBits - 1, 5), 0.U(5.W))
        p.bits.byteEnable := byteEnable
        p.bits.data.foreach(_ := data)
        if (idx == 0) {
            p.bits.byteEnable := byteEnable << address(4, 0)
            p.bits.data.foreach(_ := data << Cat(address(4, 0), 0.U(3.W)))
            // Unaligned writes must fit inside this 32-byte port.
            assert(!p.valid || address(4, 0) === 0.U || (address(4, 0) +& req.sz) <= 32.U)
        }
    }
    // 响应信号接回 finish 信号
    checkedUram.d.ready := 1.B
    io.finish := checkedUram.d.valid && checkedUram.d.bits.id(0)
}
