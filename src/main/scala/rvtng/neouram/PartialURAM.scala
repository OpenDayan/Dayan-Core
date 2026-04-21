package rvtng.neouram

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram.UltraRAM1RW

class PartialURAM(params: URAMParms, channels: Seq[URAMChannelParms]) extends Module {
    val io = IO(new Bundle{
        val ifs = MixedVec(channels.map(iter => Flipped(new URAMIf(iter))))
    })

    // 生成 SyncBar
    val maxSrcId = channels.map(_.portCount).reduce(_ + _)
    private val srcIdWidth = log2Ceil(maxSrcId)
    var curSrcId: Int = 0
    val syncBars = channels.zipWithIndex.map{ case (channel, idx) => {
        val syncBar = Module(new SyncBar(channel, curSrcId, srcIdWidth)).io
        curSrcId = curSrcId + channel.portCount
        syncBar.reqIn <> io.ifs(idx).a
        syncBar.respOut <> io.ifs(idx).d
        syncBar
    }}

    // srcId 位宽
    print("URAM Generated With " + curSrcId.toString() + " Ports \n")
    val syncReq      = syncBars.map(_.reqOut).foldLeft(Seq.empty[Vec[DecoupledIO[URAMInternReq]]])((l, r) => l ++ r)
    val syncReqDelay = syncReq.map(x => VecInit(x.map(y => RegEnable(y.bits, y.valid))))
    val syncRespSel  = syncBars.map(_.respSel).foldLeft(Seq.empty[Vec[UInt]])((l, r) => l ++ r)
    val syncRespIn   = syncBars.map(_.respIn).foldLeft(Seq.empty[Vec[DecoupledIO[URAMInternResp]]])((l, r) => l ++ r)
    require(syncReq.length == curSrcId)

    // Sync --REQ--> SRAM 的握手信号
    val syncReqReady = Wire(Vec(curSrcId, Vec(params.uramBank, Bool())))

    syncReq.zip(syncReqReady).foreach{ case(reqs, readyVec) => {
        // reqs 共占据 reqs.length 个连续 Bank，且其中第 m 个端口，对应 reqs.length * k + m, 0 <= k < params.uramBank 号 Bank。
        val readys = readyVec.asTypeOf(Vec(params.uramBank / reqs.length, UInt(reqs.length.W))).reduceTree(_ | _).asBools
        reqs.zip(readys).foreach{ case(req, ready) => {
            req.ready := ready
        }}
    }}

    // SRAM 实例化
    // URAM (2-Cycle Latency) Generation
    // for(b <- 0 until params.uramBank) {
    val sramResp = VecInit.tabulate(params.uramBank){b => {
        // MultiStageArbiter，对有效输入做仲裁
        // val arb = Module(new MultiStageArbiter(new URAMInternReq(params, srcIdWidth), stages, curSrcId)).io
        val arb = Module(new AtomicArbiter(new URAMInternReq(params, srcIdWidth), curSrcId)).io
        arb.in.zip(syncReqDelay).zip(arb.inDelay).zip(syncReq).zipWithIndex.foreach{ case((((arbi, reqDelays), arbd), reqs), idx) => {
            val log2PortBank = log2Ceil(reqs.length)
            val selIdx = b.U(log2PortBank - 1 , 0)
            val selReq = reqs(selIdx)
            val selReqDelay = reqDelays(selIdx)
            val hit = selReq.bits.address(params.log2Bank + 3 - 1, log2PortBank + 3) === b.U(params.log2Bank - 1, log2PortBank)
            arbi.bits := selReq.bits
            arbd := selReqDelay
            arbi.valid := selReq.valid && hit
            syncReqReady(idx)(b) := arbi.ready && hit
        }}

        // 连接有效输入
        val uram = Module(new UltraRAM1RW(params.uramBankSize / 8, 64, b, true))
        uram.en0      := arb.out.fire
        uram.we0      := arb.out.bits.writeEnable
        uram.be0      := arb.out.bits.byteEnable
        uram.wdata0   := arb.out.bits.data
        uram.addr0    := arb.out.bits.address(params.addrWidth - 1, params.log2Bank + 3)

        // Arbiter 之后为无阻塞逻辑
        arb.out.ready := 1.B
        val rawResp = Wire(Valid(new URAMInternResp(params, srcIdWidth)))
        rawResp.valid := RegNext(RegNext(arb.out.fire))
        rawResp.bits.src := RegNext(RegNext(arb.out.bits.src))
        rawResp.bits.data := uram.rdata0
        rawResp
    }}
    
    sramResp.zipWithIndex.foreach{ case(rawResp, b) => {
        val respSelRange = VecInit(syncRespSel.map(iter => {
            val log2PortBank = log2Ceil(iter.length)
            val selIdx = b.U(log2PortBank - 1 , 0)
            iter(selIdx)
        }))
        val sel = respSelRange(rawResp.bits.src)
        // 检查丢拍的 assert
        chisel3.assert(!rawResp.valid || sel === b.U)
    }}

    syncRespIn.zip(syncRespSel).foreach{ case(resps, sels) => {
        val log2PortBank = log2Ceil(resps.length)
        resps.zip(sels).zipWithIndex.foreach{ case ((resp, sel), index) => {
            val realSel = sel(params.log2Bank - 1, log2PortBank)
            chisel3.assert(index.U(log2PortBank.W) === sel(log2PortBank - 1, 0))
            // 构建输入范围
            val selRange = VecInit.tabulate(params.uramBank / (1 << log2PortBank))(i => {
                val r = Wire(new Bundle {
                    val valid = Bool()
                    val bits = new URAMInternResp(params, srcIdWidth)
                })
                r.valid := sramResp(i * (1 << log2PortBank) + index).valid
                r.bits := sramResp(i * (1 << log2PortBank) + index).bits
                r
            })
            resp.valid := selRange(realSel).valid
            resp.bits := selRange(realSel).bits
        }}
    }}

}


object PartialURAM extends App {
    def apply(uramIfs: Seq[URAMIf]): Module = {
        uramIfs.foreach(iter => require(iter.params.uramParams == uramIfs(0).params.uramParams))
        val m = Module(new PartialURAM(
            uramIfs(0).params.uramParams,
            uramIfs.map(_.params)
        ))
        m.io.ifs.zip(uramIfs).foreach{ case(s, m) => s <> m }
        m
    }
  ChiselStage.emitSystemVerilog(
    new PartialURAM(URAMParms(), Seq(
        // Mat A
        URAMChannelParms(portCount = 8, portBytes = 32, writeable = false),
        // Mat B
        URAMChannelParms(portCount = 8, portBytes = 32, writeable = false),
        // Mat C Load + Store
        URAMChannelParms(portCount = 1, portBytes = 32, readable  = false),
        URAMChannelParms(portCount = 1, portBytes = 32, writeable = false),

        // DMA Load
        URAMChannelParms(portCount = 8, portBytes = 8, writeable = false),
        // DMA Store
        URAMChannelParms(portCount = 8, portBytes = 8, readable = false),

        // Vec Load A
        URAMChannelParms(portCount = 1, portBytes = 32, writeable = false),

        // Vec Load B
        URAMChannelParms(portCount = 1, portBytes = 32, writeable = false),

        // Vec Store CE
        URAMChannelParms(portCount = 2, portBytes = 32, readable = false),

        // Direct Load/Store
        URAMChannelParms(portCount = 1, portBytes = 64)
    )),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/PartialURAM")
  )
}

