package rvtng.neouram

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram.UltraRAM1RW

class PartialURAM(params: URAMParms, channels: Seq[URAMChannelParms], stages: Seq[Int] = Seq(5, 9)) extends Module {
    val io = IO(new Bundle{
        val ifs = MixedVec(channels.map(iter => Flipped(new URAMIf(iter))))
    })

    // 生成 SyncBar
    var curSrcId: Int = 0
    val syncBars = channels.zipWithIndex.map{ case (channel, idx) => {
        val syncBar = Module(new SyncBar(channel, curSrcId)).io
        curSrcId = curSrcId + channel.portCount
        syncBar.reqIn <> io.ifs(idx).a
        syncBar.respOut <> io.ifs(idx).d
        syncBar
    }}

    // srcId 位宽
    print("URAM Generated With " + curSrcId.toString() + " Ports \n")
    private val srcIdWidth = log2Ceil(curSrcId)
    val syncReq     = syncBars.map(_.reqOut).foldLeft(Seq.empty[Vec[DecoupledIO[URAMInternReq]]])((l, r) => l ++ r)
    val syncRespSel = syncBars.map(_.respSel).foldLeft(Seq.empty[Vec[UInt]])((l, r) => l ++ r)
    val syncRespIn  = syncBars.map(_.respIn).foldLeft(Seq.empty[Vec[DecoupledIO[URAMInternResp]]])((l, r) => l ++ r)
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
        val arb = Module(new MultiStageArbiter(new URAMInternReq(params, srcIdWidth), stages, curSrcId)).io
        arb.in.zip(syncReq).zipWithIndex.foreach{ case((arb, reqs), idx) => {
            val log2PortBank = log2Ceil(reqs.length)
            val selIdx = b.U(log2PortBank - 1 , 0)
            val selReq = reqs(selIdx)
            val hit = selReq.bits.address(params.log2Bank + 3 - 1, log2PortBank + 3) === b.U(params.log2Bank - 1, log2PortBank)
            arb.bits := selReq.bits
            arb.valid := selReq.valid && hit
            syncReqReady(idx)(b) := arb.ready && hit
        }}

        // 连接有效输入
        val uram = Module(new UltraRAM1RW(params.uramBankSize / 8, 64, b))
        uram.en0      := arb.out.fire
        uram.we0      := arb.out.bits.writeEnable
        uram.be0      := arb.out.bits.byteEnable
        uram.wdata0   := arb.out.bits.data
        uram.addr0    := arb.out.bits.address(params.addrWidth - 1, params.log2Bank + 3)

        // SRAM -> 输出，做一个 3 项的 Credit FIFO
        val credit = RegInit(3.U)
        arb.out.ready := credit =/= 0.U
        val cFifo = Module(new Queue(new URAMInternResp(params, srcIdWidth), 3, false, false)).io
        credit := Mux(arb.out.fire ^ cFifo.enq.fire,
            Mux(cFifo.enq.fire, credit + 1.U, credit - 1.U), credit
        )
        cFifo.enq.bits.data := uram.rdata0
        cFifo.enq.bits.src := RegNext(RegNext(arb.out.bits.src))
        cFifo.enq.valid := RegNext(RegNext(arb.out.fire))
        chisel3.assert(!(cFifo.enq.valid && !cFifo.enq.ready))

        cFifo.deq
    }}
    
    sramResp.zipWithIndex.foreach{ case(cFifo, b) => {
        // Deq 的握手逻辑
        // CAM 方法：扫描所有 Port 的对应 Bank，检查 Sel、检查 Ready，完成握手。
        // cFifo.ready := VecInit(syncRespSel.zip(syncRespIn).zipWithIndex.map{ case((respSels, resps), idx) => {
        //     val log2PortBank = log2Ceil(resps.length)
        //     val selIdx = b.U(log2PortBank - 1 , 0)
        //     // val hit = respSels(selIdx) === b.U
        //     val hit = cFifo.bits.src === idx.U && respSels(selIdx)(params.log2Bank - 1, log2PortBank) === selIdx(params.log2Bank - 1, log2PortBank)
        //     chisel3.assert(!hit || respSels(selIdx)(log2PortBank - 1, 0) === selIdx)
        //     // 由于 Credit 机制存在，当 hit 的时候， resps一定 ready？
        //     chisel3.assert(!(cFifo.valid && hit && !resps(selIdx).ready), "when hit, resp must be ready.")
        //     // resps(selIdx).ready && hit
        //     hit
        // }}).asUInt.orR
        // RAM 方法：先使用 cFifo.bits.src 索引出需要的 respSel，之后再比较判定是否命中
        // 先构建索引
        val respSelRange = VecInit(syncRespSel.map(iter => {
            val log2PortBank = log2Ceil(iter.length)
            val selIdx = b.U(log2PortBank - 1 , 0)
            iter(selIdx)
        }))
        // val respSrcRange = VecInit(syncRespIn.map(iter => {
        //     val log2PortBank = log2Ceil(iter.length)
        //     val selIdx = b.U(log2PortBank - 1 , 0)
        //     iter(selIdx).bits.src
        // }))
        // 使用索引判定命中后，直接握手
        val sel = respSelRange(cFifo.bits.src)
        cFifo.ready := sel === b.U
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
    def apply(uramIfs: Seq[URAMIf], stages: Seq[Int] = Seq(5, 9)): Module = {
        uramIfs.foreach(iter => require(iter.params.uramParams == uramIfs(0).params.uramParams))
        val m = Module(new PartialURAM(
            uramIfs(0).params.uramParams,
            uramIfs.map(_.params),
            stages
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
        URAMChannelParms(portCount = 2, portBytes = 32, writeable = false),

        // Vec Load B
        URAMChannelParms(portCount = 2, portBytes = 32, writeable = false),

        // Vec Store C
        URAMChannelParms(portCount = 2, portBytes = 32, readable = false),
    
        // Vec Store E
        URAMChannelParms(portCount = 2, portBytes = 32, readable = false),

        // Direct Load/Store
        URAMChannelParms(portCount = 1, portBytes = 64)
    ), Seq(8, 8)),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/PartialURAM")
  )
}

