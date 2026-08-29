package rvtng.neouram

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import xs.utils.queue.FastQueue

// 单个通道的 Sync Barrier
class SyncBarV2(params: URAMChannelParms, srcId: Int, srcIdWidth: Int) extends Module {
    // 计算当前模块最大的 srcId，使用最大 srcId 为依据初始化 InternReq 和 InternResp 的 srcId 位数
    val io = IO(new Bundle {
        val reqIn = Flipped(Decoupled(new URAMReq(params)))
        val reqOut = Vec(params.portCount, Vec(params.portBank, Decoupled(new URAMInternReq(params.uramParams, srcIdWidth))))
        val reqOutQosThresholds = Output(Vec(
            params.portCount,
            Vec(params.portBank, UInt(AtomicArbiterQos.LevelCount.W))
        ))

        // 响应
        val respSel = Output(Vec(params.portCount, Vec(params.portBank, UInt(params.uramParams.log2Bank.W))))
        val respIn = Vec(params.portCount, Vec(params.portBank, Flipped(Decoupled(new URAMInternResp(params.uramParams, srcIdWidth)))))
        val respOut = Decoupled(new URAMResp(params))
    })
    // 输入地址中，需要被裁减的位数
    private val clippedAddrBits = params.log2PortBytes

    // Credit 计数器
    private val credit = RegInit(params.fifoSize.U)
    private val creditEmpty = credit === 0.U
    private val creditSub = Wire(Bool())
    private val creditAdd = Wire(Bool())
    // credit := credit + creditAdd.asUInt - creditSub.asUInt
    credit := Mux(creditAdd ^ creditSub, Mux(creditAdd, credit + 1.U, credit - 1.U), credit)
    
    // 输入寄存器
    val reqInQ = Queue(io.reqIn, 2, false, false)

    // 每个原始请求被拆成 portCount * portBank 个 fragment。
    // fragment queue 是 per-bank 的，因此不同原始请求访问不同 bank 时可以继续向后端推进。
    class FragReq extends Bundle {
        val req = new URAMInternReq(params.uramParams, srcIdWidth)
        // RouteQ 中存储的是根 Bank 号，其它 Bank 由固定偏移 bankIdx 补齐。
        val route = UInt((params.uramParams.log2Bank - params.log2PortBank).W)
    }

    val fragQ = Seq.tabulate(params.portCount, params.portBank) { (_, _) =>
        // FastQueue keeps enq.ready dependent only on its registered occupancy
        // and drives deq through a non-flow-through register. This prevents the
        // XBar ready/valid logic from forming a combinational path through fragQ.
        Module(new FastQueue(new FragReq, 4)).io
    }

    // 请求从 reqInQ 被发射到 XBar 执行 ->
    //  - 请求中的额外信息（id）和有效请求数组被写入 respInfoQ 等待返回；
    //  - 每个有效 fragment 被写入独立的 per-bank fragQ；
    //  - fragment 真正发射到 XBar 时，对应路由信息写入 routeQ；
    // XBar 的响应按端口写入每端口独立的 Queue 中，等待同步响应。
    class extInfo extends Bundle {
        val id = UInt(params.idWidth.W)
        val validVec = Vec(params.portCount, Vec(params.portBank, Bool()))
    }
    val respInfoQ = Module(new Queue(new extInfo, params.fifoSize, false, false)).io

    // 路由选择队列组
    val routeQ = VecInit.tabulate(params.portCount)(x => 
        VecInit.tabulate(params.portBank)(y => 
            Module(
                new Queue(UInt((params.uramParams.log2Bank - params.log2PortBank).W), params.fifoSize, false, false)
            ).io
        )
    )
    // 内部数据 Queue，存储来自写回请求的数据
    val dataQ = VecInit.tabulate(params.portCount)(x => 
        VecInit.tabulate(params.portBank)(y => 
            if(params.readable)
            Module(
                new Queue(UInt((params.uramParams.uramWord * 8).W), params.fifoSize, false, false)
            ).io
            else
            Module(
                new Queue(Bool(), params.fifoSize, false, false)
            ).io
        )
    )

    // 对 reqInQ 队头请求做组合拆包分析。
    val fragNeedVec = Wire(Vec(params.portCount, Vec(params.portBank, Bool())))
    val fragReadyVec = Wire(Vec(params.portCount, Vec(params.portBank, Bool())))

    for (portIdx <- 0 until params.portCount) {
        val reqPort = reqInQ.bits.port(portIdx)
        val byteEnables = reqPort.bits.byteEnable.asTypeOf(Vec(params.portBank, UInt(params.uramParams.uramWord.W)))

        for (bankIdx <- 0 until params.portBank) {
            val need = reqInQ.valid && reqPort.valid && byteEnables(bankIdx).orR
            fragNeedVec(portIdx)(bankIdx) := need
            fragReadyVec(portIdx)(bankIdx) := !need || fragQ(portIdx)(bankIdx).enq.ready
        }
    }

    val allNeededFragReady = fragReadyVec.asUInt.andR

    // reqInQ 发射逻辑：所有有效 fragment 的本地 per-bank Queue 都能入队时，
    // 才原子接收一个完整原始请求，并同步写入 respInfoQ。
    reqInQ.ready := !creditEmpty && respInfoQ.enq.ready && allNeededFragReady

    // Credit 更新逻辑
    creditAdd := respInfoQ.deq.fire
    creditSub := reqInQ.fire

    // respInfoQ 入队操作
    respInfoQ.enq.valid := reqInQ.fire
    respInfoQ.enq.bits.id := reqInQ.bits.id
    chisel3.assert(!(respInfoQ.enq.valid && !respInfoQ.enq.ready))

    // 从原始请求重新生成有效 Vec
    respInfoQ.enq.bits.validVec := VecInit((0 until params.portCount).map { portIdx =>
        val reqPort = reqInQ.bits.port(portIdx)
        val byteEnables = reqPort.bits.byteEnable.asTypeOf(Vec(params.portBank, UInt(params.uramParams.uramWord.W)))
        VecInit((0 until params.portBank).map { bankIdx =>
            reqPort.valid && byteEnables(bankIdx).orR
        })
    })

    // 原始请求拆成 per-bank fragment 并写入各自的 fragQ。
    for (portIdx <- 0 until params.portCount) {
        val reqPort = reqInQ.bits.port(portIdx)

        when(reqInQ.valid && reqPort.valid && reqPort.bits.address(clippedAddrBits - 1, 0) =/= 0.U) {
            printf(p"[SYNCDBG] srcBase=${srcId.U} port=${portIdx.U} addr=0x${Hexadecimal(reqPort.bits.address)} " +
                p"low=0x${Hexadecimal(reqPort.bits.address(clippedAddrBits - 1, 0))} we=${reqPort.bits.writeEnable.getOrElse(params.writeable.B)} " +
                p"credit=${credit}\n")
        }
        chisel3.assert(!(reqInQ.valid && reqPort.valid) || reqPort.bits.address(clippedAddrBits - 1, 0) === 0.U)

        val byteEnables = reqPort.bits.byteEnable.asTypeOf(Vec(params.portBank, UInt(params.uramParams.uramWord.W)))
        val datas = reqPort.bits.data.getOrElse(0.U).asTypeOf(Vec(params.portBank, UInt((params.uramParams.uramWord * 8).W)))
        val rootBank = reqPort.bits.address(
            params.uramParams.log2Bank + params.uramParams.log2Word - 1,
            params.log2PortBank + params.uramParams.log2Word
        )

        for (bankIdx <- 0 until params.portBank) {
            val q = fragQ(portIdx)(bankIdx)
            val be = byteEnables(bankIdx)
            val data = datas(bankIdx)

            q.enq.valid := reqInQ.fire && reqPort.valid && be.orR
            q.enq.bits.route := rootBank
            q.enq.bits.req.address := Cat(
                reqPort.bits.address(params.uramParams.addrWidth - 1, clippedAddrBits), // 输入地址
                bankIdx.U(params.log2PortBank.W),                                       // 拼接固定 Bank 地址
                0.U(params.uramParams.log2Word.W)                                      // Word 强制对齐
            )
            q.enq.bits.req.byteEnable := be
            q.enq.bits.req.data := data
            q.enq.bits.req.writeEnable := reqPort.bits.writeEnable.getOrElse(params.writeable.B)
            q.enq.bits.req.src := (srcId + portIdx).U

            chisel3.assert(!(q.enq.valid && !q.enq.ready))
        }
    }

    // per-bank fragment 独立向后端发射。
    // routeQ 必须和 reqOut 原子推进；否则请求已经发给后端但路由信息没有记录，会导致响应侧错位。
    for (portIdx <- 0 until params.portCount) {
        for (bankIdx <- 0 until params.portBank) {
            val q = fragQ(portIdx)(bankIdx)
            val out = io.reqOut(portIdx)(bankIdx)
            val outQosThresholds = io.reqOutQosThresholds(portIdx)(bankIdx)
            val route = routeQ(portIdx)(bankIdx)

            out.valid := q.deq.valid && route.enq.ready
            out.bits := q.deq.bits.req

            q.deq.ready := out.ready && route.enq.ready

            // Queue.count is combinational. Update the registered thresholds only
            // when the post-fire occupancy changes.
            val occupancyChanges = q.enq.fire ^ q.deq.fire
            val countAfterFire = Mux(q.enq.fire, q.count + 1.U, q.count - 1.U)
            val thresholdsAfterFire = VecInit.tabulate(AtomicArbiterQos.LevelCount)(level =>
                countAfterFire >= (level + 1).U
            ).asUInt
            val qosThresholds = RegEnable(
                thresholdsAfterFire,
                0.U(AtomicArbiterQos.LevelCount.W),
                occupancyChanges
            )
            outQosThresholds := qosThresholds

            route.enq.valid := out.fire
            route.enq.bits := q.deq.bits.route
            chisel3.assert(!(route.enq.valid && !route.enq.ready))
        }
    }

    // 响应输入部分接线
    for (portIdx <- 0 until params.portCount) {
        for (bankIdx <- 0 until params.portBank) {
            val sel = io.respSel(portIdx)(bankIdx)
            val resp = io.respIn(portIdx)(bankIdx)
            val route = routeQ(portIdx)(bankIdx)
            val data = dataQ(portIdx)(bankIdx)

            // 输出 Sel 地址，基 Bank 地址 + 固定偏移
            sel := Cat(route.deq.bits, bankIdx.U(params.log2PortBank.W))

            // ID 计算为基 ID + 端口偏移。
            // 同一个物理 lane 内仍然依靠 routeQ/dataQ 的 FIFO 顺序保持响应匹配。
            val respHit = resp.valid && route.deq.valid && resp.bits.src === (srcId + portIdx).U
            resp.ready := route.deq.valid && resp.bits.src === (srcId + portIdx).U
            route.deq.ready := respHit

            // Data 压栈
            data.enq.valid := respHit
            if(params.readable) data.enq.bits := resp.bits.data
            else data.enq.bits := 0.U
            chisel3.assert(!(data.enq.valid && !data.enq.ready))
        }
    }

    // 生成 respOut
    // 所有当前请求需要的数据均已就绪
    val dataReady = VecInit(respInfoQ.deq.bits.validVec.zip(dataQ).map{ case(vlds, datas) => {
        VecInit(vlds.zip(datas).map{ case(vld, data) => {
            !vld || data.deq.valid
        }}).asUInt.andR
    }}).asUInt.andR
    io.respOut.valid := respInfoQ.deq.valid && dataReady
    respInfoQ.deq.ready := io.respOut.fire

    // 填写具体数据
    io.respOut.bits.id := respInfoQ.deq.bits.id
    io.respOut.bits.data.foreach(outDat => {
        outDat.zip(dataQ).foreach{ case(out, datas) => {
            out := VecInit(datas.map(_.deq.bits)).asUInt
        }}
    })
    respInfoQ.deq.bits.validVec.zip(dataQ).foreach{ case(vlds, datas) => {
        vlds.zip(datas).foreach{ case(vld, data) => {
            // 当响应接口被响应，且对应 Port 的数据确实需要响应时，弹栈
            data.deq.ready := io.respOut.fire && vld
        }}
    }}

}
object SyncBarV2 extends App {
  ChiselStage.emitSystemVerilog(
    new SyncBarV2(URAMChannelParms(), 0, 4),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/SyncBarV2")
  )
}
