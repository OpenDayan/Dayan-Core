package rvtng.neouram

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

// 单个通道的 Sync Barrier
class SyncBar(params: URAMChannelParms, srcId: Int, srcIdWidth: Int) extends Module {
    // 计算当前模块最大的 srcId，使用最大 srcId 为依据初始化 InternReq 和 InternResp 的 srcId 位数
    val io = IO(new Bundle {
        val reqIn = Flipped(Decoupled(new URAMReq(params)))
        val reqOut = Vec(params.portCount, Vec(params.portBank, Decoupled(new URAMInternReq(params.uramParams, srcIdWidth))))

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
    // 当前队列头部的输入请求已被发送
    val reqIssuedVec = RegInit(0.U.asTypeOf(Vec(params.portCount, Vec(params.portBank, Bool()))))
    // reqIssuedVec 的更新逻辑
    val nxtReqIssuedVec = Wire(reqIssuedVec.cloneType)

    // 请求从 reqInQ 被发射到 XBar 执行 ->
    //  - 请求中的额外信息（id）和有效请求数组被写入 respInfoQ 等待返回；
    //  - 路由信息被写入 routeQ 用于选择对应 URAM Bank 执行握手；
    // XBar 的响应按端口写入每端口独立的 Queue 中，等待同步响应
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

    // reqInQ 发射逻辑，当前请求的所有数据均被发出时，可以发射 reqInQ
    reqInQ.ready := nxtReqIssuedVec.asUInt.andR && !creditEmpty

    // Credit 更新逻辑
    creditAdd := respInfoQ.deq.fire
    creditSub := reqInQ.fire

    // 根据 reqInQ 和 IssuedVec 产生 reqOut
    io.reqOut.zip(routeQ).zip(nxtReqIssuedVec).zip(reqIssuedVec).zip(reqInQ.bits.port).zipWithIndex.foreach { case(((((ports, routes), nxtIssueds), issueds), req), idx) => {
        // 待裁切的地位地址为 0
        when(reqInQ.valid && req.valid && req.bits.address(clippedAddrBits - 1, 0) =/= 0.U) {
            printf(p"[SYNCDBG] srcBase=${srcId.U} port=${idx.U} addr=0x${Hexadecimal(req.bits.address)} " +
                p"low=0x${Hexadecimal(req.bits.address(clippedAddrBits - 1, 0))} we=${req.bits.writeEnable.getOrElse(params.writeable.B)} " +
                p"id=0x${Hexadecimal(reqInQ.bits.id)} credit=${credit}\n")
        }
        chisel3.assert(!(reqInQ.valid && req.valid) || req.bits.address(clippedAddrBits - 1, 0) === 0.U)
        val byteEnables = req.bits.byteEnable.asTypeOf(Vec(params.portBank, UInt(params.uramParams.uramWord.W)))
        val datas = req.bits.data.getOrElse(0.U).asTypeOf(Vec(params.portBank, UInt((params.uramParams.uramWord * 8).W)))
        ports.zip(routes).zip(nxtIssueds).zip(issueds).zip(byteEnables).zip(datas).zipWithIndex.foreach { case ((((((port, route), nxtIssued), issued), be), data), bankPartialId) => {
            // 当前请求有效，未被发射过，且 credit 非空才可发射
            port.valid := reqInQ.valid && req.valid && be.orR && !issued && !creditEmpty
            port.bits.address := Cat(
                req.bits.address(params.uramParams.addrWidth - 1, clippedAddrBits), // 输入地址
                bankPartialId.U(params.log2PortBank.W),                             // 拼接固定 Bank 地址
                0.U(params.uramParams.log2Word.W)                                   // 8Bytes 强制对齐
            )
            port.bits.byteEnable := be
            port.bits.data := data
            port.bits.writeEnable := req.bits.writeEnable.getOrElse(params.writeable.B)
            // ID 计算为基 ID + 端口偏移
            port.bits.src := (srcId + idx).U
            nxtIssued := issued | port.ready | !(req.valid && be.orR) // 注意，对于无效的项目，不检查 Valid 就设置 Issued 并不影响正确性
            // 更新路径队列
            // route.enq.valid := reqInQ.fire && (req.valid && be.orR) // 这里使用统一的发射信号即可
            // 注意，有可能当前请求的响应提前当前所有请求被发射到达，因此不能使用统一的发射信号即可
            route.enq.valid := port.fire
            // 注意： RouteQ 中，存储的实际上是每个 Ports 的根 Bank 号，其它 Bank 需要自行添加偏移
            route.enq.bits := req.bits.address(params.uramParams.log2Bank + params.uramParams.log2Word - 1, params.log2PortBank + params.uramParams.log2Word)
            // 该队列不能溢出
            chisel3.assert(!(route.enq.valid && !route.enq.ready))
        }}
    }}
    // 更新 reqIssuedVec
    when(reqInQ.fire) {
        reqIssuedVec := 0.U.asTypeOf(reqIssuedVec)
    }.elsewhen(reqInQ.valid && !creditEmpty) {
        reqIssuedVec := nxtReqIssuedVec
    }

    // respInfoQ 入队操作
    respInfoQ.enq.valid := reqInQ.fire
    respInfoQ.enq.bits.id := reqInQ.bits.id
    // 该队列不能溢出
    chisel3.assert(!(respInfoQ.enq.valid && !respInfoQ.enq.ready))
    // 从原始请求重新生成有效 Vec
    respInfoQ.enq.bits.validVec := VecInit(reqInQ.bits.port.map(x =>
        VecInit(
            x.bits.byteEnable.asTypeOf(Vec(params.portBank, UInt(params.uramParams.uramWord.W))).map( y =>
                y.orR && x.valid
                )
            )
        )
    )

    // 响应输入部分接线
    io.respSel.zip(io.respIn).zip(routeQ).zip(dataQ).zipWithIndex.map{ case((((sels, resps), routes), datas), index) => {
        sels.zip(resps).zip(routes).zip(datas).zipWithIndex.map{ case((((sel, resp), route), data), bank) => {
            // 输出 Sel 地址，基 Bank 地址 + 固定偏移
            sel := Cat(route.deq.bits, bank.U(params.log2PortBank.W))
            // ID 计算为基 ID + 端口偏移，同一个端口内的多个 Bank 不可能相互访问，不存在重复的情况
            resp.ready := route.deq.valid && resp.bits.src === (srcId + index).U
            route.deq.ready := resp.valid && resp.bits.src === (srcId + index).U
            // Data 压栈
            data.enq.valid := resp.valid && route.deq.valid && resp.bits.src === (srcId + index).U
            if(params.readable) data.enq.bits := resp.bits.data
            else data.enq.bits := 0.U
            // Data 溢出检查
            chisel3.assert(!(data.enq.valid && !data.enq.ready))
        }}
    }}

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
object SyncBar extends App {
  ChiselStage.emitSystemVerilog(
    new SyncBar(URAMChannelParms(), 0, 4),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/SyncBar")
  )
}
