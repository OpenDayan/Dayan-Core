package rvtng.neodma

import chisel3._
import chisel3.util._
import freechips.rocketchip.amba.axi4._
import rvtng.neouram.URAMIf
import xs.utils.sram.SRAMTemplate

class NeoDMAReader(params: NeoDMAParams) extends Module {
  private val axiParams = AXI4BundleParameters(params.addressBits, params.dataBits, params.log2MaxOutStanding)

  val readReq = IO(Flipped(Decoupled(new NeoDMAReadRequest(params))))
  val transactionOut = IO(Decoupled(new NeoDMAInputTransaction(params)))
  val axi = IO(new AXI4Bundle(axiParams))

  private val axiReader = Module(new NeoDMAAXIReader(params))
  private val uramReader = Module(new NeoDMAURAMReader(params))
  private val paddingReader = Module(new NeoDMAPaddingReader(params))
  val uram = IO(new URAMIf(uramReader.uram.params))

  // 单写口逐项展开突发请求；只等待下游接收请求，不等待任何读响应。
  private val requestQueue = Module(new Queue(new NeoDMAReadRequest(params), 1, pipe = true, flow = true)).io
  requestQueue.enq <> readReq
  private val request = requestQueue.deq
  private val metaIndex = RegInit(0.U(params.burstCountBits.W))
  private val lastMeta = metaIndex + 1.U === request.bits.beats

  private val physicalRequest = Wire(new NeoDMAPhysicalReadRequest(params))
  physicalRequest.addr := request.bits.addr
  physicalRequest.beats := request.bits.beats
  physicalRequest.firstTransactionId := request.bits.firstTransactionId
  physicalRequest.swizzle := request.bits.swizzle

  axiReader.readReq.bits := physicalRequest
  uramReader.readReq.bits := physicalRequest
  paddingReader.readReq.bits := physicalRequest

  private val sourceReady = MuxLookup(request.bits.source, false.B)(Seq(
    NeoDMAReadSource.dram -> axiReader.readReq.ready,
    NeoDMAReadSource.uram -> uramReader.readReq.ready,
    NeoDMAReadSource.padding -> paddingReader.readReq.ready
  ))

  // 三类读源共用唯一一张表；表项仅包含恢复 transaction 所需字段。
  private val metadataEntry = new NeoDMAInputMeta(params)
  require(metadataEntry.getWidth == params.inputMetaBits)
  private val metadata = Module(new SRAMTemplate(
    gen = metadataEntry,
    set = params.maxOutStanding,
    way = 1,
    singlePort = false,
    holdRead = false,
    hasMbist = true
  ))
  private val metaWriteId = (request.bits.firstTransactionId + metaIndex)(params.log2MaxOutStanding - 1, 0)
  metadata.io.w.req.valid := request.valid && (!lastMeta || sourceReady)
  metadata.io.w.req.bits(request.bits.meta, metaWriteId, 1.U)

  // 最后一项 metadata 与物理请求原子提交；此前各项仅推进 metadata 索引。
  axiReader.readReq.valid := request.valid && lastMeta &&
    request.bits.source === NeoDMAReadSource.dram
  uramReader.readReq.valid := request.valid && lastMeta &&
    request.bits.source === NeoDMAReadSource.uram
  paddingReader.readReq.valid := request.valid && lastMeta &&
    request.bits.source === NeoDMAReadSource.padding
  request.ready := lastMeta && sourceReady

  private val metaWrite = metadata.io.w.req.fire
  when(metadata.io.w.req.valid) {
    assert(metadata.io.w.req.ready)
  }
  when(request.valid) {
    assert(request.bits.beats =/= 0.U)
    assert(request.bits.source =/= 3.U)
  }
  when(request.fire) {
    metaIndex := 0.U
  }.elsewhen(metaWrite) {
    metaIndex := metaIndex + 1.U
  }

  // 最近发射请求的末尾标识符是三类返回请求的统一年龄基准。
  private val latestIssuedId = Reg(UInt(params.log2MaxOutStanding.W))
  private val hasIssued = RegInit(false.B)
  when(request.fire) {
    latestIssuedId := (request.bits.firstTransactionId + request.bits.beats - 1.U)(
      params.log2MaxOutStanding - 1,
      0
    )
    hasIssued := true.B
  }

  private val responseArbiter = Module(new NeoDMAReadResponseArbiter(params))
  responseArbiter.in(0) <> axiReader.readOut
  responseArbiter.in(1) <> uramReader.readOut
  responseArbiter.in(2) <> paddingReader.readOut
  responseArbiter.latestIssuedId := latestIssuedId

  // 同步读取只保留一项在途结果，最终反压全部由输出队列承担。
  private val transactionQueue = Module(
    new Queue(new NeoDMAInputTransaction(params), 2, pipe = true, flow = false)
  ).io
  transactionOut <> transactionQueue.deq

  private val responsePending = metadata.io.r.resp.valid
  private val responseData = RegEnable(responseArbiter.out.bits.data, responseArbiter.out.fire)
  private val responseId = RegEnable(responseArbiter.out.bits.id, responseArbiter.out.fire)
  private val responsePadding = RegEnable(responseArbiter.out.bits.padding, responseArbiter.out.fire)

  private val reservedEntries = transactionQueue.count +& responsePending.asUInt
  private val entriesAfterDequeue = reservedEntries - transactionQueue.deq.fire.asUInt
  private val canReserveResponse = entriesAfterDequeue < 2.U
  metadata.io.r.req.valid := responseArbiter.out.valid && canReserveResponse
  metadata.io.r.req.bits(responseArbiter.out.bits.id)
  responseArbiter.out.ready := canReserveResponse && metadata.io.r.req.ready

  transactionQueue.enq.valid := responsePending
  transactionQueue.enq.bits.data := responseData
  transactionQueue.enq.bits.id := responseId
  transactionQueue.enq.bits.meta := metadata.io.r.resp.data(0)
  transactionQueue.enq.bits.padding := responsePadding

  when(responseArbiter.out.valid) {
    assert(hasIssued)
  }
  when(responsePending) {
    assert(transactionQueue.enq.ready)
  }

  axi <> axiReader.axi
  uram <> uramReader.uram
}
