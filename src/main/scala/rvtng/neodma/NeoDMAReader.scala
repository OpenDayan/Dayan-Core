package rvtng.neodma

import chisel3._
import chisel3.util._
import freechips.rocketchip.amba.axi4._
import rvtng.bus.AXI4URAMUser
import rvtng.neouram.URAMIf
import xs.utils.sram.SRAMTemplate

class NeoDMAReader(params: NeoDMAParams) extends Module {
  private val axiParams = AXI4URAMUser.bundleParameters(
    params.addressBits,
    params.dataBits,
    params.log2MaxOutStanding
  )

  val readReq = IO(Flipped(Decoupled(new NeoDMAReadRequest(params))))
  val transactionOut = IO(Decoupled(new NeoDMAInputTransaction(params)))
  val axi = IO(new AXI4Bundle(axiParams))

  private val axiReader = Module(new NeoDMAAXIReader(params))
  private val uramReader = Module(new NeoDMAURAMReader(params))
  private val paddingReader = Module(new NeoDMAPaddingReader(params))
  val uram = IO(new URAMIf(uramReader.uram.params))

  // 非穿透队列先锁存 TaskGen 的请求，再由单写口逐项展开 metadata。
  private val requestQueue = Module(
    new Queue(new NeoDMAReadRequest(params), 2, pipe = false, flow = false)
  ).io
  requestQueue.enq <> readReq
  private val request = requestQueue.deq
  private val metaIndex = RegInit(0.U(params.burstLenBits.W))
  private val firstMeta = metaIndex === 0.U
  private val lastMeta = metaIndex === request.bits.beatsMinusOne

  private val physicalRequest = Wire(new NeoDMAPhysicalReadRequest(params))
  physicalRequest.addr := request.bits.addr
  physicalRequest.beatsMinusOne := request.bits.beatsMinusOne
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
  private val issuePhysical = Mux(request.bits.source === NeoDMAReadSource.padding, firstMeta, lastMeta)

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
  metadata.io.w.req.valid := request.valid && (!issuePhysical || sourceReady)
  metadata.io.w.req.bits(request.bits.meta, metaWriteId, 1.U)

  // 总线/URAM 请求随最后一项 metadata 提交；padding 请求随第一项提交并与后续 metadata 锁步。
  axiReader.readReq.valid := request.valid && issuePhysical &&
    request.bits.source === NeoDMAReadSource.dram
  uramReader.readReq.valid := request.valid && issuePhysical &&
    request.bits.source === NeoDMAReadSource.uram
  paddingReader.readReq.valid := request.valid && issuePhysical &&
    request.bits.source === NeoDMAReadSource.padding
  request.ready := lastMeta && (!issuePhysical || sourceReady)

  private val metaWrite = metadata.io.w.req.fire
  when(metadata.io.w.req.valid) {
    assert(metadata.io.w.req.ready)
  }
  when(request.valid) {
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
  private val physicalRequestFire = axiReader.readReq.fire || uramReader.readReq.fire || paddingReader.readReq.fire
  when(physicalRequestFire) {
    latestIssuedId := (request.bits.firstTransactionId + request.bits.beatsMinusOne)(
      params.log2MaxOutStanding - 1,
      0
    )
    hasIssued := true.B
  }

  // AXI burst ID reconstruction includes an indexed distance lookup. Buffer the
  // reconstructed response before age arbitration so neither the metadata SRAM
  // address nor another source's ready path includes both operations. Two
  // non-flowing, non-piped entries cut valid and ready in both directions while
  // retaining one AXI beat per cycle under sustained traffic.
  private val axiResponse = Module(
    new Queue(new NeoDMARawReadTransaction(params), 2, pipe = false, flow = false)
  ).io
  axiResponse.enq <> axiReader.readOut

  // URAM response IDs also participate in age arbitration. Buffering them here
  // keeps the external d.ready dependent only on real queue capacity, not on
  // the current response ID or the other response sources.
  private val uramResponse = Module(
    new Queue(new NeoDMARawReadTransaction(params), 2, pipe = false, flow = false)
  ).io
  uramResponse.enq <> uramReader.readOut

  private val responseArbiter = Module(new NeoDMAReadResponseArbiter(params))
  responseArbiter.in(0) <> axiResponse.deq
  responseArbiter.in(1) <> uramResponse.deq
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
