package rvtng.neodma

import chisel3._
import chisel3.util._
import freechips.rocketchip.amba.axi4._
import rvtng.neouram.URAMIf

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
  axiReader.readReq.valid := request.valid && lastMeta && request.bits.source === NeoDMAReadSource.dram
  uramReader.readReq.valid := request.valid && lastMeta && request.bits.source === NeoDMAReadSource.uram
  paddingReader.readReq.valid := request.valid && lastMeta && request.bits.source === NeoDMAReadSource.padding

  private val sourceReady = MuxLookup(request.bits.source, false.B)(Seq(
    NeoDMAReadSource.dram -> axiReader.readReq.ready,
    NeoDMAReadSource.uram -> uramReader.readReq.ready,
    NeoDMAReadSource.padding -> paddingReader.readReq.ready
  ))
  request.ready := lastMeta && sourceReady

  // 三类读源共用唯一一张表；默认配置为二百五十六项，每项八十八位。
  private val metadataEntry = new NeoDMAInputMeta(params)
  require(metadataEntry.getWidth == params.inputMetaBits)
  private val metadata = SyncReadMem(params.maxOutStanding, metadataEntry)
  private val metaWrite = request.valid && (!lastMeta || sourceReady)
  private val metaWriteId = (request.bits.firstTransactionId + metaIndex)(params.log2MaxOutStanding - 1, 0)
  when(metaWrite) {
    metadata.write(metaWriteId, request.bits.meta)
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

  private val responseArbiter = Module(new RRArbiter(new NeoDMARawReadTransaction(params), 3))
  responseArbiter.io.in(0) <> axiReader.readOut
  responseArbiter.io.in(1) <> uramReader.readOut
  responseArbiter.io.in(2) <> paddingReader.readOut

  // 同步存储器后接两级弹性流水，持续反压时也会锁存已经返回的元信息。
  private val pendingValid = RegInit(false.B)
  private val pendingData = Reg(Vec(params.beatBytes, UInt(8.W)))
  private val pendingId = Reg(UInt(params.log2MaxOutStanding.W))
  private val pendingPadding = Reg(Bool())
  private val pendingMetaHeld = RegInit(false.B)
  private val pendingMeta = Reg(new NeoDMAInputMeta(params))

  private val outputValid = RegInit(false.B)
  private val outputData = Reg(Vec(params.beatBytes, UInt(8.W)))
  private val outputId = Reg(UInt(params.log2MaxOutStanding.W))
  private val outputPadding = Reg(Bool())
  private val outputMeta = Reg(new NeoDMAInputMeta(params))

  private val outputReady = !outputValid || transactionOut.ready
  private val pendingReady = !pendingValid || outputReady
  responseArbiter.io.out.ready := pendingReady
  private val responseFire = responseArbiter.io.out.fire
  private val responseMeta = metadata.read(responseArbiter.io.out.bits.id, responseFire)
  private val selectedMeta = Mux(pendingMetaHeld, pendingMeta, responseMeta)

  when(outputReady) {
    outputValid := pendingValid
    when(pendingValid) {
      outputData := pendingData
      outputId := pendingId
      outputPadding := pendingPadding
      outputMeta := selectedMeta
    }
  }

  when(pendingReady) {
    pendingValid := responseFire
    pendingMetaHeld := false.B
    when(responseFire) {
      pendingData := responseArbiter.io.out.bits.data
      pendingId := responseArbiter.io.out.bits.id
      pendingPadding := responseArbiter.io.out.bits.padding
    }
  }.elsewhen(!pendingMetaHeld) {
    pendingMeta := responseMeta
    pendingMetaHeld := true.B
  }

  transactionOut.valid := outputValid
  transactionOut.bits.data := outputData
  transactionOut.bits.id := outputId
  transactionOut.bits.meta := outputMeta
  transactionOut.bits.padding := outputPadding

  axi <> axiReader.axi
  uram <> uramReader.uram
}
