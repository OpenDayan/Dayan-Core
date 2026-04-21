package rvtng.uram

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.utils._

// Real URAM Implement, 8B Request / Port.
// Read  Latency is 3(Input Switch) + 2(UltraRAM/SRAM) + 1(Output Switch) + 1(Output) == 7 Cycles
// Write Latency is 3(Input Switch) + 1(UltraRAM/SRAM) + 1(Output) == 5 Cycles
class Neo1RWURAM(r0Port:Int, r1Port: Int, w0Port:Int, portsPerChannel: Int = 4, fifoSize: Int = 16, bank: Int = 32,
                  addrWidth: Int = 17, idWidth: Int = 1, dataWidth: Int = 64) extends Module {
  val log2N = log2Ceil(bank)
  val r0Channel = r0Port / portsPerChannel
  val r1Channel = r1Port / portsPerChannel
  val wChannel = w0Port / portsPerChannel

  val io = IO(new Bundle {
    val r0Req = Flipped(Vec(r0Port, Decoupled(new AdvURAMReq(addrWidth, idWidth, dataWidth))))
    val r1Req = Flipped(Vec(r1Port, Decoupled(new AdvURAMReq(addrWidth, idWidth, dataWidth))))

    val r0Resp = Vec(r0Channel,
      Decoupled(Vec(portsPerChannel, new AdvURAMResp(addrWidth, idWidth, dataWidth))))
    val r1Resp = Vec(r1Channel,
      Decoupled(Vec(portsPerChannel, new AdvURAMResp(addrWidth, idWidth, dataWidth))))

    val w0Req = Flipped(Vec(w0Port, Decoupled(new AdvURAMReq(addrWidth, idWidth, dataWidth))))
    val w0Data = Input(Vec(w0Port, UInt(dataWidth.W)))
    val w0Resp = Vec(wChannel,
      Decoupled(Vec(portsPerChannel, new AdvURAMWResp(addrWidth, idWidth, dataWidth))))
  })

  // Use RW Req to merge WPort and RPort1
  class RWReq extends Bundle {
    val data = UInt(dataWidth.W)
    val write = Bool()
    val ctrl = new AdvURAMReq(addrWidth, idWidth, dataWidth)
  }

  // RW Port Sync Bar Source
  val r0r1w0SyncReq = Wire(Vec(r0Port + r1Port + w0Port, Decoupled(new RWReq())))

  // RW Port XBar
  val r0r1w0XBar = Module(new NBBasicXBar(
    r0Port + r1Port + w0Port, bank,
    (i: RWReq) => i.ctrl.address(log2N - 1, 0),
    new RWReq(), portsPerChannel)).io

  r0r1w0XBar.inFlit <> r0r1w0SyncReq

  // Control ID Info Flow
  val r0r1w0Ctrl = VecInit(r0r1w0XBar.outFlit.map(iter => {
    val idBundle = Wire(DecoupledIO(new Bundle {
      val id = UInt(idWidth.W)
      val write = Bool()
      val src = iter.bits.src.cloneType
    }))
    idBundle.bits.id := iter.bits.flit.ctrl.id
    idBundle.bits.write := iter.bits.flit.write
    idBundle.bits.src := iter.bits.src
    idBundle.valid := iter.valid
    iter.ready := idBundle.ready
    Queue(Queue(idBundle, 1, true, false), 1, true, false)
  }))

  // Form of Response Signal at URAM Output Stage
  val rawR0R1W0Resp = Wire(Vec(bank, DecoupledIO(new AdvURAMResp(addrWidth, idWidth, dataWidth))))

  // Basic Control Info
  rawR0R1W0Resp.zip(r0r1w0Ctrl).foreach(iter => {
    val (resp, ctrl) = iter
    resp.valid := ctrl.valid
    ctrl.ready := resp.ready
    resp.bits.valid := ctrl.valid
    resp.bits.id := ctrl.bits.id
    resp.ready := 1.B
    chisel3.assert(!(resp.valid & !resp.ready))
  })

  // RSel Info Flow
  val r0r1w0RVld = RegNext(RegNext(r0r1w0XBar.outRVld))
  val r0r1w0RSel = RegNext(RegNext(r0r1w0XBar.outRSel))

  // URAM (2-Cycle Latency) Generation
  for(b <- 0 until bank) {
    val uram = Module(new UltraRAM1RW(2048, 64, b, true))
    uram.en0      := r0r1w0XBar.outFlit(b).valid
    uram.we0      := r0r1w0XBar.outFlit(b).bits.flit.write
    uram.be0      := r0r1w0XBar.outFlit(b).bits.flit.ctrl.byteEnable
    uram.wdata0   := r0r1w0XBar.outFlit(b).bits.flit.data
    uram.addr0    := r0r1w0XBar.outFlit(b).bits.flit.ctrl.address(addrWidth - 1, log2N)
    rawR0R1W0Resp(b).bits.data := uram.rdata0
  }

  // Reverse Mux Generation
  val r0r1w0Resp = r0r1w0RSel.zipWithIndex.map(iter => {
    val (respSel, idx) = iter
    val resp = Wire(DecoupledIO(new AdvURAMResp(addrWidth, idWidth, dataWidth)))
    resp.bits := RegNext(rawR0R1W0Resp(respSel).bits)
    resp.valid := RegNext(r0r1w0RVld(idx) && rawR0R1W0Resp(respSel).valid && r0r1w0Ctrl(respSel).bits.src === idx.U)
    if(idx >= r0Port + r1Port) {
      resp.bits.data := DontCare
    }
    chisel3.assert(!(resp.valid & !resp.ready))
    resp
  })

  // Connection of Source-Sink Sync
  val r0r1w0SyncBar = Module(new NeoSyncBar(portsPerChannel, (r0Port + r1Port + w0Port)/portsPerChannel, fifoSize,
    new RWReq(), new AdvURAMResp(addrWidth, idWidth, dataWidth))).io

  r0r1w0SyncBar.srcStreamI <> VecInit(
  io.r0Req.map(req => {
    val rreq = Wire(DecoupledIO(new RWReq()))
    rreq.bits.ctrl := req.bits
    rreq.bits.write := 0.B
    rreq.bits.data := DontCare
    rreq.valid := req.valid
    req.ready := rreq.ready
    rreq
  }) ++ 
  io.r1Req.map(req => {
    val rreq = Wire(DecoupledIO(new RWReq()))
    rreq.bits.ctrl := req.bits
    rreq.bits.write := 0.B
    rreq.bits.data := DontCare
    rreq.valid := req.valid
    req.ready := rreq.ready
    rreq
  }) ++
  io.w0Req.zip(io.w0Data).map(iter => {
    val (req, wdata) = iter
    val wreq = Wire(DecoupledIO(new RWReq()))
    wreq.bits.ctrl := req.bits
    wreq.bits.write := 1.B
    wreq.bits.data := wdata
    wreq.valid := req.valid
    req.ready := wreq.ready
    wreq
  }))
  r0r1w0SyncBar.srcStreamO <> r0r1w0SyncReq
  r0r1w0SyncBar.dstStreamI <> r0r1w0Resp

  for(oc <- 0 until (r0Port / portsPerChannel)) {
    val c = oc
    io.r0Resp(oc).valid := r0r1w0SyncBar.dstStreamOVld(c)
    for(p <- 0 until portsPerChannel) {
      io.r0Resp(oc).bits(p).valid := r0r1w0SyncBar.dstStreamO(c * portsPerChannel + p).valid
      io.r0Resp(oc).bits(p).id := r0r1w0SyncBar.dstStreamO(c * portsPerChannel + p).bits.id
      io.r0Resp(oc).bits(p).data := r0r1w0SyncBar.dstStreamO(c * portsPerChannel + p).bits.data
      r0r1w0SyncBar.dstStreamO(c * portsPerChannel + p).ready := io.r0Resp(oc).ready
    }
  }
  for(oc <- 0 until (r1Port / portsPerChannel)) {
    val c = oc + (r0Port / portsPerChannel)
    io.r1Resp(oc).valid := r0r1w0SyncBar.dstStreamOVld(c)
    for(p <- 0 until portsPerChannel) {
      io.r1Resp(oc).bits(p).valid := r0r1w0SyncBar.dstStreamO(c * portsPerChannel + p).valid
      io.r1Resp(oc).bits(p).id := r0r1w0SyncBar.dstStreamO(c * portsPerChannel + p).bits.id
      io.r1Resp(oc).bits(p).data := r0r1w0SyncBar.dstStreamO(c * portsPerChannel + p).bits.data
      r0r1w0SyncBar.dstStreamO(c * portsPerChannel + p).ready := io.r1Resp(oc).ready
    }
  }
  for(oc <- 0 until (w0Port / portsPerChannel)) {
    val c = oc + (r0Port / portsPerChannel) + (r1Port / portsPerChannel)
    io.w0Resp(oc).valid := r0r1w0SyncBar.dstStreamOVld(c)
    for(p <- 0 until portsPerChannel) {
      io.w0Resp(oc).bits(p).valid := r0r1w0SyncBar.dstStreamO(c * portsPerChannel + p).valid
      io.w0Resp(oc).bits(p).id := r0r1w0SyncBar.dstStreamO(c * portsPerChannel + p).bits.id
      r0r1w0SyncBar.dstStreamO(c * portsPerChannel + p).ready := io.w0Resp(oc).ready
    }
  }
}

object Neo1RWURAM extends App {
  ChiselStage.emitSystemVerilog(
    new Neo1RWURAM(
      32 + 8 + 4,
      32 + 4,
      8 + 8 + 4 + 4,
      4, 16, 64, 24, 8, 64),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/Neo1RWURAM")
  )
}

