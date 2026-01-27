package rvtng.uram

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.utils._

// Real URAM Implement, 8B Request / Port.
// Read  Latency is 3(Input Switch) + 2(UltraRAM/SRAM) + 1(Output Switch) + 1(Output) == 7 Cycles
// Write Latency is 3(Input Switch) + 1(UltraRAM/SRAM) + 1(Output) == 5 Cycles
class Neo1R1RWURAM(r0Port:Int, r1Port: Int, w0Port:Int, portsPerChannel: Int = 4, fifoSize: Int = 16, bank: Int = 32,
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
  val r0SyncReq = Wire(Vec(r0Port, DecoupledIO(new AdvURAMReq(addrWidth, idWidth, dataWidth))))
  val r1w0SyncReq  = Wire(Vec(r1Port + w0Port, Decoupled(new RWReq())))

  // R Port XBar
  val r0XBar = Module(new NBBasicXBar(
    r0Port, bank,
    (i: AdvURAMReq) => i.address(log2N - 1, 0),
    new AdvURAMReq(addrWidth, idWidth, dataWidth), portsPerChannel)).io

  // RW Port XBar
  val r1w0XBar = Module(new NBBasicXBar(
    r1Port + w0Port, bank,
    (i: RWReq) => i.ctrl.address(log2N - 1, 0),
    new RWReq(), portsPerChannel)).io

  r0XBar.inFlit <> r0SyncReq
  r1w0XBar.inFlit <> r1w0SyncReq

  // Control ID Info Flow
  val r0Ctrl = VecInit(r0XBar.outFlit.map(iter => {
    val idBundle = Wire(DecoupledIO(new Bundle {
      val id = UInt(idWidth.W)
      val src = iter.bits.src.cloneType
    }))
    idBundle.bits.id := iter.bits.flit.id
    idBundle.bits.src := iter.bits.src
    idBundle.valid := iter.valid
    iter.ready := idBundle.ready
    Queue(Queue(idBundle, 1, true, false), 1, true, false)
  }))
  val r1w0Ctrl = VecInit(r1w0XBar.outFlit.map(iter => {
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
  val rawR0Resp = Wire(Vec(bank, DecoupledIO(new AdvURAMResp(addrWidth, idWidth, dataWidth))))
  val rawR1Resp = Wire(Vec(bank, DecoupledIO(new AdvURAMResp(addrWidth, idWidth, dataWidth))))
  val rawW0Resp = Wire(Vec(bank, DecoupledIO(new AdvURAMResp(addrWidth, idWidth, dataWidth))))

  // Basic Control Info
  rawR0Resp.zip(r0Ctrl).foreach(iter => {
    val (resp, ctrl) = iter
    resp.valid := ctrl.valid
    ctrl.ready := resp.ready
    resp.bits.valid := ctrl.valid
    resp.bits.id := ctrl.bits.id
    resp.ready := 1.B
    chisel3.assert(!(resp.valid & !resp.ready))
  })
  rawR1Resp.zip(r1w0Ctrl).foreach(iter => {
    val (resp, ctrl) = iter
    resp.valid := ctrl.valid && !ctrl.bits.write
    ctrl.ready := resp.ready
    resp.bits.valid := ctrl.valid
    resp.bits.id := ctrl.bits.id
    resp.ready := 1.B
    chisel3.assert(!(resp.valid & !resp.ready))
  })
  rawW0Resp.zip(r1w0Ctrl).foreach(iter => {
    val (resp, ctrl) = iter
    resp.valid := ctrl.valid && ctrl.bits.write
    ctrl.ready := resp.ready
    resp.bits.valid := ctrl.valid
    resp.bits.id := ctrl.bits.id
    resp.ready := 1.B
    chisel3.assert(!(resp.valid & !resp.ready))
  })

  // RSel Info Flow
  val r0RSel = RegNext(RegNext(r0XBar.outRSel))
  val r1w0RSel = RegNext(RegNext(r1w0XBar.outRSel))

  // URAM (2-Cycle Latency) Generation
  for(b <- 0 until bank) {
    val uram = Module(new UltraRAM1R1RW(4096, 64, b))
    uram.en0      := r1w0XBar.outFlit(b).valid
    uram.we0      := r1w0XBar.outFlit(b).bits.flit.write
    uram.be0      := r1w0XBar.outFlit(b).bits.flit.ctrl.byteEnable
    uram.wdata0   := r1w0XBar.outFlit(b).bits.flit.data
    uram.addr0    := r1w0XBar.outFlit(b).bits.flit.ctrl.address(addrWidth - 1, log2N)
    rawR1Resp(b).bits.data := uram.rdata0
    rawW0Resp(b).bits.data := DontCare

    uram.en1      := r0XBar.outFlit(b).valid
    uram.addr1    := r0XBar.outFlit(b).bits.flit.address(addrWidth - 1, log2N)
    rawR0Resp(b).bits.data := uram.rdata1
  }

  // Reverse Mux Generation
  val r0Resp = r0RSel.zipWithIndex.map(iter => {
    val (respSel, idx) = iter
    val resp = Wire(DecoupledIO(new AdvURAMResp(addrWidth, idWidth, dataWidth)))
    resp.bits := RegNext(rawR0Resp(respSel).bits)
    resp.valid := RegNext(rawR0Resp(respSel).valid && r0Ctrl(respSel).bits.src === idx.U)
    chisel3.assert(!(resp.valid & !resp.ready))
    resp
  })
  val r1Resp = r1w0RSel.zipWithIndex.map(iter => {
    val (respSel, idx) = iter
    val resp = Wire(DecoupledIO(new AdvURAMResp(addrWidth, idWidth, dataWidth)))
    resp.bits := RegNext(rawR1Resp(respSel).bits)
    resp.valid := RegNext(rawR1Resp(respSel).valid && r1w0Ctrl(respSel).bits.src === idx.U)
    chisel3.assert(!(resp.valid & !resp.ready))
    resp
  })
  val w0Resp = r1w0RSel.zipWithIndex.map(iter => {
    val (respSel, idx) = iter
    val resp = Wire(DecoupledIO(new AdvURAMResp(addrWidth, idWidth, dataWidth)))
    resp.bits := RegNext(rawW0Resp(respSel).bits)
    resp.valid := RegNext(rawW0Resp(respSel).valid && r1w0Ctrl(respSel).bits.src === idx.U)
    chisel3.assert(!(resp.valid & !resp.ready))
    resp
  })

  // Connection of Source-Sink Sync
  val r0SyncBar = Module(new NeoSyncBar(portsPerChannel, r0Port/portsPerChannel, fifoSize,
    new AdvURAMReq(addrWidth, idWidth, dataWidth), new AdvURAMResp(addrWidth, idWidth, dataWidth))).io
  val r1w0SyncBar = Module(new NeoSyncBar(portsPerChannel, (w0Port + r1Port)/portsPerChannel, fifoSize,
    new RWReq(), new AdvURAMResp(addrWidth, idWidth, dataWidth))).io

  r0SyncBar.srcStreamI <> io.r0Req
  r0SyncBar.srcStreamO <> r0SyncReq
  r1w0SyncBar.srcStreamI <> VecInit(
  io.r1Req.map(req => {
    val rreq = Wire(DecoupledIO(new RWReq()))
    rreq.bits.ctrl := req.bits
    rreq.bits.write := 0.B
    rreq.bits.data := DontCare
    rreq.valid := req.valid
    req.ready := rreq.ready
    rreq
  }) ++ io.w0Req.zip(io.w0Data).map(iter => {
    val (req, wdata) = iter
    val wreq = Wire(DecoupledIO(new RWReq()))
    wreq.bits.ctrl := req.bits
    wreq.bits.write := 1.B
    wreq.bits.data := wdata
    wreq.valid := req.valid
    req.ready := wreq.ready
    wreq
  }))
  r1w0SyncBar.srcStreamO <> r1w0SyncReq
  r1w0SyncBar.dstStreamI <> w0Resp

  r0SyncBar.dstStreamI <> r0Resp
  for(c <- 0 until (r0Port / portsPerChannel)) {
    io.r0Resp(c).valid := r0SyncBar.dstStreamOVld(c)
    for(p <- 0 until portsPerChannel) {
      io.r0Resp(c).bits(p).valid := r0SyncBar.dstStreamO(c * portsPerChannel + p).valid
      io.r0Resp(c).bits(p).id := r0SyncBar.dstStreamO(c * portsPerChannel + p).bits.id
      io.r0Resp(c).bits(p).data := r0SyncBar.dstStreamO(c * portsPerChannel + p).bits.data
      r0SyncBar.dstStreamO(c * portsPerChannel + p).ready := io.r0Resp(c).ready
    }
  }
  for(c <- 0 until (w0Port / portsPerChannel)) {
    io.w0Resp(c).valid := r1w0SyncBar.dstStreamOVld(c)
    for(p <- 0 until portsPerChannel) {
      io.w0Resp(c).bits(p).valid := r1w0SyncBar.dstStreamO(c * portsPerChannel + p).valid
      io.w0Resp(c).bits(p).id := r1w0SyncBar.dstStreamO(c * portsPerChannel + p).bits.id
      r1w0SyncBar.dstStreamO(c * portsPerChannel + p).ready := io.w0Resp(c).ready
    }
  }
}

object Neo1R1RWURAM extends App {
  ChiselStage.emitSystemVerilog(
    new Neo1R1RWURAM(
      32 + 8 + 4,
      32 + 4,
      8 + 8 + 4 + 4,
      4, 16, 32, 24, 8, 64),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/Neo1R1RWURAM")
  )
}

