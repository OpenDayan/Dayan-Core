package rvtng.bus

import chisel3._
import chisel3.util._
import rvtng.neouram.{URAMParms, URAMChannelParms, URAMIf}
import freechips.rocketchip.util.SeqToAugmentedSeq

import freechips.rocketchip.amba.axi4._

class AXI4ReqToAXI4ARW(val axi4Params: AXI4BundleParameters) extends Module {
  private val portBytes = axi4Params.dataBits / 8
  require(isPow2(portBytes), "portBytes must be power of 2")

  val io = IO(new Bundle {
    val ar = Flipped(Decoupled(new AXI4BundleAR(axi4Params)))
    val aw = Flipped(Decoupled(new AXI4BundleAW(axi4Params)))
    val w  = Flipped(Decoupled(new AXI4BundleW(axi4Params)))
    val arw = Decoupled(new AXI4ARWBundle(axi4Params))
  })

  // Latched AW Request
  val aw_q = Queue(io.aw, 4, pipe = false, flow = true)
  // Gathered Write ARW Request
  val arw_w_req = Wire(DecoupledIO(new AXI4ARWBundle(axi4Params)))
  arw_w_req.valid := aw_q.valid & io.w.valid
  arw_w_req.bits.write := true.B
  arw_w_req.bits.addr  := aw_q.bits.addr
  arw_w_req.bits.id    := aw_q.bits.id
  arw_w_req.bits.size  := aw_q.bits.size
  arw_w_req.bits.len   := aw_q.bits.len
  arw_w_req.bits.burst := aw_q.bits.burst
  arw_w_req.bits.strb  := io.w.bits.strb
  arw_w_req.bits.data  := io.w.bits.data
  arw_w_req.bits.last  := io.w.bits.last
  io.w.ready := arw_w_req.ready & aw_q.valid
  aw_q.ready := arw_w_req.ready & io.w.valid

  def genStrb(addr: UInt, size: UInt): UInt = {
    val offsetBits = log2Ceil(portBytes)
    val offset = addr(offsetBits - 1, 0)
    val bytes = (1.U << size)(offsetBits, 0)
    val baseMask = Wire(Vec(portBytes, Bool()))
    for (i <- 0 until portBytes) {
      baseMask(i) := Mux(i.U < bytes, 1.B, 0.B)
    }
    (baseMask.asUInt << offset)(portBytes - 1, 0)
  }

  // Gathered Read ARW Request
  val arw_r_req = Wire(DecoupledIO(new AXI4ARWBundle(axi4Params)))
  arw_r_req.valid := io.ar.valid
  arw_r_req.bits.write := false.B
  arw_r_req.bits.addr  := io.ar.bits.addr
  arw_r_req.bits.id    := io.ar.bits.id
  arw_r_req.bits.size  := io.ar.bits.size
  arw_r_req.bits.len   := io.ar.bits.len
  arw_r_req.bits.burst := io.ar.bits.burst
  arw_r_req.bits.strb  := genStrb(io.ar.bits.addr, io.ar.bits.size)
  arw_r_req.bits.data  := io.w.bits.data // For smaller Mux
  arw_r_req.bits.last  := io.w.bits.last
  io.ar.ready := arw_r_req.ready

  // Mux ARW Request
  val arw_arb = Module(new RRArbiter(new AXI4ARWBundle(axi4Params), 2)).io
  arw_arb.in(0) <> arw_w_req
  arw_arb.in(1) <> arw_r_req
  io.arw <> Queue(arw_arb.out, 2, false, false)
}

class AXI4ToURAM(val axi4Params: AXI4BundleParameters, val uramParms: URAMParms) extends Module {
  private val portBytes = axi4Params.dataBits / 8
  require(isPow2(portBytes), "portBytes must be power of 2")

  class ExtInfo extends Bundle {
    val id     = UInt(axi4Params.idBits.W)
    val write  = Bool()
  }

  val io = IO(new Bundle {
    val axi4 = Flipped(new AXI4Bundle(axi4Params))
    val uramIf = new URAMIf(new URAMChannelParms(
      1, portBytes, uramParms, true, true, (new ExtInfo).getWidth, 8, false
    ))
  })

  // Convert AXI4 AR+AW+W to ARW
  val arw = Module(new AXI4ReqToAXI4ARW(axi4Params)).io
  arw.ar <> io.axi4.ar
  arw.aw <> io.axi4.aw
  arw.w  <> io.axi4.w

  // Aligned Address to Bus Width
  val alignedAddr = arw.arw.bits.addr(uramParms.addrWidth - 1, log2Ceil(portBytes)) ## 0.U(log2Ceil(portBytes).W)

  // ExtInfo
  val inInfo = Wire(new ExtInfo)
  inInfo.id := arw.arw.bits.id
  inInfo.write := arw.arw.bits.write
  
  // Assertion
  chisel3.assert(!arw.arw.valid || arw.arw.bits.len === 0.U, "Burst transactions are not supported")

  // URAM A Port Connection
  io.uramIf.a.valid := arw.arw.valid
  arw.arw.ready := io.uramIf.a.ready
  io.uramIf.a.bits.id := inInfo.asUInt
  io.uramIf.a.bits.port(0).valid := 1.B
  io.uramIf.a.bits.port(0).bits.address := alignedAddr
  io.uramIf.a.bits.port(0).bits.byteEnable := arw.arw.bits.strb
  io.uramIf.a.bits.port(0).bits.data.foreach(_ := arw.arw.bits.data)
  io.uramIf.a.bits.port(0).bits.writeEnable.foreach(_ := arw.arw.bits.write)

  // URAM D Port Connection
  val outInfo = io.uramIf.d.bits.id.asTypeOf(new ExtInfo)
  io.axi4.r.valid := io.uramIf.d.valid && !outInfo.write
  io.axi4.r.bits.id := outInfo.id
  io.axi4.r.bits.resp := 0.U // OKAY
  io.axi4.r.bits.data := io.uramIf.d.bits.data.map(_.asUInt).getOrElse(0.U)
  io.axi4.r.bits.last := 1.B

  io.axi4.b.valid := io.uramIf.d.valid && outInfo.write
  io.axi4.b.bits.id := outInfo.id
  io.axi4.b.bits.resp := 0.U // OKAY

  io.uramIf.d.ready := Mux(outInfo.write, io.axi4.b.ready, io.axi4.r.ready)
}
