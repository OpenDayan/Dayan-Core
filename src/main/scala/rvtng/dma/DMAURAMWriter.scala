package rvtng.dma

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.neouram.URAMChannelParms
import rvtng.neouram.URAMIf
import rvtng.neouram.SwizzleAddr

// URAM Adapter

class DMAURAMWriter(params: DMAParams) extends Module {
  val io = IO(new Bundle {
    val writeReq = Flipped(Decoupled(new DMAWriteReq(params)))
    val writeResp = Decoupled(UInt(params.log2MaxOutStanding.W))
    val uramIf = new URAMIf(URAMChannelParms(
      1, params.dataBits / 8, params.uramParams,
      false, true, params.log2MaxOutStanding, 8, false
    ))
  })

  io.uramIf.a.valid := io.writeReq.valid
  io.writeReq.ready := io.uramIf.a.ready
  io.uramIf.a.bits.id := io.writeReq.bits.id
  io.uramIf.a.bits.port(0).valid := 1.B
  io.uramIf.a.bits.port(0).bits.address := SwizzleAddr(io.writeReq.bits.addr,
    io.writeReq.bits.UramSwizzleS, io.writeReq.bits.UramSwizzleB, io.writeReq.bits.UramSwizzleM)
  io.uramIf.a.bits.port(0).bits.byteEnable := VecInit.tabulate(params.dataBits / 8)(i => 1.B).asUInt
  io.uramIf.a.bits.port(0).bits.data.foreach(data =>
    data := io.writeReq.bits.data.asTypeOf(data))

  io.writeResp.valid := io.uramIf.d.valid
  io.uramIf.d.ready := io.writeResp.ready
  io.writeResp.bits := io.uramIf.d.bits.id
}
