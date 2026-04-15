package rvtng.dma

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.neouram.{URAMIf, URAMChannelParms, SwizzleAddr}

// URAM Adapter

class DMAURAMReader(params: DMAParams) extends Module {
  private val portCount = params.dataBits / (8 * 32)
  val io = IO(new Bundle {
    val readReq = Flipped(Decoupled(new DMAReadReq(params)))
    val readResp = Decoupled(new DMAReadComp(params))
    val uramIf = new URAMIf(URAMChannelParms(
      portCount, 32, params.uramParams,
      true, false, params.log2MaxOutStanding, 8, false
    ))
  })

  // readReq -> uram.a
  io.uramIf.a.valid   := io.readReq.valid
  io.readReq.ready    := io.uramIf.a.ready
  io.uramIf.a.bits.id := io.readReq.bits.id
  for(p <- 0 until portCount) {
    io.uramIf.a.bits.port(p).valid := 1.B
    io.uramIf.a.bits.port(p).bits.address := SwizzleAddr(io.readReq.bits.addr + (p * 32).U,
    io.readReq.bits.UramSwizzleS, io.readReq.bits.UramSwizzleB, io.readReq.bits.UramSwizzleM)
    io.uramIf.a.bits.port(p).bits.byteEnable := VecInit.tabulate(32)(i => 1.B).asUInt
  }
  
  // uram.d -> readResp
  io.readResp.valid     := io.uramIf.d.valid
  io.uramIf.d.ready     := io.readResp.ready
  io.readResp.bits.tid  := io.uramIf.d.bits.id
  io.readResp.bits.data := io.uramIf.d.bits.data.map(_.asUInt).getOrElse(0.U).asTypeOf(io.readResp.bits.data)
}
