package rvtng.dma

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.neouram.URAMChannelParms
import rvtng.neouram.URAMIf
import rvtng.neouram.SwizzleAddr

// URAM Adapter

class DMAURAMWriter(params: DMAParams) extends Module {
  private val portCount = params.dataBits / (8 * 32)
  val io = IO(new Bundle {
    val writeReq = Flipped(Decoupled(new DMAWriteReq(params)))
    val writeResp = Decoupled(UInt(params.log2MaxOutStanding.W))
    val uramIf = new URAMIf(URAMChannelParms(
      portCount, 32, params.uramParams,
      false, true, params.log2MaxOutStanding, 8, false
    ))
  })

  // 对输入代写数据切片
  val wdata = io.writeReq.bits.data.asTypeOf(Vec(portCount, UInt(256.W)))

  io.uramIf.a.valid := io.writeReq.valid
  io.writeReq.ready := io.uramIf.a.ready
  io.uramIf.a.bits.id := io.writeReq.bits.id
  for(p <- 0 until portCount) {
    io.uramIf.a.bits.port(p).valid := 1.B
    io.uramIf.a.bits.port(p).bits.address := SwizzleAddr(io.writeReq.bits.addr + (p * 32).U,
    io.writeReq.bits.UramSwizzleS, io.writeReq.bits.UramSwizzleB, io.writeReq.bits.UramSwizzleM)
    io.uramIf.a.bits.port(p).bits.byteEnable := VecInit.tabulate(32)(i => 1.B).asUInt
    io.uramIf.a.bits.port(p).bits.data.foreach(data =>
      data := wdata(p))
  }

  io.writeResp.valid := io.uramIf.d.valid
  io.uramIf.d.ready := io.writeResp.ready
  io.writeResp.bits := io.uramIf.d.bits.id
}
