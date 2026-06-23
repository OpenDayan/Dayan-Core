package rvtng.bus

import chisel3._
import chisel3.util._
// import rvtng.bus.TLMessages._
import rvtng.neouram.{URAMParms, URAMChannelParms, URAMIf}

import freechips.rocketchip.tilelink._
import freechips.rocketchip.tilelink.TLMessages._

class TilelinkUHToURAM(val tlParms: TLBundleParameters, val uramParms: URAMParms) extends Module {
  private val portBytes = tlParms.dataBits / 8

  class ExtInfo extends Bundle {
    val source = UInt(tlParms.sourceBits.W)
    val size   = UInt(tlParms.sizeBits.W)
    val isPut  = Bool()
  }

  val io = IO(new Bundle {
    // tl can be mapped to URAM - R+RResp / W+WResp, with no Burst Transaction, no ID reuse.
    val tl = Flipped(new TLBundle(tlParms))
    val uramIf = new URAMIf(new URAMChannelParms(
      1, portBytes, uramParms, true, true, (new ExtInfo).getWidth, 8, false
    ))
  })

  // Aligned Address to Bus Width
  val alignedAddr = io.tl.a.bits.address(uramParms.addrWidth - 1, log2Ceil(portBytes)) ## 0.U(log2Ceil(portBytes).W)

  // Decode
  val tlGetVld     = io.tl.a.bits.opcode === Get
  val tlPutFullVld = io.tl.a.bits.opcode === PutFullData
  val tlPutPartVld = io.tl.a.bits.opcode === PutPartialData
  val tlPutVld     = io.tl.a.bits.opcode =/= Get

  // 提取额外信息
  val inInfo = Wire(new ExtInfo)
  inInfo.source := io.tl.a.bits.source
  inInfo.size   := io.tl.a.bits.size
  inInfo.isPut  := tlPutVld

  // TL A Channel To URAM A Part
  io.uramIf.a.valid := io.tl.a.valid
  io.tl.a.ready := io.uramIf.a.ready
  io.uramIf.a.bits.id := inInfo.asUInt
  io.uramIf.a.bits.port(0).valid := 1.B
  io.uramIf.a.bits.port(0).bits.address := alignedAddr
  io.uramIf.a.bits.port(0).bits.byteEnable := io.tl.a.bits.mask
  io.uramIf.a.bits.port(0).bits.data.foreach(_ := io.tl.a.bits.data)
  io.uramIf.a.bits.port(0).bits.writeEnable.foreach(_ := tlPutVld)

  // 额外信息通道
  val outInfo = io.uramIf.d.bits.id.asTypeOf(new ExtInfo)

  // URAM D Part to TL D Channel
  io.tl.d.valid        := io.uramIf.d.valid
  io.uramIf.d.ready    := io.tl.d.ready
  io.tl.d.bits.opcode  := Mux(outInfo.isPut, AccessAck, AccessAckData)
  io.tl.d.bits.param   := 0.U
  io.tl.d.bits.size    := outInfo.size
  io.tl.d.bits.source  := outInfo.source
  io.tl.d.bits.sink    := 0.U
  io.tl.d.bits.denied  := 0.B
  io.tl.d.bits.corrupt := 0.B
  io.tl.d.bits.data    := io.uramIf.d.bits.data.map(_.asUInt).getOrElse(0.U)
}
