package rvtng.neomat

import chisel3._
import chisel3.util._
import rvtng.utils.PartialAssign
import rvtng.neouram.{URAMIf, URAMChannelParms, SwizzleAddr}

class MatMemStoreTaskIssue(params: MatParams) extends Module {
  require(params.busWriteChannel == 4,
    "NeoMat C-write requires one dedicated four-port URAM channel.")

  val io = IO(new Bundle{
    val busWReq = Flipped(Decoupled(new MatAtomicCWriteReq(params)))
    val busWResp = Output(new MatInnerTileChannelWriteResp)

    // 四个 32B 写端口组成一个原子 URAM channel。
    val uramIf = new URAMIf(URAMChannelParms(
      params.busWriteChannel, params.channelWidth, params.uramParms,
      false, true, 1, 16
    ))
  })

  io.uramIf.a.valid := io.busWReq.valid
  io.uramIf.a.bits.id := io.busWReq.bits.last.asUInt
  io.busWReq.ready := io.uramIf.a.ready
  when(io.uramIf.a.fire) {
    chisel3.assert(io.busWReq.fire,
      "NeoMat C-write atomic request and URAM request diverged.")
  }

  for(c <- 0 until params.busWriteChannel) {
    val swizzledAddr = SwizzleAddr(io.busWReq.bits.addr(c), io.busWReq.bits.swizzle)
    io.uramIf.a.bits.port(c).valid := 1.B
    io.uramIf.a.bits.port(c).bits.address := swizzledAddr
    io.uramIf.a.bits.port(c).bits.byteEnable := VecInit.tabulate(params.channelWidth)(i => 1.B).asUInt
    io.uramIf.a.bits.port(c).bits.data.foreach(data =>
      data := io.busWReq.bits.data(c).asUInt
    )
  }
  io.busWResp.valid := io.uramIf.d.valid
  io.busWResp.last := io.uramIf.d.bits.id.asBool
  io.uramIf.d.ready := 1.B
}
