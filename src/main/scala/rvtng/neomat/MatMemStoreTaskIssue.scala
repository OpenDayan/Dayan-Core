package rvtng.neomat

import chisel3._
import chisel3.util._
import rvtng.utils.PartialAssign
import rvtng.neouram.{URAMIf, URAMChannelParms, SwizzleAddr}

class MatMemStoreTaskIssue(params: MatParams) extends Module {
  val io = IO(new Bundle{
    val busWReq = Vec(params.busWriteChannel,
      Flipped(Decoupled(new MatInnerTileWriteReq(params)))
    )
    val busWResp = Output(Vec(params.busWriteChannel, new MatInnerTileChannelWriteResp))

    // URAM 写入外部接口，全速率
    val uramIfs = Vec(params.busWriteChannel, new URAMIf(URAMChannelParms(
      1, params.channelWidth, params.uramParms,
      false, true, 1, 16
    )))
  })

  for(c <- 0 until params.busWriteChannel) {
    val swizzledAddr = SwizzleAddr(io.busWReq(c).bits.addr, io.busWReq(c).bits.swizzle)
    // 连接 WReq 到 uramWReq 及 uramWdata
    io.uramIfs(c).a.valid := io.busWReq(c).valid
    io.busWReq(c).ready := io.uramIfs(c).a.ready
    io.uramIfs(c).a.bits.id := io.busWReq(c).bits.last.asUInt
    io.uramIfs(c).a.bits.port(0).valid := 1.B
    io.uramIfs(c).a.bits.port(0).bits.address := swizzledAddr
    io.uramIfs(c).a.bits.port(0).bits.byteEnable := VecInit.tabulate(params.channelWidth)(i => 1.B).asUInt
    io.uramIfs(c).a.bits.port(0).bits.data.foreach(data =>
      data := io.busWReq(c).bits.data.asUInt
    )
    // 连接 uramWResp 到 WResp
    io.uramIfs(c).d.ready := 1.B
    io.busWResp(c).valid := io.uramIfs(c).d.valid
    io.busWResp(c).last  := io.uramIfs(c).d.bits.id.asBool
  }
}
