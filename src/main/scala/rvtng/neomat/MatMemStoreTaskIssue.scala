package rvtng.neomat

import chisel3._
import chisel3.util._
import rvtng.utils.PartialAssign
import rvtng.neouram.{URAMIf, URAMChannelParms, SwizzleAddr}

class MatMemStoreTaskIssue(params: MatParams) extends Module {
  require(params.busWriteChannel == 4,
    "NeoMat C-write requires one dedicated four-port URAM channel.")

  val io = IO(new Bundle{
    val busWReq = Vec(params.busWriteChannel,
      Flipped(Decoupled(new MatInnerTileWriteReq(params)))
    )
    val busWResp = Output(Vec(params.busWriteChannel, new MatInnerTileChannelWriteResp))

    // 四个 32B 写端口组成一个原子 URAM channel。
    val uramIf = new URAMIf(URAMChannelParms(
      params.busWriteChannel, params.channelWidth, params.uramParms,
      false, true, 1, 16
    ))
  })

  val allWriteReqValid = VecInit(io.busWReq.map(_.valid)).reduceTree(_ & _)
  io.uramIf.a.valid := allWriteReqValid
  io.uramIf.a.bits.id := io.busWReq(0).bits.last.asUInt
  when(io.uramIf.a.fire) {
    chisel3.assert(VecInit(io.busWReq.map(_.bits.last === io.busWReq(0).bits.last)).reduceTree(_ & _),
      "NeoMat C-write lanes disagree on transaction completion metadata.")
  }

  for(c <- 0 until params.busWriteChannel) {
    val swizzledAddr = SwizzleAddr(io.busWReq(c).bits.addr, io.busWReq(c).bits.swizzle)
    // No lane may retire before all four lanes can enter the atomic request.
    io.busWReq(c).ready := io.uramIf.a.ready &&
      VecInit(io.busWReq.zipWithIndex.collect { case (req, idx) if idx != c => req.valid }).reduceTree(_ & _)
    io.uramIf.a.bits.port(c).valid := 1.B
    io.uramIf.a.bits.port(c).bits.address := swizzledAddr
    io.uramIf.a.bits.port(c).bits.byteEnable := VecInit.tabulate(params.channelWidth)(i => 1.B).asUInt
    io.uramIf.a.bits.port(c).bits.data.foreach(data =>
      data := io.busWReq(c).bits.data.asUInt
    )
    io.busWResp(c).valid := io.uramIf.d.valid
    io.busWResp(c).last  := io.uramIf.d.bits.id.asBool
  }
  io.uramIf.d.ready := 1.B
}
