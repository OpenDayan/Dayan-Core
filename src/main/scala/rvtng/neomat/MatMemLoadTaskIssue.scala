package rvtng.neomat

import chisel3._
import chisel3.util._
import rvtng.utils.PartialAssign
import rvtng.neouram.{URAMIf, URAMChannelParms, SwizzleAddr}

class MatMemLoadTaskIssue(params: MatParams, srcCount: Int, regIdWidth: Int, posWidth: Int) extends Module {
  val log2SrcCount = log2Ceil(srcCount)

  // Sideband Channel:
  class ExtInfo extends Bundle {
    val src = UInt(log2Ceil(srcCount).W)
    val regId = UInt(regIdWidth.W)
    val position = UInt(posWidth.W) // 一个 Tile Register Fetch 请求，可能会切分为多个 transaction 去执行，此时用 position 区别。
    val last = Bool() // 最后一个请求
    
    val zeroPad = new ConvAZeroPadMask(params)
  }

  val io = IO(new Bundle {
    // URAM 读取内部接口，全速率
    val busRReq = Vec(srcCount, Flipped(Decoupled(new MatInnerTileReadReq(params, regIdWidth, posWidth))))
    val busRResp = Output(Vec(srcCount, Vec(params.busChannel,
      new MatInnerTileChannelReadResp(params, regIdWidth, posWidth))))

    // URAM 读取外部接口，全速率
    val uramIf = new URAMIf(URAMChannelParms(
      params.busChannel, params.channelWidth, params.uramParms,
      true, false,
      (new ExtInfo).getWidth, 16
    ))

    // 响应接口，完成一次请求
    val busRAck = Output(Vec(srcCount, Bool()))
  })
  // 仲裁机制，仲裁内部 URAM 请求
  val arb = Module(new RRArbiter(new MatInnerTileReadReq(params, regIdWidth, posWidth), srcCount)).io
  arb.in <> io.busRReq

  io.uramIf.a.valid := arb.out.valid
  arb.out.ready := io.uramIf.a.ready

  val inInfo = Wire(new ExtInfo())

  inInfo.src := arb.chosen
  inInfo.regId := arb.out.bits.regId
  inInfo.position := arb.out.bits.position
  inInfo.last := arb.out.bits.last

  // 对齐接口
  inInfo.zeroPad.hiValid := true.B
  inInfo.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))

  // Req -> A
  io.uramIf.a.bits.id := inInfo.asUInt
  io.uramIf.a.bits.port.zipWithIndex.foreach{case(port, c) => {
    port.valid := 1.B
    port.bits.address := SwizzleAddr(arb.out.bits.addr + arb.out.bits.stride * c.U, arb.out.bits.swizzle)
    port.bits.byteEnable := VecInit.tabulate(params.channelWidth)(i => 1.B).asUInt
  }}

  // D -> Resp
  io.uramIf.d.ready := 1.B

  val outInfo = io.uramIf.d.bits.id.asTypeOf(new ExtInfo)
  for(s <- 0 until srcCount) {
    io.busRAck(s) := io.uramIf.d.valid && outInfo.src === s.U && outInfo.last
    io.busRResp(s).zipWithIndex.foreach{case(resp, idx) => {
      resp.valid := io.uramIf.d.valid && outInfo.src === s.U
      resp.regId := outInfo.regId
      resp.position := outInfo.position
      resp.data := io.uramIf.d.bits.data.map(_(idx)).getOrElse(0.U).asTypeOf(resp.data)
    }}
  }

}
