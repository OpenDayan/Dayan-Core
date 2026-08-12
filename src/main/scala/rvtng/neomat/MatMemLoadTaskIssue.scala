package rvtng.neomat

import chisel3._
import chisel3.util._
import rvtng.utils.PartialAssign
import rvtng.neouram.{URAMIf, URAMChannelParms, SwizzleAddr}

class MatMemLoadTaskIssue(params: MatParams, srcCount: Int, regIdWidth: Int, posWidth: Int) extends Module {
  private val srcWidth = math.max(1, log2Ceil(srcCount))
  private val log2ChannelBytes = log2Ceil(params.channelWidth)
  require((1 << log2ChannelBytes) == params.channelWidth, "MatMemLoadTaskIssue byteMode requires power-of-two channelWidth.")

  // Sideband Channel:
  class ExtInfo extends Bundle {
    val src = UInt(srcWidth.W)
    val regId = UInt(regIdWidth.W)
    val position = UInt(posWidth.W) // 一个 Tile Register Fetch 请求，可能会切分为多个 transaction 去执行，此时用 position 区别。
    val last = Bool() // 最后一个请求
    val byteMode = Bool()
    val portMask = UInt(params.busChannel.W)
    val byteOffsets = Vec(params.busChannel, UInt(log2ChannelBytes.W))
    val dataType = UInt(NeoMatDataType.width.W)
    val wideK = Bool()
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
      (new ExtInfo).getWidth, 8
    ))

    // 响应接口，完成一次请求
    val busRAck = Output(Vec(srcCount, Bool()))
  })
  // 仲裁机制，仲裁内部 URAM 请求
  val arb = Module(new RRArbiter(new MatInnerTileReadReq(params, regIdWidth, posWidth), srcCount, initLastGrant = true)).io
  arb.in <> io.busRReq

  io.uramIf.a.valid := arb.out.valid
  arb.out.ready := io.uramIf.a.ready

  val inInfo = Wire(new ExtInfo())

  inInfo.src := arb.chosen
  inInfo.regId := arb.out.bits.regId
  inInfo.position := arb.out.bits.position
  inInfo.last := arb.out.bits.last
  inInfo.byteMode := arb.out.bits.byteMode
  inInfo.portMask := arb.out.bits.portMask
  inInfo.dataType := arb.out.bits.dataType
  inInfo.wideK := arb.out.bits.wideK
  inInfo.zeroPad := arb.out.bits.zeroPad

  // Req -> A
  io.uramIf.a.bits.id := inInfo.asUInt
  io.uramIf.a.bits.port.zipWithIndex.foreach{case(port, c) => {
    // MatTileRegisters may deliberately bias a masked request base below lane
    // zero so that an enabled higher-numbered port lands on address zero.  Do
    // address-width wrapping before swizzle; otherwise the temporary carry bit
    // could participate in the XOR and corrupt an otherwise valid address.
    val pairedHalf = c >= params.busChannel / 2
    val streamBase = if (pairedHalf) {
      Mux(arb.out.bits.pairedAddr, arb.out.bits.addr1, arb.out.bits.addr)
    } else {
      arb.out.bits.addr
    }
    val streamPort = if (pairedHalf) {
      Mux(arb.out.bits.pairedAddr, (c - params.busChannel / 2).U, c.U)
    } else {
      c.U
    }
    val rawAddrWide = streamBase + arb.out.bits.stride * streamPort
    val rawAddr = rawAddrWide(params.addrWidth - 1, 0)
    val byteOffset = rawAddr(log2ChannelBytes - 1, 0)
    val alignedAddr = Cat(rawAddr(params.addrWidth - 1, log2ChannelBytes), 0.U(log2ChannelBytes.W))
    val byteMask = (1.U(params.channelWidth.W) << byteOffset)(params.channelWidth - 1, 0)
    inInfo.byteOffsets(c) := byteOffset
    port.valid := arb.out.bits.portMask(c)
    port.bits.address := Mux(arb.out.bits.byteMode, alignedAddr, SwizzleAddr(rawAddr, arb.out.bits.swizzle))
    port.bits.byteEnable := Mux(arb.out.bits.byteMode, byteMask, VecInit.tabulate(params.channelWidth)(i => 1.B).asUInt)
  }}

  // D -> Resp
  io.uramIf.d.ready := 1.B

  val outInfo = io.uramIf.d.bits.id.asTypeOf(new ExtInfo)
  for(s <- 0 until srcCount) {
    io.busRAck(s) := io.uramIf.d.valid && outInfo.src === s.U && outInfo.last
    io.busRResp(s).zipWithIndex.foreach{case(resp, idx) => {
      resp.valid := io.uramIf.d.valid && outInfo.src === s.U && outInfo.portMask(idx)
      resp.regId := outInfo.regId
      resp.position := outInfo.position
      resp.dataType := outInfo.dataType
      resp.wideK := outInfo.wideK
      resp.zeroPad := outInfo.zeroPad
      resp.last := outInfo.last
      val rawData = io.uramIf.d.bits.data.map(_(idx)).getOrElse(0.U).asTypeOf(Vec(params.channelWidth, UInt(8.W)))
      val byteData = Wire(Vec(params.channelWidth, UInt(8.W)))
      byteData := 0.U.asTypeOf(byteData)
      byteData(0) := rawData(outInfo.byteOffsets(idx))
      resp.data := Mux(outInfo.byteMode, byteData, rawData)
    }}
  }

}
