package rvtng.neomat

import chisel3._
import chisel3.util._
import rvtng.neouram.{URAMAccessChecker, URAMIf, URAMChannelParms, SwizzleAddr}
import rvtng.utils.URAMRange

class MatMemLoadTaskIssue(
    params: MatParams,
    srcCount: Int,
    regIdWidth: Int,
    posWidth: Int,
    interruptSource: String = "neomat_uram_load"
) extends Module {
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

  private val channelParams = URAMChannelParms(
    params.busChannel, params.channelWidth, params.uramParms,
    true, false, (new ExtInfo).getWidth, 8
  )

  val io = IO(new Bundle {
    // URAM 读取内部接口，全速率
    val busRReq = Vec(srcCount, Flipped(Decoupled(new MatInnerTileReadReq(params, regIdWidth, posWidth))))
    val busRResp = Vec(srcCount, Decoupled(
      new MatTileReadResp(params, regIdWidth, posWidth)))

    // URAM 读取外部接口，全速率
    val uramIf = new URAMIf(channelParams)
  })
  private val uramChecker = Module(new URAMAccessChecker(channelParams, interruptSource))
  io.uramIf <> uramChecker.io.out
  private val checkedUram = uramChecker.io.in

  // 仲裁机制，仲裁内部 URAM 请求
  val arb = Module(new RRArbiter(new MatInnerTileReadReq(params, regIdWidth, posWidth), srcCount, initLastGrant = true)).io
  arb.in <> io.busRReq
  uramChecker.io.range := arb.out.bits.uramRange

  checkedUram.a.valid := arb.out.valid
  arb.out.ready := checkedUram.a.ready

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
  checkedUram.a.bits.id := inInfo.asUInt
  checkedUram.a.bits.port.zipWithIndex.foreach{case(port, c) => {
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

  val outInfo = checkedUram.d.bits.id.asTypeOf(new ExtInfo)
  for(s <- 0 until srcCount) {
    val resp = io.busRResp(s)
    resp.valid := checkedUram.d.valid && outInfo.src === s.U
    resp.bits.portMask := outInfo.portMask
    resp.bits.regId := outInfo.regId
    resp.bits.position := outInfo.position
    resp.bits.dataType := outInfo.dataType
    resp.bits.wideK := outInfo.wideK
    resp.bits.zeroPad := outInfo.zeroPad
    resp.bits.last := outInfo.last
    resp.bits.data.zipWithIndex.foreach { case (data, idx) =>
      val rawData = checkedUram.d.bits.data.map(_(idx)).getOrElse(0.U).asTypeOf(Vec(params.channelWidth, UInt(8.W)))
      val byteData = Wire(Vec(params.channelWidth, UInt(8.W)))
      byteData := 0.U.asTypeOf(byteData)
      byteData(0) := rawData(outInfo.byteOffsets(idx))
      data := Mux(outInfo.byteMode, byteData, rawData)
    }
  }
  checkedUram.d.ready := Mux1H((0 until srcCount).map { source =>
    (outInfo.src === source.U) -> io.busRResp(source).ready
  })
  when(checkedUram.d.valid) {
    chisel3.assert(outInfo.src < srcCount.U,
      "MatMemLoadTaskIssue response source is out of range.")
  }

}

/** Dedicated one-port scale reader.
  *
  * A-scale and B-scale each instantiate this leaf, so the URAM sideband no
  * longer carries a source id and there is no request/response arbitration.
  * Every accepted request is one aligned, full 32-byte scale micro-tile.
  */
class MatScaleLoadTaskIssue(
    params: MatParams,
    regIdWidth: Int,
    posWidth: Int,
    interruptSource: String = "neomat_uram_scale_read",
    trackPosition: Boolean = true
) extends Module {
  require(params.channelWidth == params.uramParms.uramWord,
    "Scale channel width must equal one physical URAM word.")

  class ExtInfo extends Bundle {
    val ownerId = UInt(regIdWidth.W)
    val position = if (trackPosition) Some(UInt(posWidth.W)) else None
  }

  private val channelParams = URAMChannelParms(
    portCount = 1,
    portBytes = params.channelWidth,
    uramParams = params.uramParms,
    readable = true,
    writeable = false,
    idWidth = (new ExtInfo).getWidth,
    fifoSize = 8
  )

  val io = IO(new Bundle {
    val busRReq = Flipped(Decoupled(
      new MatScaleReadReq(params, regIdWidth, posWidth)))
    val busRResp = Decoupled(new MatScaleReadResp(params, regIdWidth, posWidth))
    val uramIf = new URAMIf(channelParams)
  })
  private val uramChecker = Module(new URAMAccessChecker(channelParams, interruptSource))
  io.uramIf <> uramChecker.io.out
  uramChecker.io.range := io.busRReq.bits.uramRange
  private val checkedUram = uramChecker.io.in

  checkedUram.a.valid := io.busRReq.valid
  io.busRReq.ready := checkedUram.a.ready

  val inInfo = Wire(new ExtInfo)
  inInfo.ownerId := io.busRReq.bits.ownerId
  inInfo.position.foreach(_ := io.busRReq.bits.position)

  checkedUram.a.bits.id := inInfo.asUInt
  checkedUram.a.bits.port(0).valid := true.B
  checkedUram.a.bits.port(0).bits.address := io.busRReq.bits.addr
  checkedUram.a.bits.port(0).bits.byteEnable := Fill(params.channelWidth, 1.U(1.W))

  val outInfo = checkedUram.d.bits.id.asTypeOf(new ExtInfo)
  io.busRResp.valid := checkedUram.d.valid
  checkedUram.d.ready := io.busRResp.ready
  io.busRResp.bits.ownerId := outInfo.ownerId
  io.busRResp.bits.position := outInfo.position.getOrElse(0.U)
  io.busRResp.bits.data :=
    checkedUram.d.bits.data.get(0).asTypeOf(Vec(params.channelWidth, UInt(8.W)))
}

class MatCReadReq(params: MatParams, posWidth: Int) extends Bundle {
  val position = UInt(posWidth.W)
  val addr = UInt(params.addrWidth.W)
  val stride = UInt(params.addrWidth.W)
  val swizzle = UInt(24.W)
  val uramRange = new URAMRange
}

class MatCReadResp(params: MatParams, posWidth: Int) extends Bundle {
  val position = UInt(posWidth.W)
  val data = Vec(4, Vec(params.cN, UInt(32.W)))
}

class MatCReadTaskIssue(
    params: MatParams,
    posWidth: Int,
    interruptSource: String = "neomat_uram_c_read"
) extends Module {
  private val readPorts = 4
  require(params.busChannel >= readPorts,
    "MatCReadTaskIssue requires at least four request-mask bits.")
  require(params.channelWidth == params.cN * 4,
    "MatCReadTaskIssue requires one FP32 C row per URAM port.")

  class ExtInfo extends Bundle {
    val position = UInt(posWidth.W)
  }

  private val channelParams = URAMChannelParms(
    readPorts, params.channelWidth, params.uramParms,
    true, false, (new ExtInfo).getWidth, 8
  )

  val io = IO(new Bundle {
    val busRReq = Flipped(Decoupled(new MatCReadReq(params, posWidth)))
    val busRResp = Decoupled(new MatCReadResp(params, posWidth))
    val uramIf = new URAMIf(channelParams)
  })
  private val uramChecker = Module(new URAMAccessChecker(channelParams, interruptSource))
  io.uramIf <> uramChecker.io.out
  uramChecker.io.range := io.busRReq.bits.uramRange
  private val checkedUram = uramChecker.io.in

  checkedUram.a.valid := io.busRReq.valid
  io.busRReq.ready := checkedUram.a.ready

  val inInfo = Wire(new ExtInfo)
  inInfo.position := io.busRReq.bits.position

  checkedUram.a.bits.id := inInfo.asUInt
  checkedUram.a.bits.port.zipWithIndex.foreach { case (port, index) =>
    val rawAddrWide = io.busRReq.bits.addr + io.busRReq.bits.stride * index.U
    val rawAddr = rawAddrWide(params.addrWidth - 1, 0)
    port.valid := true.B
    port.bits.address := SwizzleAddr(rawAddr, io.busRReq.bits.swizzle)
    port.bits.byteEnable := Fill(params.channelWidth, 1.U(1.W))
  }

  val outInfo = checkedUram.d.bits.id.asTypeOf(new ExtInfo)
  io.busRResp.valid := checkedUram.d.valid
  checkedUram.d.ready := io.busRResp.ready
  io.busRResp.bits.position := outInfo.position
  for (row <- 0 until readPorts) {
    io.busRResp.bits.data(row) := checkedUram.d.bits.data.get(row)
      .asTypeOf(Vec(params.cN, UInt(32.W)))
  }
}
