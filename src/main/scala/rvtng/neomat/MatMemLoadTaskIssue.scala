package rvtng.neomat

import chisel3._
import chisel3.util._
import rvtng.neouram.{URAMAccessChecker, URAMIf, URAMReq, URAMChannelParms, SwizzleAddr}
import rvtng.utils.URAMRange
import xs.utils.queue.FastQueue

class MatMemLoadTaskIssue(
    params: MatParams,
    regIdWidth: Int,
    posWidth: Int,
    interruptSource: String = "neomat_uram_load"
) extends Module {
  private val log2ChannelBytes = log2Ceil(params.channelWidth)
  require((1 << log2ChannelBytes) == params.channelWidth, "MatMemLoadTaskIssue byteMode requires power-of-two channelWidth.")

  // Sideband Channel:
  class ExtInfo extends Bundle {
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
    val busRReq = Flipped(Decoupled(new MatInnerTileReadReq(params, regIdWidth, posWidth)))
    val busRResp = Decoupled(new MatTileReadResp(params, regIdWidth, posWidth))

    // URAM 读取外部接口，全速率
    val uramIf = new URAMIf(channelParams)
  })
  private val uramChecker = Module(new URAMAccessChecker(channelParams, interruptSource))
  io.uramIf <> uramChecker.io.out
  private val checkedUram = uramChecker.io.in

  // Register generated addresses before access checking; keep the range with
  // its request so backpressure cannot change the context.
  private val requestQ = Module(new FastQueue(new Bundle {
    val a = new URAMReq(channelParams)
    val range = new URAMRange
  }, 2)).io
  checkedUram.a.valid := requestQ.deq.valid
  requestQ.deq.ready := checkedUram.a.ready
  checkedUram.a.bits := requestQ.deq.bits.a
  uramChecker.io.range := requestQ.deq.bits.range

  requestQ.enq.valid := io.busRReq.valid
  io.busRReq.ready := requestQ.enq.ready
  requestQ.enq.bits.range := io.busRReq.bits.uramRange

  val inInfo = Wire(new ExtInfo)
  inInfo.regId := io.busRReq.bits.regId
  inInfo.position := io.busRReq.bits.position
  inInfo.last := io.busRReq.bits.last
  inInfo.byteMode := io.busRReq.bits.byteMode
  inInfo.portMask := io.busRReq.bits.portMask
  inInfo.dataType := io.busRReq.bits.dataType
  inInfo.wideK := io.busRReq.bits.wideK
  inInfo.zeroPad := io.busRReq.bits.zeroPad

  // Req -> A
  requestQ.enq.bits.a.id := inInfo.asUInt
  requestQ.enq.bits.a.port.zipWithIndex.foreach { case (port, c) =>
    // MatTileRegisters may deliberately bias a masked request base below lane
    // zero so that an enabled higher-numbered port lands on address zero.  Do
    // address-width wrapping before swizzle; otherwise the temporary carry bit
    // could participate in the XOR and corrupt an otherwise valid address.
    val pairedHalf = c >= params.busChannel / 2
    val streamBase = if (pairedHalf) {
      Mux(io.busRReq.bits.pairedAddr, io.busRReq.bits.addr1, io.busRReq.bits.addr)
    } else {
      io.busRReq.bits.addr
    }
    val streamPort = if (pairedHalf) {
      Mux(io.busRReq.bits.pairedAddr, (c - params.busChannel / 2).U, c.U)
    } else {
      c.U
    }
    val rawAddrWide = streamBase + io.busRReq.bits.stride * streamPort
    val rawAddr = rawAddrWide(params.addrWidth - 1, 0)
    val byteOffset = rawAddr(log2ChannelBytes - 1, 0)
    val alignedAddr = Cat(rawAddr(params.addrWidth - 1, log2ChannelBytes), 0.U(log2ChannelBytes.W))
    val byteMask = (1.U(params.channelWidth.W) << byteOffset)(params.channelWidth - 1, 0)
    inInfo.byteOffsets(c) := byteOffset
    port.valid := io.busRReq.bits.portMask(c)
    port.bits.address := Mux(io.busRReq.bits.byteMode, alignedAddr, SwizzleAddr(rawAddr, io.busRReq.bits.swizzle))
    port.bits.byteEnable := Mux(io.busRReq.bits.byteMode, byteMask, Fill(params.channelWidth, 1.U(1.W)))
  }

  val outInfo = checkedUram.d.bits.id.asTypeOf(new ExtInfo)
  io.busRResp.valid := checkedUram.d.valid
  checkedUram.d.ready := io.busRResp.ready
  io.busRResp.bits.portMask := outInfo.portMask
  io.busRResp.bits.regId := outInfo.regId
  io.busRResp.bits.position := outInfo.position
  io.busRResp.bits.dataType := outInfo.dataType
  io.busRResp.bits.wideK := outInfo.wideK
  io.busRResp.bits.zeroPad := outInfo.zeroPad
  io.busRResp.bits.last := outInfo.last
  io.busRResp.bits.data.zipWithIndex.foreach { case (data, idx) =>
    val rawData = checkedUram.d.bits.data.get(idx).asTypeOf(Vec(params.channelWidth, UInt(8.W)))
    val byteData = Wire(Vec(params.channelWidth, UInt(8.W)))
    byteData := 0.U.asTypeOf(byteData)
    byteData(0) := rawData(outInfo.byteOffsets(idx))
    data := Mux(outInfo.byteMode, byteData, rawData)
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
  private val checkedUram = uramChecker.io.in

  // Pipeline the request and its access range together before the checker.
  private val requestQ = Module(new FastQueue(new Bundle {
    val a = new URAMReq(channelParams)
    val range = new URAMRange
  }, 2)).io
  checkedUram.a.valid := requestQ.deq.valid
  requestQ.deq.ready := checkedUram.a.ready
  checkedUram.a.bits := requestQ.deq.bits.a
  uramChecker.io.range := requestQ.deq.bits.range

  requestQ.enq.valid := io.busRReq.valid
  io.busRReq.ready := requestQ.enq.ready
  requestQ.enq.bits.range := io.busRReq.bits.uramRange

  val inInfo = Wire(new ExtInfo)
  inInfo.ownerId := io.busRReq.bits.ownerId
  inInfo.position.foreach(_ := io.busRReq.bits.position)

  requestQ.enq.bits.a.id := inInfo.asUInt
  requestQ.enq.bits.a.port(0).valid := true.B
  requestQ.enq.bits.a.port(0).bits.address := io.busRReq.bits.addr
  requestQ.enq.bits.a.port(0).bits.byteEnable := Fill(params.channelWidth, 1.U(1.W))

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
  private val checkedUram = uramChecker.io.in

  // Split address generation from access checking without separating range.
  private val requestQ = Module(new FastQueue(new Bundle {
    val a = new URAMReq(channelParams)
    val range = new URAMRange
  }, 2)).io
  checkedUram.a.valid := requestQ.deq.valid
  requestQ.deq.ready := checkedUram.a.ready
  checkedUram.a.bits := requestQ.deq.bits.a
  uramChecker.io.range := requestQ.deq.bits.range

  requestQ.enq.valid := io.busRReq.valid
  io.busRReq.ready := requestQ.enq.ready
  requestQ.enq.bits.range := io.busRReq.bits.uramRange

  val inInfo = Wire(new ExtInfo)
  inInfo.position := io.busRReq.bits.position

  requestQ.enq.bits.a.id := inInfo.asUInt
  requestQ.enq.bits.a.port.zipWithIndex.foreach { case (port, index) =>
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
