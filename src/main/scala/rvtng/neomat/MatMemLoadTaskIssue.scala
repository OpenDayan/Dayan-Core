package rvtng.neomat

import chisel3._
import chisel3.util._
import rvtng.neouram.{SwizzleAddr, URAMAccessChecker, URAMChannelParms, URAMIf, URAMReq}
import rvtng.utils.URAMRange
import xs.utils.queue.FastQueue

/** Metadata carried unchanged from payload request to response and through URAM. */
class MatTileReadInfo(matParams: MatTaskConfig, operandParams: MatOperandParams) extends Bundle {
  val regId = UInt(operandParams.slotIdWidth.W)
  val position = UInt(operandParams.positionWidth.W)
  val last = Bool()
  val portMask = UInt(operandParams.portCount.W)
  val dataType = UInt(NeoMatDataType.width.W)
  val wideK = Bool()
  val zeroPad = new ConvAZeroPadMask(matParams)
}

/** Payload fetch request shared by tile storage and load issue. */
class MatTileReadReq(matParams: MatTaskConfig, operandParams: MatOperandParams) extends Bundle {
  val info = new MatTileReadInfo(matParams, operandParams)
  val addr = UInt(matParams.addrWidth.W)
  val stride = UInt(matParams.addrWidth.W)
  val swizzle = UInt(24.W)
  val uramRange = new URAMRange
}

class MatTileReadResp(matParams: MatTaskConfig, operandParams: MatOperandParams) extends Bundle {
  val info = new MatTileReadInfo(matParams, operandParams)
  val data = Vec(operandParams.portCount, Vec(operandParams.portBytes, UInt(8.W)))
}

class MatTileReadTaskIssue(
    matParams: MatTaskConfig,
    operandParams: MatOperandParams,
    interruptSource: String = "neomat_uram_load"
) extends Module {
  require(operandParams.portBytes == matParams.channelWidth && operandParams.portBytes == matParams.uramParms.uramWord)
  private val channelParams = URAMChannelParms(
    portCount = operandParams.portCount,
    portBytes = operandParams.portBytes,
    uramParams = matParams.uramParms,
    readable = true,
    writeable = false,
    idWidth = (new MatTileReadInfo(matParams, operandParams)).getWidth,
    fifoSize = 8
  )

  val io = IO(new Bundle {
    // URAM 读取内部接口，全速率
    val busRReq = Flipped(Decoupled(
      new MatTileReadReq(matParams, operandParams)))
    val busRResp = Decoupled(
      new MatTileReadResp(matParams, operandParams))

    // URAM 读取外部接口，全速率
    val uramIf = new URAMIf(channelParams)
  })
  private val uramChecker = Module(new URAMAccessChecker(channelParams, interruptSource))
  io.uramIf <> uramChecker.io.out
  private val issueSideUramIf = uramChecker.io.in

  // Register generated addresses and their access range together before checking.
  private val requestQ = Module(new FastQueue(new Bundle {
    val a = new URAMReq(channelParams)
    val range = new URAMRange
  }, 2)).io
  issueSideUramIf.a.valid := requestQ.deq.valid
  requestQ.deq.ready := issueSideUramIf.a.ready
  issueSideUramIf.a.bits := requestQ.deq.bits.a
  uramChecker.io.range := requestQ.deq.bits.range
  requestQ.enq.bits.range := io.busRReq.bits.uramRange

  requestQ.enq.valid := io.busRReq.valid
  io.busRReq.ready := requestQ.enq.ready

  requestQ.enq.bits.a.id := io.busRReq.bits.info.asUInt
  requestQ.enq.bits.a.port.zipWithIndex.foreach { case (port, c) =>
    val rawAddrWide = io.busRReq.bits.addr + io.busRReq.bits.stride * c.U
    val rawAddr = rawAddrWide(matParams.addrWidth - 1, 0)
    port.valid := io.busRReq.bits.info.portMask(c)
    port.bits.address := SwizzleAddr(rawAddr, io.busRReq.bits.swizzle)
    port.bits.byteEnable := Fill(matParams.channelWidth, 1.U(1.W))
  }

  io.busRResp.valid := issueSideUramIf.d.valid
  issueSideUramIf.d.ready := io.busRResp.ready
  io.busRResp.bits.info := issueSideUramIf.d.bits.id.asTypeOf(
    new MatTileReadInfo(matParams, operandParams)
  )
  io.busRResp.bits.data.zipWithIndex.foreach { case (data, idx) =>
    data := issueSideUramIf.d.bits.data
      .map(_(idx))
      .getOrElse(0.U)
      .asTypeOf(Vec(matParams.channelWidth, UInt(8.W)))
  }
}

/** Scale metadata shared by the request and response interfaces. */
class MatScaleReadInfo(scaleParams: MatScaleParams) extends Bundle {
  val ownerId = UInt(scaleParams.ownerIdWidth.W)
  val position = UInt(scaleParams.positionWidth.W)
}

/** Dedicated packed-scale request.  One request reads one aligned URAM word. */
class MatScaleReadReq(matParams: MatTaskConfig, scaleParams: MatScaleParams) extends Bundle {
  val info = new MatScaleReadInfo(scaleParams)
  val addr = UInt(matParams.addrWidth.W)
  val uramRange = new URAMRange
}

/** Dedicated packed-scale response.  Request order is preserved by URAM. */
class MatScaleReadResp(scaleParams: MatScaleParams) extends Bundle {
  val info = new MatScaleReadInfo(scaleParams)
  val data = Vec(MatProtocol.ScaleWordBytes, UInt(8.W))
}

/** Dedicated one-port scale reader.
  *
  * A-scale and B-scale each instantiate this leaf, so the URAM sideband no
  * longer carries a source id and there is no request/response arbitration.
  * Every accepted request is one aligned, full 32-byte scale micro-tile.
  */
class MatScaleReadTaskIssue(
    matParams: MatTaskConfig,
    scaleParams: MatScaleParams,
    interruptSource: String = "neomat_uram_scale_read"
) extends Module {
  private val regIdWidth = scaleParams.ownerIdWidth
  private val posWidth = scaleParams.positionWidth
  private val trackPosition = scaleParams.trackPosition

  // A single-word owner has no position bit in its URAM tag.
  class ExtInfo extends Bundle {
    val ownerId = UInt(regIdWidth.W)
    val position = if (trackPosition) Some(UInt(posWidth.W)) else None
  }

  private val channelParams = URAMChannelParms(
    portCount = MatProtocol.ScaleReadPorts,
    portBytes = matParams.channelWidth,
    uramParams = matParams.uramParms,
    readable = true,
    writeable = false,
    idWidth = (new ExtInfo).getWidth,
    fifoSize = 8
  )

  val io = IO(new Bundle {
    val busRReq = Flipped(Decoupled(
      new MatScaleReadReq(matParams, scaleParams)))
    val busRResp = Decoupled(new MatScaleReadResp(scaleParams))
    val uramIf = new URAMIf(channelParams)
  })
  private val uramChecker = Module(new URAMAccessChecker(channelParams, interruptSource))
  io.uramIf <> uramChecker.io.out
  private val issueSideUramIf = uramChecker.io.in

  // Register generated addresses and their access range together before checking.
  private val requestQ = Module(new FastQueue(new Bundle {
    val a = new URAMReq(channelParams)
    val range = new URAMRange
  }, 2)).io
  issueSideUramIf.a.valid := requestQ.deq.valid
  requestQ.deq.ready := issueSideUramIf.a.ready
  issueSideUramIf.a.bits := requestQ.deq.bits.a
  uramChecker.io.range := requestQ.deq.bits.range
  requestQ.enq.bits.range := io.busRReq.bits.uramRange

  requestQ.enq.valid := io.busRReq.valid
  io.busRReq.ready := requestQ.enq.ready

  val inInfo = Wire(new ExtInfo)
  inInfo.ownerId := io.busRReq.bits.info.ownerId
  inInfo.position.foreach(_ := io.busRReq.bits.info.position)

  requestQ.enq.bits.a.id := inInfo.asUInt
  requestQ.enq.bits.a.port(0).valid := true.B
  requestQ.enq.bits.a.port(0).bits.address := io.busRReq.bits.addr
  requestQ.enq.bits.a.port(0).bits.byteEnable := Fill(matParams.channelWidth, 1.U(1.W))

  val outInfo = issueSideUramIf.d.bits.id.asTypeOf(new ExtInfo)
  io.busRResp.valid := issueSideUramIf.d.valid
  issueSideUramIf.d.ready := io.busRResp.ready
  io.busRResp.bits.info.ownerId := outInfo.ownerId
  io.busRResp.bits.info.position := outInfo.position.getOrElse(0.U)
  io.busRResp.bits.data :=
    issueSideUramIf.d.bits.data.get(0).asTypeOf(Vec(matParams.channelWidth, UInt(8.W)))
}

class MatCReadReq(matParams: MatTaskConfig, resultParams: MatResultParams) extends Bundle {
  val position = UInt(resultParams.readPositionWidth.W)
  val addr = UInt(matParams.addrWidth.W)
  val stride = UInt(matParams.addrWidth.W)
  val swizzle = UInt(24.W)
  val uramRange = new URAMRange
}

class MatCReadResp(resultParams: MatResultParams) extends Bundle {
  val position = UInt(resultParams.readPositionWidth.W)
  val data = Vec(resultParams.rowsPerBlock, Vec(resultParams.cols, UInt(32.W)))
}

class MatCReadTaskIssue(
    matParams: MatTaskConfig,
    resultParams: MatResultParams,
    interruptSource: String = "neomat_uram_c_read"
) extends Module {
  require(resultParams.cols == matParams.cN && resultParams.wordBytes == matParams.channelWidth &&
    resultParams.wordBytes == matParams.uramParms.uramWord)
  // Each result row uses one URAM read port.
  private val readPorts = resultParams.rowsPerBlock
  private val posWidth = resultParams.readPositionWidth

  private val channelParams = URAMChannelParms(
    portCount = readPorts,
    portBytes = matParams.channelWidth,
    uramParams = matParams.uramParms,
    readable = true,
    writeable = false,
    idWidth = posWidth,
    fifoSize = 8
  )

  val io = IO(new Bundle {
    val busRReq = Flipped(Decoupled(new MatCReadReq(matParams, resultParams)))
    val busRResp = Decoupled(new MatCReadResp(resultParams))
    val uramIf = new URAMIf(channelParams)
  })
  private val uramChecker = Module(new URAMAccessChecker(channelParams, interruptSource))
  io.uramIf <> uramChecker.io.out
  private val issueSideUramIf = uramChecker.io.in

  // Register generated addresses and their access range together before checking.
  private val requestQ = Module(new FastQueue(new Bundle {
    val a = new URAMReq(channelParams)
    val range = new URAMRange
  }, 2)).io
  issueSideUramIf.a.valid := requestQ.deq.valid
  requestQ.deq.ready := issueSideUramIf.a.ready
  issueSideUramIf.a.bits := requestQ.deq.bits.a
  uramChecker.io.range := requestQ.deq.bits.range
  requestQ.enq.bits.range := io.busRReq.bits.uramRange

  requestQ.enq.valid := io.busRReq.valid
  io.busRReq.ready := requestQ.enq.ready

  requestQ.enq.bits.a.id := io.busRReq.bits.position
  requestQ.enq.bits.a.port.zipWithIndex.foreach { case (port, index) =>
    val rawAddrWide = io.busRReq.bits.addr + io.busRReq.bits.stride * index.U
    val rawAddr = rawAddrWide(matParams.addrWidth - 1, 0)
    port.valid := true.B
    port.bits.address := SwizzleAddr(rawAddr, io.busRReq.bits.swizzle)
    port.bits.byteEnable := Fill(matParams.channelWidth, 1.U(1.W))
  }

  io.busRResp.valid := issueSideUramIf.d.valid
  issueSideUramIf.d.ready := io.busRResp.ready
  io.busRResp.bits.position := issueSideUramIf.d.bits.id
  for (row <- 0 until readPorts) {
    io.busRResp.bits.data(row) := issueSideUramIf.d.bits.data.get(row)
      .asTypeOf(Vec(matParams.cN, UInt(32.W)))
  }
}
