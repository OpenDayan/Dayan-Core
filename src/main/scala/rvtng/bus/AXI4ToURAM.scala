package rvtng.bus

import chisel3._
import chisel3.util._

import freechips.rocketchip.amba.axi4._
import rvtng.neouram.{
  SwizzleAddr,
  URAMChannelParms,
  URAMIf,
  URAMParms,
  URAMReq
}

/** Converts AXI4 bursts into an ordered stream of single-beat URAM requests.
  *
  * The URAM channel returns responses in request order. The per-beat metadata
  * carried in `URAMReq.id` is therefore sufficient to reconstruct RLAST and to
  * emit exactly one B response for each write burst. No per-ID outstanding
  * limiter is needed in front of this module.
  */
class AXI4ToURAM(
    val axi4Params: AXI4BundleParameters,
    val uramParms: URAMParms
) extends Module {
  private val axiBeatBytes = axi4Params.dataBits / 8
  private val axiOffsetBits = log2Ceil(axiBeatBytes)
  private val uramPortBytes = 32
  private val uramPortCount = axiBeatBytes / uramPortBytes
  private val uramPortAddressMask =
    ~((uramPortBytes - 1).U(uramParms.addrWidth.W))
  require(isPow2(axiBeatBytes), "AXI beat bytes must be a power of two")
  require(
    axiBeatBytes % uramPortCount == 0 &&
      uramPortBytes % uramParms.uramWord == 0,
    s"$axiBeatBytes-byte AXI beats cannot be split into $uramPortCount aligned URAM ports"
  )
  require(
    axi4Params.requestFields.exists(_.key == AXI4URAMSwizzleMBS),
    "AXI4ToURAM requires the 24-bit URAM SwizzleMBS request field"
  )

  private class ResponseInfo extends Bundle {
    val id = UInt(axi4Params.idBits.W)
    val write = Bool()
    val last = Bool()
  }

  private val uramChannelParams = URAMChannelParms(
    portCount = uramPortCount,
    portBytes = uramPortBytes,
    uramParams = uramParms,
    readable = true,
    writeable = true,
    idWidth = (new ResponseInfo).getWidth,
    fifoSize = 8,
    earlyDeallocate = false
  )

  val io = IO(new Bundle {
    val axi4 = Flipped(new AXI4Bundle(axi4Params))
    val uramIf = new URAMIf(uramChannelParams)
  })

  private def burstAddress(
      base: UInt,
      len: UInt,
      size: UInt,
      burst: UInt,
      beat: UInt
  ): UInt = {
    val wideBeat = Wire(UInt(axi4Params.addrBits.W))
    wideBeat := beat
    val incremented = base + (wideBeat << size)

    val wideBeatCount = Wire(UInt(axi4Params.addrBits.W))
    wideBeatCount := len +& 1.U
    val wrapBytes = wideBeatCount << size
    val wrapMask = wrapBytes - 1.U
    val wrapped = (base & ~wrapMask) | (incremented & wrapMask)

    MuxLookup(burst, incremented)(Seq(
      AXI4Parameters.BURST_FIXED -> base,
      AXI4Parameters.BURST_INCR -> incremented,
      AXI4Parameters.BURST_WRAP -> wrapped
    ))
  }

  private def readByteEnable(address: UInt, size: UInt): UInt = {
    val offset = address(axiOffsetBits - 1, 0)
    val transferBytes = (1.U << size)(axiOffsetBits, 0)
    val baseMask = VecInit
      .tabulate(axiBeatBytes)(i => i.U < transferBytes)
      .asUInt
    (baseMask << offset)(axiBeatBytes - 1, 0)
  }

  private def assertLegalAddressChannel(
      fire: Bool,
      len: UInt,
      size: UInt,
      burst: UInt
  ): Unit = {
    when(fire) {
      assert(size <= axiOffsetBits.U, "AXI beat is wider than the AXI/URAM port")
      assert(
        burst =/= 3.U,
        "reserved AXI burst type is not supported"
      )
      when(burst === AXI4Parameters.BURST_WRAP) {
        assert(
          len === 1.U || len === 3.U || len === 7.U || len === 15.U,
          "AXI WRAP bursts must contain 2, 4, 8, or 16 beats"
        )
      }
    }
  }

  assertLegalAddressChannel(
    io.axi4.ar.fire,
    io.axi4.ar.bits.len,
    io.axi4.ar.bits.size,
    io.axi4.ar.bits.burst
  )
  assertLegalAddressChannel(
    io.axi4.aw.fire,
    io.axi4.aw.bits.len,
    io.axi4.aw.bits.size,
    io.axi4.aw.bits.burst
  )

  // 两项入口 FIFO 同时切断 valid/data 与 ready 的组合传播；它们只解耦 AXI
  // 独立通道，不限制已经被 URAM 接收的请求数量。
  private val ar = Queue(io.axi4.ar, 2, pipe = false, flow = false)
  private val aw = Queue(io.axi4.aw, 2, pipe = false, flow = false)
  private val w = Queue(io.axi4.w, 2, pipe = false, flow = false)

  private val readBeat = RegInit(0.U(AXI4Parameters.lenBits.W))
  private val writeBeat = RegInit(0.U(AXI4Parameters.lenBits.W))

  private val readAddress = burstAddress(
    ar.bits.addr,
    ar.bits.len,
    ar.bits.size,
    ar.bits.burst,
    readBeat
  )
  private val writeAddress = burstAddress(
    aw.bits.addr,
    aw.bits.len,
    aw.bits.size,
    aw.bits.burst,
    writeBeat
  )
  private val readLast = readBeat === ar.bits.len
  private val writeLast = writeBeat === aw.bits.len
  private val readPortByteEnable =
    readByteEnable(readAddress, ar.bits.size)
      .asTypeOf(Vec(uramPortCount, UInt(uramPortBytes.W)))
  private val writePortByteEnable =
    w.bits.strb.asTypeOf(Vec(uramPortCount, UInt(uramPortBytes.W)))
  private val writePortData =
    w.bits.data.asTypeOf(Vec(uramPortCount, UInt((uramPortBytes * 8).W)))

  private val readRequest = Wire(Decoupled(new URAMReq(uramChannelParams)))
  private val readInfo = Wire(new ResponseInfo)
  readInfo.id := ar.bits.id
  readInfo.write := false.B
  readInfo.last := readLast
  readRequest.valid := ar.valid
  readRequest.bits.id := readInfo.asUInt
  for (port <- 0 until uramPortCount) {
    val localAddress =
      Cat(readAddress(uramParms.addrWidth - 1, axiOffsetBits), (port * uramPortBytes).U(axiOffsetBits.W))
    val swizzledAddress = SwizzleAddr(
      localAddress,
      ar.bits.user(AXI4URAMSwizzleMBS)
    )
    readRequest.bits.port(port).valid := readPortByteEnable(port).orR
    readRequest.bits.port(port).bits.address :=
      swizzledAddress & uramPortAddressMask
    readRequest.bits.port(port).bits.byteEnable := readPortByteEnable(port)
    readRequest.bits.port(port).bits.data.foreach(_ := 0.U)
    readRequest.bits.port(port).bits.writeEnable.foreach(_ := false.B)
  }

  ar.ready := readRequest.fire && readLast
  when(readRequest.fire) {
    readBeat := Mux(readLast, 0.U, readBeat + 1.U)
  }

  private val writeRequest = Wire(Decoupled(new URAMReq(uramChannelParams)))
  private val writeInfo = Wire(new ResponseInfo)
  writeInfo.id := aw.bits.id
  writeInfo.write := true.B
  writeInfo.last := writeLast
  writeRequest.valid := aw.valid && w.valid
  writeRequest.bits.id := writeInfo.asUInt
  for (port <- 0 until uramPortCount) {
    val localAddress =
      Cat(writeAddress(uramParms.addrWidth - 1, axiOffsetBits), (port * uramPortBytes).U(axiOffsetBits.W))
    val swizzledAddress = SwizzleAddr(
      localAddress,
      aw.bits.user(AXI4URAMSwizzleMBS)
    )
    writeRequest.bits.port(port).valid := writePortByteEnable(port).orR
    writeRequest.bits.port(port).bits.address :=
      swizzledAddress & uramPortAddressMask
    writeRequest.bits.port(port).bits.byteEnable := writePortByteEnable(port)
    writeRequest.bits.port(port).bits.data.foreach(_ := writePortData(port))
    writeRequest.bits.port(port).bits.writeEnable.foreach(_ := true.B)
  }

  aw.ready := writeRequest.fire && writeLast
  w.ready := writeRequest.ready && aw.valid
  when(writeRequest.fire) {
    assert(
      w.bits.last === writeLast,
      "AXI WLAST does not match AWLEN"
    )
    writeBeat := Mux(writeLast, 0.U, writeBeat + 1.U)
  }

  // Reads and writes share one ordered URAM channel. Arbitration can interleave
  // their beats; ResponseInfo travels with every request and demultiplexes the
  // globally ordered response stream without an outstanding table.
  private val requestArbiter = Module(
    new RRArbiter(new URAMReq(uramChannelParams), 2, initLastGrant = true)
  )
  requestArbiter.io.in(0) <> writeRequest
  requestArbiter.io.in(1) <> readRequest
  io.uramIf.a <> requestArbiter.io.out

  // Response queues are the real backpressure resources. They let the URAM
  // response FIFO continue draining across short AXI R/B stalls. Disabling
  // both pipe and flow cuts the forward valid/data path and the backward ready
  // path at the core boundary.
  private val rQueue = Module(
    new Queue(new AXI4BundleR(axi4Params), 2, pipe = false, flow = false)
  )
  private val bQueue = Module(
    new Queue(new AXI4BundleB(axi4Params), 2, pipe = false, flow = false)
  )
  io.axi4.r <> rQueue.io.deq
  io.axi4.b <> bQueue.io.deq

  private val responseInfo = io.uramIf.d.bits.id.asTypeOf(new ResponseInfo)

  rQueue.io.enq.valid := io.uramIf.d.valid && !responseInfo.write
  rQueue.io.enq.bits := 0.U.asTypeOf(rQueue.io.enq.bits)
  rQueue.io.enq.bits.id := responseInfo.id
  rQueue.io.enq.bits.data := io.uramIf.d.bits.data.get.asUInt
  rQueue.io.enq.bits.resp := AXI4Parameters.RESP_OKAY
  rQueue.io.enq.bits.last := responseInfo.last

  bQueue.io.enq.valid :=
    io.uramIf.d.valid && responseInfo.write && responseInfo.last
  bQueue.io.enq.bits := 0.U.asTypeOf(bQueue.io.enq.bits)
  bQueue.io.enq.bits.id := responseInfo.id
  bQueue.io.enq.bits.resp := AXI4Parameters.RESP_OKAY

  private val responseSinkReady = Mux(
    responseInfo.write,
    !responseInfo.last || bQueue.io.enq.ready,
    rQueue.io.enq.ready
  )
  io.uramIf.d.ready := !io.uramIf.d.valid || responseSinkReady
}
