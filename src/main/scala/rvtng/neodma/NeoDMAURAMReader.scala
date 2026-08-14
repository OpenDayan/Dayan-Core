package rvtng.neodma

import chisel3._
import chisel3.util._
import rvtng.neouram.{SwizzleAddr, URAMAccessChecker, URAMChannelParms, URAMIf}

class NeoDMAURAMReader(params: NeoDMAParams) extends Module {
  private val portCount = 2
  private val portBytes = params.beatBytes / portCount
  private val portAddressMask = ~((portBytes - 1).U(params.addressBits.W))
  private val channelParams = URAMChannelParms(
    portCount,
    portBytes,
    params.uramParams,
    readable = true,
    writeable = false,
    idWidth = params.log2MaxOutStanding,
    fifoSize = 8,
    earlyDeallocate = true
  )

  val readReq = IO(Flipped(Decoupled(new NeoDMAPhysicalReadRequest(params))))
  val readOut = IO(Decoupled(new NeoDMARawReadTransaction(params)))
  val uram = IO(new URAMIf(channelParams))

  private val uramChecker = Module(new URAMAccessChecker(
    channelParams,
    "neodma_uram_read"
  ))
  uram <> uramChecker.io.out
  private val checkedUram = uramChecker.io.in

  // 突发请求只在请求侧逐数据拍展开；响应完全依靠返回标识符，不阻塞后续请求。
  private val requestQueue = Module(
    new Queue(new NeoDMAPhysicalReadRequest(params), 1, pipe = true, flow = false)
  ).io
  requestQueue.enq <> readReq
  private val request = requestQueue.deq
  uramChecker.io.range := request.bits.uramRange
  private val beatIndex = Reg(UInt(params.burstLenBits.W))
  private val lastBeat = beatIndex === request.bits.beatsMinusOne

  checkedUram.a.valid := request.valid
  checkedUram.a.bits.id := (request.bits.firstTransactionId + beatIndex)(params.log2MaxOutStanding - 1, 0)
  for (port <- 0 until portCount) {
    checkedUram.a.bits.port(port).valid := true.B
    val swizzledAddress = SwizzleAddr(
      request.bits.addr + (beatIndex << params.byteOffsetBits) + (port * portBytes).U,
      request.bits.swizzle.s,
      request.bits.swizzle.b,
      request.bits.swizzle.m
    )
    checkedUram.a.bits.port(port).bits.address := swizzledAddress & portAddressMask
    checkedUram.a.bits.port(port).bits.byteEnable := Fill(portBytes, 1.U)
  }
  request.ready := checkedUram.a.ready && lastBeat
  when(checkedUram.a.fire) {
    when(!lastBeat) {
      beatIndex := beatIndex + 1.U
    }
  }
  when(readReq.fire) {
    beatIndex := 0.U
  }

  readOut.valid := checkedUram.d.valid
  checkedUram.d.ready := readOut.ready
  readOut.bits.data := checkedUram.d.bits.data.get.asUInt.asTypeOf(readOut.bits.data)
  readOut.bits.id := checkedUram.d.bits.id
  readOut.bits.padding := false.B
}
