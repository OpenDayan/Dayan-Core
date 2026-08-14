package rvtng.neodma

import chisel3._
import chisel3.util._
import rvtng.neouram.{SwizzleAddr, URAMAccessChecker, URAMChannelParms, URAMIf}

class NeoDMAURAMWriter(params: NeoDMAParams) extends Module {
  private val portCount = 2
  private val portBytes = params.beatBytes / portCount
  private val portAddressMask = ~((portBytes - 1).U(params.addressBits.W))
  private val channelParams = URAMChannelParms(
    portCount,
    portBytes,
    params.uramParams,
    readable = false,
    writeable = true,
    idWidth = params.log2MaxOutStanding,
    fifoSize = 8,
    earlyDeallocate = true
  )

  val writeReq = IO(Flipped(Decoupled(new NeoDMAWriteRequest(params))))
  val completion = IO(Decoupled(UInt(params.log2MaxOutStanding.W)))
  val uram = IO(new URAMIf(channelParams))

  private val uramChecker = Module(new URAMAccessChecker(
    channelParams,
    "neodma_uram_write"
  ))
  uram <> uramChecker.io.out
  uramChecker.io.range := writeReq.bits.uramRange
  private val checkedUram = uramChecker.io.in

  private val portData = writeReq.bits.data.asUInt.asTypeOf(Vec(portCount, UInt((portBytes * 8).W)))
  private val portMask = writeReq.bits.mask.asTypeOf(Vec(portCount, UInt(portBytes.W)))

  // 请求和响应均直接透传，内部不等待写完成后再接收下一项。
  checkedUram.a.valid := writeReq.valid
  writeReq.ready := checkedUram.a.ready
  checkedUram.a.bits.id := writeReq.bits.id
  for (port <- 0 until portCount) {
    checkedUram.a.bits.port(port).valid := portMask(port).orR
    val swizzledAddress = SwizzleAddr(
      writeReq.bits.addr + (port * portBytes).U,
      writeReq.bits.swizzle.s,
      writeReq.bits.swizzle.b,
      writeReq.bits.swizzle.m
    )
    checkedUram.a.bits.port(port).bits.address := swizzledAddress & portAddressMask
    checkedUram.a.bits.port(port).bits.byteEnable := portMask(port)
    checkedUram.a.bits.port(port).bits.data.foreach(_ := portData(port))
  }

  completion.valid := checkedUram.d.valid
  completion.bits := checkedUram.d.bits.id
  checkedUram.d.ready := completion.ready
}
