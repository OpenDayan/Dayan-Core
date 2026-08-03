package rvtng.neodma

import chisel3._
import chisel3.util._
import freechips.rocketchip.amba.axi4._
import rvtng.bus.{AXI4URAMSwizzleMBS, AXI4URAMUser}

class NeoDMAAXIWriter(params: NeoDMAParams) extends Module {
  private val axiParams = AXI4URAMUser.bundleParameters(
    params.addressBits,
    params.dataBits,
    params.log2MaxOutStanding
  )

  val writeReq = IO(Flipped(Decoupled(new NeoDMAWriteRequest(params))))
  val completion = IO(Decoupled(UInt(params.log2MaxOutStanding.W)))
  val axi = IO(new AXI4Bundle(axiParams))

  axi.ar.valid := false.B
  axi.ar.bits := DontCare
  axi.r.ready := true.B

  private val requestQueue = Module(
    new Queue(new NeoDMAWriteRequest(params), 1, pipe = true, flow = true)
  ).io
  requestQueue.enq <> writeReq
  private val request = requestQueue.deq

  // 首个数据拍同时推进写地址和写数据通道；写地址单独先握手时只保存一个控制位。
  private val tailBeats = RegInit(0.U(params.burstCountBits.W))
  private val awSent = RegInit(false.B)
  private val firstBeat = tailBeats === 0.U
  private val addressAccepted = !firstBeat || awSent || axi.aw.ready

  axi.aw.valid := request.valid && firstBeat && !awSent
  axi.aw.bits.addr := request.bits.addr
  axi.aw.bits.id := request.bits.id
  axi.aw.bits.size := params.byteOffsetBits.U
  axi.aw.bits.len := request.bits.burstBeats - 1.U
  axi.aw.bits.burst := 1.U
  axi.aw.bits.lock := 0.U
  axi.aw.bits.cache := 0.U
  axi.aw.bits.prot := 0.U
  axi.aw.bits.qos := 0.U
  axi.aw.bits.user(AXI4URAMSwizzleMBS) := Cat(
    request.bits.swizzle.m,
    request.bits.swizzle.b,
    request.bits.swizzle.s
  )

  axi.w.valid := request.valid && addressAccepted
  axi.w.bits.data := request.bits.data.asUInt
  axi.w.bits.strb := request.bits.mask
  axi.w.bits.last := Mux(firstBeat, request.bits.burstBeats === 1.U, tailBeats === 1.U)
  request.ready := axi.w.ready && addressAccepted

  when(axi.w.fire) {
    assert(!firstBeat || request.bits.burstBeats =/= 0.U)
    tailBeats := Mux(firstBeat, request.bits.burstBeats - 1.U, tailBeats - 1.U)
    awSent := false.B
  }.elsewhen(axi.aw.fire) {
    awSent := true.B
  }

  completion.valid := axi.b.valid
  completion.bits := axi.b.bits.id
  axi.b.ready := completion.ready
}
