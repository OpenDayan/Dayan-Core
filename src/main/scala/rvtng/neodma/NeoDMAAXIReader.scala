package rvtng.neodma

import chisel3._
import chisel3.util._
import freechips.rocketchip.amba.axi4._

class NeoDMAAXIReader(params: NeoDMAParams) extends Module {
  private val axiParams = AXI4BundleParameters(params.addressBits, params.dataBits, params.log2MaxOutStanding)

  val readReq = IO(Flipped(Decoupled(new NeoDMAPhysicalReadRequest(params))))
  val readOut = IO(Decoupled(new NeoDMARawReadTransaction(params)))
  val axi = IO(new AXI4Bundle(axiParams))

  axi.aw.valid := false.B
  axi.aw.bits := DontCare
  axi.w.valid := false.B
  axi.w.bits := DontCare
  axi.b.ready := true.B

  axi.ar.valid := readReq.valid
  readReq.ready := axi.ar.ready
  axi.ar.bits.addr := readReq.bits.addr
  private val beatsMinusOne = readReq.bits.beats - 1.U
  private val lastTransactionId = (readReq.bits.firstTransactionId + beatsMinusOne)(
    params.log2MaxOutStanding - 1,
    0
  )
  axi.ar.bits.id := lastTransactionId
  axi.ar.bits.size := params.byteOffsetBits.U
  axi.ar.bits.len := beatsMinusOne
  axi.ar.bits.burst := 1.U
  axi.ar.bits.lock := 0.U
  axi.ar.bits.cache := 0.U
  axi.ar.bits.prot := 0.U
  axi.ar.bits.qos := 0.U

  // 这里只保存总线突发请求的协议进度，不保存任何方阵或事务元信息。
  private val firstBeatDistance = Reg(Vec(params.maxOutStanding, UInt(params.burstCountBits.W)))
  when(axi.ar.fire) {
    firstBeatDistance(lastTransactionId) := beatsMinusOne
    assert(readReq.bits.beats =/= 0.U)
  }

  private val responseDistance = firstBeatDistance(axi.r.bits.id)
  readOut.valid := axi.r.valid
  axi.r.ready := readOut.ready
  readOut.bits.data := axi.r.bits.data.asTypeOf(readOut.bits.data)
  readOut.bits.id := axi.r.bits.id - responseDistance
  readOut.bits.padding := false.B

  when(readOut.fire) {
    assert(axi.r.bits.last === (responseDistance === 0.U))
    when(!axi.r.bits.last) {
      firstBeatDistance(axi.r.bits.id) := responseDistance - 1.U
    }
  }
}
