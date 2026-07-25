package rvtng.neodma

import chisel3._
import chisel3.util._

class NeoDMAPaddingReader(params: NeoDMAParams) extends Module {
  val readReq = IO(Flipped(Decoupled(new NeoDMAPhysicalReadRequest(params))))
  val readOut = IO(Decoupled(new NeoDMARawReadTransaction(params)))

  private val valid = RegInit(false.B)
  private val id = Reg(UInt(params.log2MaxOutStanding.W))

  readReq.ready := !valid || readOut.ready
  when(readReq.fire) {
    valid := true.B
    id := readReq.bits.firstTransactionId
    assert(readReq.bits.beatsMinusOne === 0.U)
  }.elsewhen(readOut.fire) {
    valid := false.B
  }

  readOut.valid := valid
  readOut.bits.data.foreach(_ := 0.U)
  readOut.bits.id := id
  readOut.bits.padding := true.B
}
