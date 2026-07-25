package rvtng.neodma

import chisel3._
import chisel3.util._

object NeoDMAPaddingReader {
  val RequestBufferEntries = 16
}

class NeoDMAPaddingReader(params: NeoDMAParams) extends Module {
  val readReq = IO(Flipped(Decoupled(new NeoDMAPhysicalReadRequest(params))))
  val readOut = IO(Decoupled(new NeoDMARawReadTransaction(params)))

  private val requestQueue = Module(new Queue(
    gen = new NeoDMAPhysicalReadRequest(params),
    entries = NeoDMAPaddingReader.RequestBufferEntries,
    pipe = true,
    flow = false
  )).io
  requestQueue.enq <> readReq

  private val request = requestQueue.deq
  private val beatIndex = Reg(UInt(params.burstLenBits.W))
  private val lastBeat = beatIndex === request.bits.beatsMinusOne

  request.ready := readOut.ready && lastBeat
  when(requestQueue.enq.fire && !request.valid) {
    beatIndex := 0.U
  }.elsewhen(readOut.fire) {
    beatIndex := Mux(lastBeat, 0.U, beatIndex + 1.U)
  }

  readOut.valid := request.valid
  readOut.bits.data.foreach(_ := 0.U)
  readOut.bits.id := (request.bits.firstTransactionId + beatIndex)(params.log2MaxOutStanding - 1, 0)
  readOut.bits.padding := true.B
}
