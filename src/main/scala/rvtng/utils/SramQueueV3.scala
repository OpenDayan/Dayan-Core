package rvtng.utils

import chisel3._
import chisel3.util._
import chisel3.experimental.requireIsChiselType
import xs.utils.sram.DualPortSramTemplate

class SramQueueSlow[T <: Data](
  val gen:      T,
  val entries:  Int,
  val hasMbist: Boolean = true,
  val suffix:   String = ""
) extends Module {
  require(entries > 0, "SramQueueSlow must have positive number of entries")
  require(isPow2(entries), "SramQueueSlow entries must be a power of 2")
  requireIsChiselType(gen)

  val io = IO(new Bundle {
    val enq = Flipped(Decoupled(gen))
    val deq = Decoupled(gen)
  })

  private val ptrWidth = log2Ceil(entries)
  private val countWidth = log2Ceil(entries + 1)

  private val wrPtr = RegInit(0.U(ptrWidth.W))
  private val rdPtr = RegInit(0.U(ptrWidth.W))
  private val count = RegInit(0.U(countWidth.W))

  private val nextCount = Mux(io.enq.fire ^ io.deq.fire, Mux(io.enq.fire, count + 1.U, count - 1.U), count)

  private val empty = count === 0.U
  private val nextEmpty = nextCount === 0.U
  private val nextWrPtr = Mux(io.enq.fire, wrPtr + 1.U, wrPtr)
  private val nextRdPtr = Mux(io.deq.fire, rdPtr + 1.U, rdPtr)

  count := nextCount
  wrPtr := nextWrPtr
  rdPtr := nextRdPtr

  private val ram = Module(new DualPortSramTemplate[T](
    gen = gen,
    set = entries,
    way = 1,
    hasMbist = hasMbist,
    suffix = suffix,
    moduleName = Some("SramQueueSram")
  ))

  private val rwConflict = ((count === 1.U && io.deq.fire) || empty) && io.enq.fire

  private val rForward         = io.enq.valid && empty
  private val rwConflictD1     = RegNext(rwConflict, false.B)
  private val rwConflictDataD1 = RegEnable(io.enq.bits, rwConflict)

  ram.io.wreq.valid := io.enq.fire
  ram.io.wreq.bits.addr := wrPtr
  ram.io.wreq.bits.data := VecInit(Seq.fill(1)(io.enq.bits))

  ram.io.rreq.valid := !nextEmpty && !rwConflict
  ram.io.rreq.bits := nextRdPtr

  io.enq.ready := count =/= entries.U

  io.deq.valid := !empty || io.enq.valid
  io.deq.bits := Mux(rForward, io.enq.bits, Mux(rwConflictD1, rwConflictDataD1, ram.io.rresp.bits.head))
}


class SramQueueV3[T <: Data](
  val gen:      T,
  val entries:  Int,
  val hasMbist: Boolean = true,
  val suffix:   String = ""
) extends Module {
  require(entries > 0, "SramQueueV3 must have positive number of entries")
  requireIsChiselType(gen)

  val io = IO(new Bundle {
    val enq = Flipped(Decoupled(gen))
    val deq = Decoupled(gen)
  })

  private val sramQueue = Module(new SramQueueSlow(
    gen      = gen,
    entries  = entries,
    hasMbist = hasMbist,
    suffix   = suffix
  ))

  private val outPipe = Module(new Queue(
    gen     = gen,
    entries = 1,
    pipe    = true,
    flow    = false
  ))

  sramQueue.io.enq <> io.enq
  outPipe.io.enq <> sramQueue.io.deq
  io.deq <> outPipe.io.deq
}
