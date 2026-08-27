package rvtng.utils

import chisel3._
import chisel3.util._
import rvtng.top.TensorInst

object TensorInstWatchdog {
  val DefaultTimeoutCycles = 1000 * 1000
}

/** Drops a tensor instruction and reports an interrupt after prolonged backpressure.
  *
  * The first `timeoutCycles` consecutive cycles with `in.valid && !out.ready`
  * remain backpressured. On the following cycle, `in.ready` is forced high,
  * `out.valid` is suppressed, and `timeout` pulses with the stuck instruction.
  */
class TensorInstWatchdog(
  val timeoutCycles: Int = TensorInstWatchdog.DefaultTimeoutCycles
) extends Module {
  require(timeoutCycles > 0, "TensorInstWatchdog timeoutCycles must be positive")

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new TensorInst))
    val out = Decoupled(new TensorInst)
    val timeout = Output(new RVTIntRequest)
  })

  private val countWidth = log2Ceil(timeoutCycles + 1)
  private val stalledCycles = RegInit(0.U(countWidth.W))
  private val timeoutNow =
    io.in.valid && !io.out.ready && stalledCycles === timeoutCycles.U

  io.in.ready := io.out.ready || timeoutNow
  io.out.valid := io.in.valid && !timeoutNow
  io.out.bits := io.in.bits

  io.timeout.valid := timeoutNow
  io.timeout.info := io.in.bits.instWord(31, 0)

  when(!io.in.valid || io.out.ready || timeoutNow) {
    stalledCycles := 0.U
  }.otherwise {
    stalledCycles := stalledCycles + 1.U
  }
}
