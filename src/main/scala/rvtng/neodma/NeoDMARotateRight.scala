package rvtng.neodma

import chisel3._
import chisel3.util._

class NeoDMARotateRequest[T <: Data](gen: T, lanes: Int) extends Bundle {
  val data = Vec(lanes, gen)
  val amount = UInt(log2Ceil(lanes).W)
}

class NeoDMARotateRight[T <: Data](gen: T, lanes: Int = 64) extends Module {
  require(isPow2(lanes))

  val in = IO(Flipped(Decoupled(new NeoDMARotateRequest(gen, lanes))))
  val out = IO(Decoupled(Vec(lanes, gen)))

  // 每一级只选择原位置或固定二次幂偏移，构成对数级桶形移位器。
  private val rotated = (0 until log2Ceil(lanes)).foldLeft(in.bits.data) { (previous, stage) =>
    val distance = 1 << stage
    VecInit.tabulate(lanes) { lane =>
      Mux(in.bits.amount(stage), previous((lane + distance) & (lanes - 1)), previous(lane))
    }
  }

  // 输出队列既提供一拍寄存，也完整传递下游反压。
  private val outputQueue = Module(new Queue(Vec(lanes, gen), 1, pipe = true, flow = false)).io
  outputQueue.enq.valid := in.valid
  outputQueue.enq.bits := rotated
  in.ready := outputQueue.enq.ready
  out <> outputQueue.deq

  private def isPow2(value: Int): Boolean = value > 0 && (value & (value - 1)) == 0
}
