package rvtng.neodma

import chisel3._
import chisel3.util.log2Ceil

class NeoDMARotateRight[T <: Data](gen: T, lanes: Int = 64) extends Module {
  require(isPow2(lanes))

  val in = IO(Input(Vec(lanes, gen)))
  val amount = IO(Input(UInt(log2Ceil(lanes).W)))
  val out = IO(Output(Vec(lanes, gen)))

  // 输出第零项对应旋转前的指定项，索引自然回绕。
  for (i <- 0 until lanes) {
    out(i) := in((i.U + amount)(log2Ceil(lanes) - 1, 0))
  }

  private def isPow2(value: Int): Boolean = value > 0 && (value & (value - 1)) == 0
}
