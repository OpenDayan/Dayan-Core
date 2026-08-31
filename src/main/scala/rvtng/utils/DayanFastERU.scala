package rvtng.utils

import chisel3._
import chisel3.util._

object DayanFastERU {
  val Latency: Int = 5
  val Exp2Function: Int = 1
  val RcpFunction: Int = 2
}

class DayanFastERUBase extends BlackBox
    with HasBlackBoxResource {
  override def desiredName: String = "dayan_fast_eru"

  val io = IO(new Bundle {
    val clk = Input(Clock())
    val reset = Input(Bool())
    val function_id = Input(UInt(2.W))
    val valid = Input(Bool())
    val fp_in_0 = Input(UInt(32.W))
    val fp_in_1 = Input(UInt(32.W))
    val fp_in_2 = Input(UInt(32.W))
    val fp_in_3 = Input(UInt(32.W))
    val fp_in_4 = Input(UInt(32.W))
    val fp_in_5 = Input(UInt(32.W))
    val fp_in_6 = Input(UInt(32.W))
    val fp_in_7 = Input(UInt(32.W))
    val out = Output(UInt(264.W))
  })

  addResource("/verilog/dayan_fast_eru.sv")
}

/** Five-stage, eight-lane FP32 exp2/reciprocal pipeline.
  *
  * functionId: 1 = exp2, 2 = reciprocal.
  */
class DayanFastERU extends Module {
  val latency: Int = DayanFastERU.Latency

  val io = IO(new Bundle {
    val functionId = Input(UInt(2.W))
    val fpIn = Input(Vec(8, UInt(32.W)))
    val valid = Input(Bool())
    val out = Output(Vec(8, UInt(32.W)))
    val outValid = Output(Bool())
  })

  private val base = Module(new DayanFastERUBase)
  base.io.clk := clock
  base.io.reset := reset.asBool
  base.io.function_id := io.functionId
  base.io.valid := io.valid
  base.io.fp_in_0 := io.fpIn(0)
  base.io.fp_in_1 := io.fpIn(1)
  base.io.fp_in_2 := io.fpIn(2)
  base.io.fp_in_3 := io.fpIn(3)
  base.io.fp_in_4 := io.fpIn(4)
  base.io.fp_in_5 := io.fpIn(5)
  base.io.fp_in_6 := io.fpIn(6)
  base.io.fp_in_7 := io.fpIn(7)

  for (lane <- 0 until 8) {
    io.out(lane) := base.io.out(32 * lane + 31, 32 * lane)
  }
  io.outValid := base.io.out(256)
}
