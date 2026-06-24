package rvtng.utils

import chisel3._
import chisel3.util._

class U4MulBase extends BlackBox
  with HasBlackBoxResource {

  val io = IO(new Bundle {
    val a = Input(UInt(4.W))
    val b = Input(UInt(4.W))
    val c = Output(UInt(8.W))
  })
  addResource("/verilog/U4MulBase.sv")
}
