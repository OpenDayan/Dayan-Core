package rvtng.utils

import chisel3._
import chisel3.util._

// 1-Cycle Fixed Latency
class RF1R1WRamBase(addressWidth: Int, dataWidth: Int) extends
  BlackBox(Map("addressWidth" -> addressWidth, "dataWidth" -> dataWidth)) with HasBlackBoxResource {
  val io = IO(new Bundle {
    val clk = Input(Clock())
    val reset = Input(Reset())

    val re = Input(UInt(1.W))
    val raddr = Input(UInt(addressWidth.W))
    val rdata = Output(UInt(dataWidth.W))

    val we = Input(UInt(1.W))
    val waddr = Input(UInt(addressWidth.W))
    val wdata = Input(UInt(dataWidth.W))
  })
  addResource("/verilog/RF1R1WRamBase.sv")
}

// 1-Cycle Fixed Latency with clock enable
class RF1R1WRamGenEN[D <: Data](addressWidth: Int, gen: D) extends Module {
  val re = IO(Input(UInt(1.W)))
  val raddr = IO(Input(UInt(addressWidth.W)))
  val rdata = IO(Output(gen))
  val we = IO(Input(UInt(1.W)))
  val waddr = IO(Input(UInt(addressWidth.W)))
  val wdata = IO(Input(gen))

  val core = Module(new RF1R1WRamBase(addressWidth = addressWidth, dataWidth = gen.getWidth))
  core.io.clk := clock
  core.io.reset := reset
  core.io.re := re
  core.io.raddr := raddr
  rdata := core.io.rdata.asTypeOf(gen)
  core.io.we := we
  core.io.waddr := waddr
  core.io.wdata := wdata.asUInt
}
