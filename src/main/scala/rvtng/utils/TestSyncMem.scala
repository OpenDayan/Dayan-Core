package rvtng.utils

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

class TestSyncMem extends Module {
    val io = IO(new Bundle {
        val we = Input(Bool())
        val waddr = Input(UInt(8.W))
        val raddr = Input(UInt(8.W))
        val wdata = Input(UInt(64.W))
        val rdata = Output(UInt(64.W))
    })

    val mem = SyncReadMem(256, UInt(64.W))

    io.rdata := DontCare
    when(io.we) {
        mem.write(io.waddr, io.wdata)
    }.otherwise {
        io.rdata := mem.read(io.raddr)
    }

    // IT WORKS!

}

object TestSyncMem extends App {
  ChiselStage.emitSystemVerilog(
    new TestSyncMem(),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/TestSyncMem"
    )
  )
}

