package rvtng.utils

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

class TestLatency extends Module {
    val io = IO(new Bundle {
        val inst = Input(Vec(2, UInt(32.W)))
        val sel = Input(Bool())
        val addr = Output(UInt(39.W))
    })
    val rf = Reg(Vec(32, UInt(64.W)))

    val inst2 = RegNext(io.inst)
    val inst  = inst2(RegNext(io.sel))

    val rs1 = rf(inst(19, 15))
    val addr = (rs1.asSInt + Cat(inst(31, 25), Mux(inst(0), inst(24, 20), inst(11, 7))).asSInt).asUInt

    io.addr := RegNext(addr)
}

object TestLatency extends App {
  ChiselStage.emitSystemVerilog(
    new TestLatency(),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/TestLatency"
    )
  )
}
