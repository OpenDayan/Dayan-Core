package rvtng.neodpa

import chisel3._
import hardfloat._
import _root_.circt.stage.ChiselStage

/** 测试 fromFN：IEEE 754 → SignedFIX 数据 */
class SignedFIXFromFN(val wI: Int, val wF: Int, val expWidth: Int, val sigWidth: Int) extends Module {
  val fp   = IO(Input(UInt((expWidth + sigWidth).W)))
  val data = IO(Output(SInt((wI + wF).W)))

  val fix = Wire(new SignedFIX(wI, wF))
  fix.data := 0.S
  data := fix.fromFN(fp, expWidth, sigWidth).data
}

object SignedFIXFromFN extends App {
  ChiselStage.emitSystemVerilog(
    new SignedFIXFromFN(1, 23, 8, 24),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/SignedFIXFromFN"
    )
  )
}
