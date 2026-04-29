package rvtng.neodpa

import chisel3._
import hardfloat._
import _root_.circt.stage.ChiselStage

class SignedFIXToFN(val wI: Int, val wF: Int, val expWidth: Int, val sigWidth: Int) extends Module {
  val data = IO(Input(SInt((wI + wF).W)))
  val fp   = IO(Output(UInt((1 + expWidth + sigWidth).W)))

  val fix = Wire(new SignedFIX(wI, wF))
  fix.data := data
  fp := fix.toFN(expWidth, sigWidth)
}

object SignedFIXToFN extends App {
  ChiselStage.emitSystemVerilog(
    new SignedFIXToFN(1, 23, 8, 23),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/SignedFIXToFN"
    )
  )
}
