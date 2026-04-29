package rvtng.neodpa

import chisel3._
import hardfloat._
import _root_.circt.stage.ChiselStage

class SignedFPToFN(val wE: Int, val wI: Int, val wF: Int, val expWidth: Int, val sigWidth: Int) extends Module {
  val exp       = IO(Input(SInt(wE.W)))
  val frac_data = IO(Input(SInt((wI + wF).W)))
  val fp        = IO(Output(UInt((1 + expWidth + sigWidth).W)))

  val sfp = Wire(new SignedFP(wE, wI, wF))
  sfp.exp := exp
  sfp.frac.data := frac_data
  fp := sfp.toFN(expWidth, sigWidth)
}

object SignedFPToFN extends App {
  ChiselStage.emitSystemVerilog(
    new SignedFPToFN(8, 1, 23, 8, 23),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/SignedFPToFN"
    )
  )
}
