package rvtng.neodpa

import chisel3._
import hardfloat._
import _root_.circt.stage.ChiselStage

class SignedFIXToFN(val wI: Int, val wF: Int, val expWidth: Int, val sigWidth: Int) extends Module {
  val data = IO(Input(SInt((wI + wF).W)))
  // sigWidth follows HardFloat convention: includes implicit leading 1
  // For FP32: sigWidth=24, output width = expWidth + sigWidth = 32
  val fp   = IO(Output(UInt((expWidth + sigWidth).W)))

  val fix = Wire(new SignedFIX(wI, wF))
  fix.data := data
  fp := fix.toFN(expWidth, sigWidth)
}

object SignedFIXToFN extends App {
  ChiselStage.emitSystemVerilog(
    new SignedFIXToFN(1, 23, 8, 24),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/SignedFIXToFN"
    )
  )
}
