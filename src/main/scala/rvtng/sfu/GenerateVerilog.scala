package rvtng.sfu

import circt.stage.ChiselStage

/** Verilog生成器 */
object GenerateVerilog extends App {
  println("Generating Verilog for SFU...")
  
  ChiselStage.emitSystemVerilogFile(
    new SpecialFunctionUnit(),
    Array("--target-dir", "generated"),
    Array("-disable-all-randomization", "-strip-debug-info")
  )
  
  println("✓ Verilog generated at: generated/SpecialFunctionUnit.sv")

  println("\nGenerating Verilog for sfu_single...")
  ChiselStage.emitSystemVerilogFile(
    new SFUSingle(),
    Array("--target-dir", "generated"),
    Array("-disable-all-randomization", "-strip-debug-info")
  )
  
  println("✓ Verilog generated at: generated/sfu_single.sv")
  
  println("\nGenerating Verilog for SFUWrapper...")
  ChiselStage.emitSystemVerilogFile(
    new SFUWrapper(),
    Array("--target-dir", "generated"),
    Array("-disable-all-randomization", "-strip-debug-info")
  )
  
  println("✓ Verilog generated at: generated/SFUWrapper.sv")
}
