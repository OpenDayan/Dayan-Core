package rvtng.utils

import chisel3._
import chisel3.util.log2Ceil

private object ROMWrapperVerilog {
  private def hexLiteral(value: BigInt, width: Int): String = {
    val digits = (width + 3) / 4
    val hex = value.toString(16)
    s"${width}'h${"0" * (digits - hex.length)}$hex"
  }

  def apply(moduleName: String, depth: Int, dataWidth: Int, contents: Seq[Option[BigInt]]): String = {
    val addrWidth = log2Ceil(depth)
    val entries = contents.zipWithIndex.collect { case (Some(value), addr) =>
      s"      ${addrWidth}'d$addr: data = ${hexLiteral(value, dataWidth)};"
    }.mkString("\n")

    s"""// Auto-generated behavioral ROM.
       |// This module is a replacement boundary. A technology-specific implementation
       |// may replace this file as long as the module name and addr/data ports are kept.
       |module $moduleName (
       |  input  logic [${addrWidth - 1}:0] addr,
       |  output logic [${dataWidth - 1}:0] data
       |);
       |  always_comb begin
       |    case (addr)
       |$entries
       |      default: data = 'x;
       |    endcase
       |  end
       |endmodule
       |""".stripMargin
  }
}

/** Purely combinational ROM macro boundary. Undefined rows return `x`. */
class ROMWrapper(name: String, depth: Int, dataWidth: Int, contents: Seq[Option[BigInt]]) extends ExtModule {
  require(name.matches("[A-Za-z_][A-Za-z0-9_]*"), s"Illegal ROM wrapper name: $name")
  require(depth > 1, s"ROM depth must be greater than one, got $depth")
  require(dataWidth > 0, s"ROM data width must be positive, got $dataWidth")
  require(contents.size == depth,
    s"ROM $name expects $depth values, got ${contents.size}")

  private val maxValue = (BigInt(1) << dataWidth) - 1
  require(contents.flatten.forall(value => value >= 0 && value <= maxValue),
    s"ROM $name contains a value wider than $dataWidth bits")

  override val desiredName: String = s"rom_wrapper_$name"

  val io = FlatIO(new Bundle {
    val addr = Input(UInt(log2Ceil(depth).W))
    val data = Output(UInt(dataWidth.W))
  })

  setInline(
    s"$desiredName.sv",
    ROMWrapperVerilog(desiredName, depth, dataWidth, contents)
  )
}
