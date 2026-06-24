package rvtng.neouram

import chisel3._
import chisel3.util._

class DPIRAMBase(DWIDTH: Int = 256, AWIDTH: Int = 10)
    extends BlackBox
    with HasBlackBoxInline {
  require(DWIDTH > 0 && DWIDTH % 8 == 0, s"DWIDTH must be byte aligned, got $DWIDTH")
  require(AWIDTH > 0, s"AWIDTH must be positive, got $AWIDTH")

  private val moduleName = s"DPIRAMBase_${DWIDTH}_${AWIDTH}"

  override def desiredName: String = moduleName

  val io = IO(new Bundle {
    val clock = Input(Clock())
    val reset = Input(Reset())

    val enable = Input(Bool())
    val write_enable = Input(Bool())
    val byte_enable = Input(UInt((DWIDTH / 8).W))
    val write_data = Input(UInt(DWIDTH.W))
    val address = Input(UInt(AWIDTH.W))
    val read_data = Output(UInt(DWIDTH.W))

    val id = Input(UInt(32.W))
  })

  setInline(
    s"${moduleName}.sv",
    s"""
       |module ${moduleName} (
       |  input  logic clock,
       |  input  logic reset,
       |  input  logic enable,
       |  input  logic write_enable,
       |  input  logic [${DWIDTH / 8 - 1}:0] byte_enable,
       |  input  logic [${DWIDTH - 1}:0] write_data,
       |  input  logic [${AWIDTH - 1}:0] address,
       |  output logic [${DWIDTH - 1}:0] read_data,
       |  input  logic [31:0] id
       |);
       |`ifdef SYNTHESIS
       |  assign read_data = '0;
       |`else
       |  import "DPI-C" function void DPIRamRead(
       |    input  int id,
       |    input  int address,
       |    output bit [${DWIDTH - 1}:0] data
       |  );
       |
       |  import "DPI-C" function void DPIRamWrite(
       |    input int id,
       |    input int byte_enable,
       |    input int address,
       |    input bit [${DWIDTH - 1}:0] data
       |  );
       |
       |  logic [${DWIDTH - 1}:0] read_data_q;
       |  logic [${DWIDTH - 1}:0] dpi_read_data;
       |  logic read_enable_q;
       |  int dpi_address;
       |
       |  always_ff @(posedge clock) begin
       |    if (reset) begin
       |      read_data_q <= '0;
       |    end else begin
       |      dpi_address = int'(address);
       |      if (enable) begin
       |        if (write_enable) begin
       |          DPIRamWrite(id, byte_enable, dpi_address, write_data);
       |        end else begin
       |          DPIRamRead(id, dpi_address, dpi_read_data);
       |          read_data_q <= dpi_read_data;
       |        end
       |      end
       |    end
       |  end
       |
       |  always_ff @(posedge clock) begin
       |    if (reset) begin
       |      read_enable_q <= 1'b0;
       |      read_data <= '0;
       |    end else begin
       |      read_enable_q <= enable && !write_enable;
       |      if (read_enable_q) begin
       |        read_data <= read_data_q;
       |      end
       |    end
       |  end
       |`endif
       |endmodule
       |""".stripMargin
  )
}

class DPIRAM(depth: Int, dataWidth: Int, id: Int) extends Module {
  require(depth > 0, s"depth must be positive, got $depth")
  require(dataWidth > 0 && dataWidth % 8 == 0, s"dataWidth must be byte aligned, got $dataWidth")

  private val log2Depth = log2Ceil(depth)

  val en = IO(Input(Bool()))
  val we = IO(Input(Bool()))
  val be = IO(Input(UInt((dataWidth / 8).W)))
  val wdata = IO(Input(UInt(dataWidth.W)))
  val addr = IO(Input(UInt(log2Depth.W)))
  val rdata = IO(Output(UInt(dataWidth.W)))

  private val core = Module(new DPIRAMBase(dataWidth, log2Depth))
  core.io.clock := clock
  core.io.reset := reset
  core.io.enable := en
  core.io.write_enable := we
  core.io.byte_enable := be
  core.io.write_data := wdata
  core.io.address := addr
  core.io.id := id.U
  rdata := core.io.read_data
}
