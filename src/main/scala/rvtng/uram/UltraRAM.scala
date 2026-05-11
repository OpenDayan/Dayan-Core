package rvtng.uram

import chisel3._
import chisel3.util._

class DPIUltraRAM2R1WBase(DWIDTH: Int = 64, AWIDTH: Int = 12) extends
  BlackBox(Map("DWIDTH" -> DWIDTH, "AWIDTH" -> AWIDTH))
  with HasBlackBoxResource {

  val io = IO(new Bundle {
    val core_clk = Input(Clock())
    val reset = Input(Reset())
    val write_enable = Input(Bool ())
    val byte_enable = Input(UInt((DWIDTH/8).W))
    val addra = Input(UInt(AWIDTH.W))
    val dina = Input(UInt(DWIDTH.W))

    val read_enable0  = Input(Bool ())
    val addrb0 = Input(UInt(AWIDTH.W))
    val doutb0 = Output(UInt(DWIDTH.W))

    val read_enable1  = Input(Bool ())
    val addrb1 = Input(UInt(AWIDTH.W))
    val doutb1 = Output(UInt(DWIDTH.W))

    val id = Input(UInt(32.W))
  })
  addResource("/verilog/DPIUltraRAM2R1WBase.sv")
  addResource("/verilog/UltraRAM1R1RWBase.sv")
  require(DWIDTH <= 72, "In URAM, data width should be equal or less than 72bits")
  require(AWIDTH <= 12, "In URAM, address width should be equal or less than 12bits")
}

class UltraRAM2R1W(depth: Int, dataWidth: Int, ID: Int) extends Module {
  val log2Depth = log2Ceil(depth)
  val latency: Int = 2

  val re0: Bool = IO(Input(Bool()))
  val raddr0: UInt = IO(Input(UInt(log2Depth.W)))
  val rdata0: UInt = IO(Output(UInt(dataWidth.W)))
  val re1: Bool = IO(Input(Bool()))
  val raddr1: UInt = IO(Input(UInt(log2Depth.W)))
  val rdata1: UInt = IO(Output(UInt(dataWidth.W)))

  val we: Bool = IO(Input(Bool()))
  val be: UInt = IO(Input(UInt((dataWidth/8).W)))
  val waddr: UInt = IO(Input(UInt(log2Depth.W)))
  val wdata: UInt = IO(Input(UInt(dataWidth.W)))

  val uBase = Module(new DPIUltraRAM2R1WBase(dataWidth, log2Depth))
  uBase.io.core_clk := clock
  uBase.io.reset := reset
  uBase.io.write_enable := we
  uBase.io.byte_enable := be
  uBase.io.addra := waddr
  uBase.io.dina := wdata

  uBase.io.read_enable0 := re0
  uBase.io.addrb0 := raddr0
  rdata0 := uBase.io.doutb0

  uBase.io.read_enable1 := re1
  uBase.io.addrb1 := raddr1
  rdata1 := uBase.io.doutb1

  uBase.io.id := ID.U(32.W)
}

class DPIUltraRAM1R1RWBase(DWIDTH: Int = 64, AWIDTH: Int = 12) extends
  BlackBox(Map("DWIDTH" -> DWIDTH, "AWIDTH" -> AWIDTH))
  with HasBlackBoxResource {

  val io = IO(new Bundle {
    val core_clk = Input(Clock())
    val reset = Input(Reset())

    val enable0  = Input(Bool ())
    val write_enable0 = Input(Bool ())
    val byte_enable0 = Input(UInt((DWIDTH/8).W))
    val din0 = Input(UInt(DWIDTH.W))
    val addr0 = Input(UInt(AWIDTH.W))
    val dout0 = Output(UInt(DWIDTH.W))

    val enable1  = Input(Bool ())
    val addr1 = Input(UInt(AWIDTH.W))
    val dout1 = Output(UInt(DWIDTH.W))

    val id = Input(UInt(32.W))
  })
  addResource("/verilog/DPIUltraRAM1R1RWBase.sv")
  addResource("/verilog/UltraRAM1R1RWBase.sv")
  require(DWIDTH <= 72, "In URAM, data width should be equal or less than 72bits")
  require(AWIDTH <= 12, "In URAM, address width should be equal or less than 12bits")
}

class UltraRAM1R1RW(depth: Int, dataWidth: Int, ID: Int) extends Module {
  val log2Depth = log2Ceil(depth)
  val latency: Int = 2

  val en0: Bool = IO(Input(Bool()))
  val we0: Bool = IO(Input(Bool()))
  val be0: UInt = IO(Input(UInt((dataWidth/8).W)))
  val wdata0: UInt = IO(Input(UInt(dataWidth.W)))
  val addr0: UInt = IO(Input(UInt(log2Depth.W)))
  val rdata0: UInt = IO(Output(UInt(dataWidth.W)))

  val en1: Bool = IO(Input(Bool()))
  val addr1: UInt = IO(Input(UInt(log2Depth.W)))
  val rdata1: UInt = IO(Output(UInt(dataWidth.W)))

  val uBase = Module(new DPIUltraRAM1R1RWBase(dataWidth, log2Depth))
  uBase.io.core_clk := clock
  uBase.io.reset := reset
  
  uBase.io.enable0 := en0
  uBase.io.write_enable0 := we0
  uBase.io.byte_enable0 := be0
  uBase.io.din0 := wdata0
  uBase.io.addr0 := addr0
  rdata0 := uBase.io.dout0

  uBase.io.enable1 := en1
  uBase.io.addr1 := addr1
  rdata1 := uBase.io.dout1

  uBase.io.id := ID.U(32.W)
}

class DPIUltraRAM1RWBase(DWIDTH: Int = 64, AWIDTH: Int = 12, ASIC: Boolean = false) extends
  BlackBox(Map("DWIDTH" -> DWIDTH, "AWIDTH" -> AWIDTH, "ASIC" -> (if (ASIC) 1 else 0)))
  with HasBlackBoxResource {

  val io = IO(new Bundle {
    val core_clk = Input(Clock())
    val reset = Input(Reset())

    val enable0  = Input(Bool ())
    val write_enable0 = Input(Bool ())
    val byte_enable0 = Input(UInt((DWIDTH/8).W))
    val din0 = Input(UInt(DWIDTH.W))
    val addr0 = Input(UInt(AWIDTH.W))
    val dout0 = Output(UInt(DWIDTH.W))

    val id = Input(UInt(32.W))
  })
  addResource("/verilog/DPIUltraRAM1RWBase.sv")
  // addResource("/verilog/UltraRAM1RWBase.sv")
  require(DWIDTH <= 72, "In URAM, data width should be equal or less than 72bits")
  require(AWIDTH <= 12, "In URAM, address width should be equal or less than 12bits")
}

class UltraRAM1RW(depth: Int, dataWidth: Int, ID: Int, ASIC: Boolean = false) extends Module {
  val log2Depth = log2Ceil(depth)
  val latency: Int = 2

  val en0: Bool = IO(Input(Bool()))
  val we0: Bool = IO(Input(Bool()))
  val be0: UInt = IO(Input(UInt((dataWidth/8).W)))
  val wdata0: UInt = IO(Input(UInt(dataWidth.W)))
  val addr0: UInt = IO(Input(UInt(log2Depth.W)))
  val rdata0: UInt = IO(Output(UInt(dataWidth.W)))

  val uBase = Module(new DPIUltraRAM1RWBase(dataWidth, log2Depth, ASIC))
  uBase.io.core_clk := clock
  uBase.io.reset := reset
  
  uBase.io.enable0 := en0
  uBase.io.write_enable0 := we0
  uBase.io.byte_enable0 := be0
  uBase.io.din0 := wdata0
  uBase.io.addr0 := addr0
  rdata0 := uBase.io.dout0

  uBase.io.id := ID.U(32.W)
}