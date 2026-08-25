package rvtng.utils

import chisel3._
import chisel3.util.HasBlackBoxInline
import chisel3.util.experimental.BoringUtils

import scala.collection.mutable

class STD_CLKGT extends BlackBox with HasBlackBoxInline {
  val io = IO(new Bundle {
    val TE = Input(Bool())
    val E  = Input(Bool())
    val CK = Input(Clock())
    val Q  = Output(Clock())
  })

  val sverilog =
    """
      |module STD_CLKGT (
      |  input  wire TE,
      |  input  wire E,
      |  input  wire CK,
      |  output wire Q
      |);
      |`ifdef SYNTHESIS
      |  assign Q = CK;
      |`elsif BYPASS_CLOCKGATE
      |  assign Q = CK;
      |`else
      |  reg EN;
      |  always_latch begin
      |    if(!CK) EN = TE | E;
      |  end
      |  assign Q = CK & EN;
      |`endif
      |
      |endmodule
      |
      |""".stripMargin
  setInline("STD_CLKGT.sv", sverilog)
}

class ClockGateTeBundle extends Bundle {
  val cgen = Input(Bool())
}

object ClockGate {
  private val teQueue = new mutable.Queue[ClockGateTeBundle]
  def apply(TE: Bool, E: Bool, CK: Clock) : Clock = {
    val clock_gate = Module(new STD_CLKGT).io
    clock_gate.TE := TE
    clock_gate.E  := E
    clock_gate.CK := CK
    clock_gate.Q
  }

  def genTeSink: ClockGateTeBundle = {
    val te = Wire(new ClockGateTeBundle)
    te := 0.U.asTypeOf(te)
    dontTouch(te)
    teQueue.enqueue(te) 
    te
  }

  def genTeSrc: ClockGateTeBundle = {
    val res = Wire(new ClockGateTeBundle)
    teQueue.toSeq.foreach(bd => {
      BoringUtils.bore(bd) := res
    })
    teQueue.clear()
    res
  }
}
