package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.sfu.{SFUConfig, SpecialFunctionUnit}

/* Pipelined latency
* OP List:
*  0 - Log2
*  1 - Exp2
*  2 - Sin
*  3 - Cos
*  4 - RSqrt
*  5 - RCP
*  6 - Tanh
*  7 - Sqrt
*/

class SFUUnit extends Module with UnaryOpUnit {
    val latency: Int = SFUConfig.totalLatency(singleCycle = false)
    // PipeCtrlIn
    val stall = IO(Input(Bool()))
    // Input
    val inValid = IO(Input(Bool()))
    val inOp = IO(Input(UInt(3.W)))
    val a = IO(Input(UInt(32.W)))
    // Output
    val outValid = IO(Output(Bool()))
    val c = IO(Output(UInt(32.W)))

    // 有效信号及控制信号处理（移位寄存器）
    private val ctrl = Seq.tabulate(latency + 1)(idx => Wire(Valid(UInt(3.W))))
    ctrl(0).valid := inValid
    ctrl(0).bits := inOp
    for(i <- 1 until (latency + 1)) {
        val r = RegInit(0.U.asTypeOf(Valid(UInt(3.W))))
        when(!stall) {
            r := ctrl(i-1)
        }
        ctrl(i) := r
    }
    private val oCtrl = ctrl(latency)
    outValid := oCtrl.valid

    private val m = Module(new SpecialFunctionUnit)
    require(m.PIPELINE_DEPTH == latency)
    private val mio = m.io // Module IO == mio. This one plays with bytes, not bass
    
    mio.opcode   := inOp
    mio.input    := a
    mio.valid_in := inValid
    mio.task_id  := 0.U // No task ID, since we use in-order execution model
    c := mio.output
    // outValid := mio.valid_out
    chisel3.assert(outValid === mio.valid_out, "Output valid signal mismatch between control logic and SFU module")
}

object UnarySFUArray extends App {
  ChiselStage.emitSystemVerilog(
    new VecUnaryArray(UnaryArrayParams(
        latency = SFUConfig.totalLatency(singleCycle = false),
        log2N = 5,
        dataWidth = 32,
        opWidth = 3
    ),
    () => new SFUUnit,
    "UnarySFUArray"
    ),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/UnarySFUArray"
    )
  )
}
