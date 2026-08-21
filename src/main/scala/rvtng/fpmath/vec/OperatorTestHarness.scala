package rvtng.fpmath.vec

import chisel3._
import chisel3.util.Cat

/** Synthesis top containing only the production FP32 add/sub and multiplier. */
class OperatorTestHarness extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val roundingMode = Input(UInt(3.W))

    val addSubA = Input(UInt(32.W))
    val addSubB = Input(UInt(32.W))
    val subtract = Input(Bool())
    val addSubOutValid = Output(Bool())
    val addSubResult = Output(UInt(32.W))

    val multiplyA = Input(UInt(32.W))
    val multiplyB = Input(UInt(32.W))
    val multiplyMode = Input(UInt(2.W))
    val multiplyOutValid = Output(Bool())
    val multiplyResult = Output(UInt(32.W))
  })

  private val addSub = Module(new PipelinedF32AddSubUnit)
  addSub.inValid := io.inValid
  addSub.inOp := Cat(io.roundingMode, 0.U(1.W), io.subtract)
  addSub.a := io.addSubA
  addSub.b := io.addSubB
  io.addSubOutValid := addSub.outValid
  io.addSubResult := addSub.c

  private val multiply = Module(new PipelinedF32MulUnit)
  multiply.inValid := io.inValid
  multiply.mode := io.multiplyMode
  multiply.rm := io.roundingMode
  multiply.a := io.multiplyA
  multiply.b := io.multiplyB
  io.multiplyOutValid := multiply.outValid
  io.multiplyResult := multiply.result
}
