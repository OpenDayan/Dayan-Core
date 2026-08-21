package rvtng.fpmath.vec

import chisel3._

/** Synthesis top for the shared FP16/FP32 add/subtract and multiply lanes. */
class OperatorTestHarness extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val roundingMode = Input(UInt(3.W))

    val addSubA = Input(UInt(32.W))
    val addSubB = Input(UInt(32.W))
    val addSubIsFP32 = Input(Bool())
    val subtract = Input(Bool())
    val addSubOutValid = Output(Bool())
    val addSubResult = Output(UInt(32.W))
    val addSubExceptionFlags = Output(UInt(5.W))

    val multiplyA = Input(UInt(32.W))
    val multiplyB = Input(UInt(32.W))
    val multiplyMode = Input(UInt(2.W))
    val multiplyOutValid = Output(Bool())
    val multiplyResult = Output(UInt(32.W))
    val multiplyExceptionFlags = Output(UInt(5.W))
  })

  private val addSub = Module(new PipelinedF16F32AddSubUnit)
  addSub.inValid := io.inValid
  addSub.isFP32 := io.addSubIsFP32
  addSub.sub := io.subtract
  addSub.roundingMode := io.roundingMode
  addSub.a := io.addSubA
  addSub.b := io.addSubB
  io.addSubOutValid := addSub.outValid
  io.addSubResult := addSub.result
  io.addSubExceptionFlags := addSub.exceptionFlags

  private val multiply = Module(new PipelinedF16F32MulUnit)
  multiply.inValid := io.inValid
  multiply.mode := io.multiplyMode
  multiply.roundingMode := io.roundingMode
  multiply.a := io.multiplyA
  multiply.b := io.multiplyB
  io.multiplyOutValid := multiply.outValid
  io.multiplyResult := multiply.result
  io.multiplyExceptionFlags := multiply.exceptionFlags
}
