package rvtng.fpmath.vec

import chisel3._

object VecFPAddSubGroup {
  val latency = FPAddSubUnit.latency
}

class VecFPAddSubGroup(log2N: Int) extends Module {
  private val laneCount = 1 << log2N
  val latency: Int = VecFPAddSubGroup.latency

  val io = IO(new Bundle {
    val stall = Input(Bool())
    val reduce = Input(Bool())
    val inValid = Input(Bool())
    val inOp = Input(UInt(5.W))
    val a = Input(Vec(laneCount, UInt(32.W)))
    val b = Input(Vec(laneCount, UInt(32.W)))
    val outValid = Output(Bool())
    val c = Output(Vec(laneCount, UInt(32.W)))
  })

  private val core = Module(new VecElemReduceArray(
    ElemReduceArrayParams(
      latency = latency,
      log2N = log2N,
      dataWidth = 32,
      opWidth = 5
    ),
    () => new FPAddSubUnit,
    "VecElemReduceFPAddSubArray"
  )).io

  core.stall := io.stall
  core.reduce := io.reduce
  core.inValid := io.inValid
  core.inOp := io.inOp
  core.a := io.a
  core.b := io.b
  io.outValid := core.outValid
  io.c := core.c
}

class VecMulGroup(log2N: Int) extends Module {
  private val laneCount = 1 << log2N
  val latency: Int = PipelinedMulUnit.latency

  val io = IO(new Bundle {
    val stall = Input(Bool())
    val inValid = Input(Bool())
    val inOp = Input(UInt(5.W))
    val a = Input(Vec(laneCount, UInt(32.W)))
    val b = Input(Vec(laneCount, UInt(32.W)))
    val outValid = Output(Bool())
    val c = Output(Vec(laneCount, UInt(32.W)))
  })

  private val core = Module(new VecElemReduceArray(
    ElemReduceArrayParams(
      latency = latency,
      log2N = log2N,
      dataWidth = 32,
      opWidth = 5,
      fixedMode = 1
    ),
    () => new MulUnit,
    "VecElemMulArray"
  )).io

  core.stall := io.stall
  core.reduce := false.B
  core.inValid := io.inValid
  core.inOp := io.inOp
  core.a := io.a
  core.b := io.b
  io.outValid := core.outValid
  io.c := core.c
}
