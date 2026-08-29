package yunsuan.fpu

import chisel3._

/** Public adapter around YunSuan's package-private F32/F16 shared adder. */
class RVTNGF16F32Adder extends Module {
  val io = IO(new Bundle {
    val fire = Input(Bool())
    val a = Input(UInt(32.W))
    val b = Input(UInt(32.W))
    val isFP32 = Input(Bool())
    val sub = Input(Bool())
    val roundingMode = Input(UInt(3.W))
    val result = Output(UInt(32.W))
    val exceptionFlags = Output(UInt(5.W))
  })

  private val core = Module(
    new FloatAdderF32F16MixedPipeline(
      is_print = false,
      hasMinMaxCompare = false
    )
  )
  core.io.fire := io.fire
  core.io.fp_a := io.a
  core.io.fp_b := io.b
  core.io.is_sub := io.sub
  core.io.round_mode := io.roundingMode
  core.io.fp_format := io.isFP32
  core.io.op_code := 0.U
  core.io.fp_aIsFpCanonicalNAN := false.B
  core.io.fp_bIsFpCanonicalNAN := false.B

  io.result := core.io.fp_c
  io.exceptionFlags := core.io.fflags
}
