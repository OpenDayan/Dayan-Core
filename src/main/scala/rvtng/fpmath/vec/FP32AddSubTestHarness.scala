package rvtng.fpmath.vec

import chisel3._
import chisel3.util._
import hardfloat._

/** The original three-stage HardFloat-based FP32 add/subtract lane.
  *
  * This module is kept separate from the production PipelinedF32AddSubUnit so both
  * implementations can be synthesized under the same comparison harness.
  */
class HardFloatFP32AddSubUnit extends Module with BinaryOpUnit {
  val latency: Int = 3
  val inValid = IO(Input(Bool()))
  val inOp = IO(Input(UInt(5.W)))
  val a = IO(Input(UInt(32.W)))
  val b = IO(Input(UInt(32.W)))
  val outValid = IO(Output(Bool()))
  val c = IO(Output(UInt(32.W)))

  private val ctrl = Seq.tabulate(latency + 1) { _ =>
    Wire(Valid(UInt(5.W)))
  }
  ctrl.head.valid := inValid
  ctrl.head.bits := inOp
  for (stage <- 1 to latency) {
    val reg = RegInit(0.U.asTypeOf(Valid(UInt(5.W))))
    reg := ctrl(stage - 1)
    ctrl(stage) := reg
  }
  outValid := ctrl(latency).valid

  private val s1A = RegNext(rawFloatFromFN(8, 24, a))
  private val s1B = RegNext(rawFloatFromFN(8, 24, b))

  private val adder = Module(new AddRawFN(8, 24)).io
  adder.subOp := ctrl(1).bits(0)
  adder.a := s1A
  adder.b := s1B
  adder.roundingMode := ctrl(1).bits(4, 2)

  private val s2RawOut = RegNext(adder.rawOut)
  private val s2InvalidExc = RegNext(adder.invalidExc)

  private val rounder = Module(new RoundRawFNToRecFN(8, 24, 0)).io
  rounder.invalidExc := s2InvalidExc
  rounder.infiniteExc := false.B
  rounder.in := s2RawOut
  rounder.roundingMode := ctrl(2).bits(4, 2)
  rounder.detectTininess := false.B

  private val s3Rounded = RegNext(rounder.out)
  c := fNFromRecFN(8, 24, s3Rounded)
}

/** Side-by-side synthesis harness for the HardFloat and YunSuan-style FP32
  * implementations. Both lanes receive identical traffic and expose
  * separate outputs so no implementation can be removed as unused logic.
  */
class FP32AddSubTestHarness extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val inOp = Input(UInt(5.W))
    val a = Input(UInt(32.W))
    val b = Input(UInt(32.W))

    val customOutValid = Output(Bool())
    val customResult = Output(UInt(32.W))
    val yunSuanOutValid = Output(Bool())
    val yunSuanResult = Output(UInt(32.W))
  })

  private val customF32 = Module(new HardFloatFP32AddSubUnit)
  private val yunSuanF32 = Module(new PipelinedF32AddSubUnit)

  Seq(customF32, yunSuanF32).foreach { lane =>
    lane.inValid := io.inValid
    lane.inOp := io.inOp
    lane.a := io.a
    lane.b := io.b
  }

  io.customOutValid := customF32.outValid
  io.customResult := customF32.c
  io.yunSuanOutValid := yunSuanF32.outValid
  io.yunSuanResult := yunSuanF32.c
}
