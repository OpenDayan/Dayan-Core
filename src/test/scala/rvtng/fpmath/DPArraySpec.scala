package rvtng.fpmath

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.fpmath.DPArray.{DPArray, DPUnit}

class DPArrayValidHarness extends Module {
  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val unitValid = Output(Bool())
    val arrayValid = Output(Bool())
  })
  val unit = Module(new DPUnit(fracWidth = 32))
  unit.io.s0_valid := io.inValid
  unit.io.s0_mode_tf32 := true.B
  unit.io.s0_mode_fp14 := false.B
  unit.io.s0_mode_4bit := false.B
  unit.io.s0_mode_a_is_fp4 := false.B
  unit.io.s0_mode_b_is_fp4 := false.B
  unit.io.s0_mode_a_is_s4 := false.B
  unit.io.s0_mode_b_is_s4 := false.B
  unit.io.s0_acc_idx := 0.U
  unit.io.s0_acc_clear := true.B
  for (lane <- 0 until 16) {
    unit.io.s0_a(lane) := 0.U
    unit.io.s0_b(lane) := 0.U
    for (k <- 0 until 9) {
      unit.io.s1_mul_a(lane)(k) := 0.U
      unit.io.s1_mul_b(lane)(k) := 0.U
    }
  }
  for (p <- 0 until 8) {
    unit.io.s0_u4_scale_a(p) := 0.S
    unit.io.s0_u4_scale_b(p) := 0.S
  }
  unit.io.s4_u8_scale_a := 0.S
  unit.io.s4_u8_scale_b := 0.S
  io.unitValid := unit.io.s7_valid

  val array = Module(new DPArray(rows = 1, cols = 1, fracWidth = 32))
  array.io.in_valid := io.inValid
  array.io.in_mode_tf32 := true.B
  array.io.in_mode_fp14 := false.B
  array.io.in_mode_4bit := false.B
  array.io.in_mode_a_is_fp4 := false.B
  array.io.in_mode_b_is_fp4 := false.B
  array.io.in_mode_a_is_s4 := false.B
  array.io.in_mode_b_is_s4 := false.B
  array.io.in_acc_idx := 0.U
  array.io.in_acc_clear := true.B
  array.io.in_a := 0.U.asTypeOf(array.io.in_a)
  array.io.in_b := 0.U.asTypeOf(array.io.in_b)
  array.io.in_u4_scale_a := 0.U.asTypeOf(array.io.in_u4_scale_a)
  array.io.in_u4_scale_b := 0.U.asTypeOf(array.io.in_u4_scale_b)
  array.io.in_u8_scale_a := 0.U.asTypeOf(array.io.in_u8_scale_a)
  array.io.in_u8_scale_b := 0.U.asTypeOf(array.io.in_u8_scale_b)
  io.arrayValid := array.io.out_valid(0)(0)
}

class DPArraySpec extends AnyFlatSpec with rvtng.ParallelChiselSim {
  behavior of "DPArray"

  private lazy val compiled = compileCached(
    cacheKey = "fpmath-dparray-valid",
    module = new DPArrayValidHarness)

  it should "propagate valid through both DPUnit and DPArray" in {
    compiled.run("valid") { dut =>
      dut.io.inValid.poke(false.B)
      dut.clock.step()
      dut.io.inValid.poke(true.B)
      dut.clock.step()
      dut.io.inValid.poke(false.B)

      var sawUnitValid = false
      var sawArrayValid = false
      for (_ <- 0 until 16) {
        sawUnitValid ||= dut.io.unitValid.peek().litToBoolean
        sawArrayValid ||= dut.io.arrayValid.peek().litToBoolean
        dut.clock.step()
      }
      assert(sawUnitValid, "DPUnit outValid did not rise within 16 cycles")
      assert(sawArrayValid, "DPArray out_valid did not rise within 16 cycles")
    }
  }
}
