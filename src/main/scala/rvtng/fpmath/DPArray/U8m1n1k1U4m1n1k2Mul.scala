package rvtng.fpmath.DPArray

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.fpmath.U8U4FusedMxNyKzMul
import rvtng.utils.UnsignedMulBase

class U8m1n1k1U4m1n1k2Mul(tM: Int, tN: Int, tK: Int) extends Module with U8U4FusedMxNyKzMul{
  require(tM == 1)
  require(tN == 1)
  require(tK == 2)
  val latency = 2
  val a_u4 = IO(Input(Vec(1, Vec(2, UInt(4.W)))))
  val b_u4 = IO(Input(Vec(1, Vec(2, UInt(4.W)))))
  val a_u8 = IO(Input(Vec(1, UInt(8.W))))
  val b_u8 = IO(Input(Vec(1, UInt(8.W))))
  val valid = IO(Input(Bool()))
  val u8 = IO(Input(Bool()))
  val u4_out = IO(Output(Vec(1, Vec(1, Vec(2, UInt(8.W)))))) // m1n1k2-U8
  val u8_out = IO(Output(Vec(1, Vec(1, UInt(16.W)))))        // m1n1-U16

  // Mul0
  val mul_core_al_bl = Module(new UnsignedMulBase(4, 4)).io

  // Mul1
  val mul_core_ah_bh = Module(new UnsignedMulBase(4, 4)).io

  // Mul2
  val mul_core_ah_bl = Module(new UnsignedMulBase(4, 4)).io

  // Mul3
  val mul_core_al_bh = Module(new UnsignedMulBase(4, 4)).io

  // Stage-1 Register: 16bits + 2bits control == 18bits
  val s1_valid = RegNext(valid)
  val s1_u8 = RegEnable(u8, valid)
  val s1_al = RegEnable(Mux(u8, a_u8(0)(3, 0), a_u4(0)(0)), valid)
  val s1_ah = RegEnable(Mux(u8, a_u8(0)(7, 4), a_u4(0)(1)), valid)
  val s1_bl = RegEnable(Mux(u8, b_u8(0)(3, 0), b_u4(0)(0)), valid)
  val s1_bh = RegEnable(Mux(u8, b_u8(0)(7, 4), b_u4(0)(1)), valid)

  mul_core_ah_bh.a := s1_ah
  mul_core_ah_bh.b := s1_bh

  mul_core_ah_bl.a := s1_ah
  mul_core_ah_bl.b := s1_bl

  mul_core_al_bh.a := s1_al
  mul_core_al_bh.b := s1_bh

  mul_core_al_bl.a := s1_al
  mul_core_al_bl.b := s1_bl

  // Result Generation
  val s1_hilo = Cat(mul_core_ah_bh.c, mul_core_al_bl.c) // U4 Output
  val s1_mid = Cat(mul_core_ah_bl.c +& mul_core_al_bh.c, 0.U(4.W))

  // Stage-2 Generate Output: 16bits
  val s2_outraw = RegEnable(s1_hilo + Mux(s1_u8, s1_mid, 0.U), s1_valid)

  // Output selection
  u4_out(0)(0)(0) := s2_outraw(7, 0)
  u4_out(0)(0)(1) := s2_outraw(15, 8)
  u8_out(0)(0) := s2_outraw

}

object U8m1n1k1U4m1n1k2Mul extends App {
  ChiselStage.emitSystemVerilog(
    new U8m1n1k1U4m1n1k2Mul(1, 1, 2),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/U8m1n1k1U4m1n1k2Mul"
    )
  )
}
