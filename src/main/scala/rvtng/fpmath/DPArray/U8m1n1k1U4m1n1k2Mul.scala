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

  val al = a_u8(0)(3, 0)
  val ah = a_u8(0)(7, 4)

  val bl = b_u8(0)(3, 0)
  val bh = b_u8(0)(7, 4)

  // Mul0
  val mul_core_al_bl = Module(new UnsignedMulBase(4, 4)).io

  // Mul1
  val mul_core_ah_bh = Module(new UnsignedMulBase(4, 4)).io

  // Mul2
  val mul_core_ah_bl = Module(new UnsignedMulBase(4, 4)).io

  // Mul3
  val mul_core_al_bh = Module(new UnsignedMulBase(4, 4)).io

  mul_core_al_bl.a := Mux(u8, al, a_u4(0)(0))
  mul_core_al_bl.b := Mux(u8, bl, b_u4(0)(0))

  mul_core_ah_bh.a := Mux(u8, ah, a_u4(0)(1))
  mul_core_ah_bh.b := Mux(u8, bh, b_u4(0)(1))

  mul_core_ah_bl.a := ah
  mul_core_ah_bl.b := bl
  mul_core_al_bh.a := al
  mul_core_al_bh.b := bh

  // Stage-1
  val s1_valid = RegNext(valid)
  val s1_u8 = RegEnable(u8, valid)
  val s1_al_bl = RegEnable(mul_core_al_bl.c, valid)
  val s1_mid   = RegEnable(mul_core_ah_bl.c +& mul_core_al_bh.c, valid)
  val s1_ah_bh = RegEnable(mul_core_ah_bh.c, valid)

  // Stage-2 U4
  u4_out(0)(0)(0) := RegEnable(s1_al_bl, s1_valid & !s1_u8)
  u4_out(0)(0)(1) := RegEnable(s1_ah_bh, s1_valid & !s1_u8)

  // Stage-2 U8
  u8_out(0)(0) := RegEnable(Cat(s1_ah_bh, s1_al_bl).asUInt + Cat(s1_mid, 0.U(4.W)).asUInt, s1_valid & s1_u8)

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
