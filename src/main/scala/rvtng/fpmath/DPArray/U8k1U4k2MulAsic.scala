package rvtng.fpmath.DPArray

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.fpmath.U8U4FusedMxNyKzMul
import rvtng.utils.UnsignedMulBase

class U8k1U4k2MulAsic(tM: Int, tN: Int, tK: Int) extends Module with U8U4FusedMxNyKzMul{
  require(tK == 2)
  val latency = 2
  val a_u4 = IO(Input(Vec(tM, Vec(2, UInt(4.W)))))
  val b_u4 = IO(Input(Vec(tN, Vec(2, UInt(4.W)))))
  val a_u8 = IO(Input(Vec(tM, UInt(8.W))))
  val b_u8 = IO(Input(Vec(tN, UInt(8.W))))
  val valid = IO(Input(Bool()))
  val u8 = IO(Input(Bool()))
  val u4_out = IO(Output(Vec(tM, Vec(tN, Vec(2, UInt(8.W))))))
  val u8_out = IO(Output(Vec(tM, Vec(tN, UInt(16.W)))))

  def mul_one(al: UInt, bl: UInt, ah: UInt, bh: UInt, u8: Bool): UInt = {
    val mul_core_al_bl = Module(new UnsignedMulBase(4, 4)).io
    val mul_core_ah_bh = Module(new UnsignedMulBase(4, 4)).io
    val mul_core_ah_bl = Module(new UnsignedMulBase(4, 4)).io
    val mul_core_al_bh = Module(new UnsignedMulBase(4, 4)).io
    mul_core_ah_bh.a := ah
    mul_core_ah_bh.b := bh

    mul_core_ah_bl.a := ah
    mul_core_ah_bl.b := bl

    mul_core_al_bh.a := al
    mul_core_al_bh.b := bh

    mul_core_al_bl.a := al
    mul_core_al_bl.b := bl

    // Result Generation
    val hilo = Cat(mul_core_ah_bh.c, mul_core_al_bl.c) // U4 Output
    val mid = Cat(mul_core_ah_bl.c +& mul_core_al_bh.c, 0.U(4.W))

    hilo + Mux(u8, mid, 0.U)
  }

  // Stage-1 Register: 16bits + 2bits control == 18bits
  val s1_valid = RegNext(valid)
  val s1_u8 = RegEnable(u8, valid)
  val s1_al = RegEnable(VecInit.tabulate(tM)(idx => Mux(u8, a_u8(idx)(3, 0), a_u4(idx)(0))), valid)
  val s1_ah = RegEnable(VecInit.tabulate(tM)(idx => Mux(u8, a_u8(idx)(7, 4), a_u4(idx)(1))), valid)
  val s1_bl = RegEnable(VecInit.tabulate(tM)(idx => Mux(u8, b_u8(idx)(3, 0), b_u4(idx)(0))), valid)
  val s1_bh = RegEnable(VecInit.tabulate(tM)(idx => Mux(u8, b_u8(idx)(7, 4), b_u4(idx)(1))), valid)

  // Stage-2 Generate Output: 16bits
  val s2_outraw = RegEnable(
    VecInit.tabulate(tM)(idx_m => VecInit.tabulate(tN)(idx_n =>
      mul_one(s1_al(idx_m), s1_bl(idx_n), s1_ah(idx_m), s1_bh(idx_n), s1_u8)
    )), s1_valid)

  // Output selection
  for(m <- 0 until tM) {
    for(n <- 0 until tN) {
      u4_out(m)(n)(0) := s2_outraw(m)(n)(7, 0)
      u4_out(m)(n)(1) := s2_outraw(m)(n)(15, 8)
      u8_out(m)(n)    := s2_outraw(m)(n)(15, 0)
    }
  }
}

object U8k1U4k2MulAsic extends App {
  ChiselStage.emitSystemVerilog(
    new U8k1U4k2MulAsic(2, 2, 2),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/U8k1U4k2MulAsic"
    )
  )
}
