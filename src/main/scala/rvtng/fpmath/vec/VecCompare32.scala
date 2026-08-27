package rvtng.fpmath.vec

import chisel3._

/** Ordered integer/IEEE-754 comparison used by vector min/max and compare
  * wrappers. NaNs are unordered and the two zero encodings compare equal.
  */
class VecCompare32 extends Module {
  val a = IO(Input(UInt(32.W)))
  val b = IO(Input(UInt(32.W)))
  val isFloat = IO(Input(Bool()))
  val isUnsigned = IO(Input(Bool()))
  val less = IO(Output(Bool()))
  val equal = IO(Output(Bool()))
  val greater = IO(Output(Bool()))

  private val signMask = "h80000000".U(32.W)
  private val aKey = Mux(isUnsigned, a, Mux(isFloat && a(31), ~a, a ^ signMask))
  private val bKey = Mux(isUnsigned, b, Mux(isFloat && b(31), ~b, b ^ signMask))
  private val aIsNaN = a(30, 23).andR && a(22, 0).orR
  private val bIsNaN = b(30, 23).andR && b(22, 0).orR
  private val ordered = !isFloat || (!aIsNaN && !bIsNaN)
  private val bothZeros = isFloat && !a(30, 0).orR && !b(30, 0).orR

  equal := ordered && ((a === b) || bothZeros)
  less := ordered && !bothZeros && (aKey < bKey)
  greater := ordered && !less && !equal
}
