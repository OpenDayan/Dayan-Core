package rvtng.fpmath.vec

import chisel3._
import chisel3.util._

object VecIntegerLaneOp {
  val VvRol = 0.U(4.W)
  val VvSll = 1.U(4.W)
  val VvSra = 2.U(4.W)
  val VvSrl = 3.U(4.W)
  val VvAdd = 4.U(4.W)
  val VvSub = 5.U(4.W)
  val VvBitwise = 6.U(4.W)
  val VSll = 7.U(4.W)
  val VSra = 8.U(4.W)
  val VSrl = 9.U(4.W)
}

/** Combinational 32-bit integer lane. The four-bit immediate is also the
  * truth table for VvBitwise, indexed by Cat(aBit, bBit).
  */
class VecIntegerLane extends Module {
  val op = IO(Input(UInt(4.W)))
  val imm = IO(Input(UInt(5.W)))
  val a = IO(Input(UInt(32.W)))
  val b = IO(Input(UInt(32.W)))
  val result = IO(Output(UInt(32.W)))

  private val vvShiftAmount = b(4, 0)
  private val bitwiseBits = VecInit.tabulate(32) { bit =>
    MuxLookup(Cat(a(bit), b(bit)), false.B)(Seq(
      0.U -> imm(0),
      1.U -> imm(1),
      2.U -> imm(2),
      3.U -> imm(3)
    ))
  }

  result := MuxLookup(op, 0.U)(Seq(
    VecIntegerLaneOp.VvRol -> a.rotateLeft(vvShiftAmount),
    VecIntegerLaneOp.VvSll -> (a << vvShiftAmount),
    VecIntegerLaneOp.VvSra -> (a.asSInt >> vvShiftAmount).asUInt,
    VecIntegerLaneOp.VvSrl -> (a >> vvShiftAmount),
    VecIntegerLaneOp.VvAdd -> (a + b),
    VecIntegerLaneOp.VvSub -> (a - b),
    VecIntegerLaneOp.VvBitwise -> bitwiseBits.asUInt,
    VecIntegerLaneOp.VSll -> (a << imm),
    VecIntegerLaneOp.VSra -> (a.asSInt >> imm).asUInt,
    VecIntegerLaneOp.VSrl -> (a >> imm)
  ))
}
