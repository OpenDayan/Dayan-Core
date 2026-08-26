package rvtng.fpmath.signedFP

import chisel3._
import chisel3.util._
import hardfloat._
import hardfloat.consts._
import xs.utils.queue.FastQueue

case class SignedFPAddConfig(
  inExpWidth: Int = 9,
  inSigWidth: Int = 25,
  outExpWidth: Int = 8,
  outSigWidth: Int = 24,
  lanes: Int = 1
) {
  require(inExpWidth > 0)
  require(inSigWidth >= 3)
  require(outExpWidth > 0)
  require(outSigWidth >= 3)
  require(lanes > 0)
}

class SignedFPAddOperands(c: SignedFPAddConfig) extends Bundle {
  val a = Vec(c.lanes, new SignedFP(c.inExpWidth, c.inSigWidth))
  val b = Vec(c.lanes, new SignedFP(c.inExpWidth, c.inSigWidth))
}

/** Three-stage, fully-pipelined SignedFP adder.
  *
  * Stage 1 normalizes the signed fixed-point significands into HardFloat raw
  * operands. Stage 2 uses HardFloat's close/far dual-path adder. Stage 3 rounds
  * once to the requested IEEE format. All stages are elastic and preserve one
  * result per cycle after the pipeline fills.
  */
class PipelinedSignedFPAdder(c: SignedFPAddConfig) extends Module {
  private val internalSigWidth = math.max(c.inSigWidth - 1, c.outSigWidth)
  private val outputWidth = c.outExpWidth + c.outSigWidth

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SignedFPAddOperands(c)))
    val out = Decoupled(Vec(c.lanes, UInt(outputWidth.W)))
  })

  class RawOperands extends Bundle {
    val a = Vec(c.lanes, new RawFloat(c.outExpWidth, internalSigWidth))
    val b = Vec(c.lanes, new RawFloat(c.outExpWidth, internalSigWidth))
  }

  class RawSums extends Bundle {
    val invalid = Vec(c.lanes, Bool())
    val value = Vec(c.lanes, new RawFloat(c.outExpWidth, internalSigWidth + 2))
  }

  private def toRawFloat(in: SignedFP): RawFloat = {
    val raw = Wire(new RawFloat(c.outExpWidth, internalSigWidth))
    val sign = in.frac < 0.S
    val negMagnitude = ((~in.frac.asUInt) + 1.U)(c.inSigWidth - 1, 0)
    val magnitude = Mux(sign, negMagnitude, in.frac.asUInt)
    val isZero = magnitude === 0.U
    val leadingZeros = PriorityEncoder(Reverse(magnitude))
    val leadingPosition = (c.inSigWidth - 1).U - leadingZeros

    val exponentMathWidth = math.max(c.inExpWidth, c.outExpWidth + 2) + 2
    val unbiasedExponent =
      in.exp.pad(exponentMathWidth) +
        leadingPosition.zext.pad(exponentMathWidth) -
        (c.inSigWidth - 1).S(exponentMathWidth.W)
    val rawExponent = unbiasedExponent +
      (BigInt(1) << c.outExpWidth).S(exponentMathWidth.W)

    val normalized = (magnitude << leadingZeros)(c.inSigWidth - 1, 0)
    val normalizedSig = if (internalSigWidth <= c.inSigWidth) {
      normalized(c.inSigWidth - 1, c.inSigWidth - internalSigWidth)
    } else {
      Cat(normalized, 0.U((internalSigWidth - c.inSigWidth).W))
    }

    raw.isNaN := false.B
    raw.isInf := false.B
    raw.isZero := isZero
    raw.sign := sign
    raw.sExp := Mux(isZero, 0.S, rawExponent)
    raw.sig := Mux(isZero, 0.U, Cat(0.U(1.W), normalizedSig))
    raw
  }

  // FastQueue keeps a registered driver at every stage output while retaining
  // one input per cycle in steady state.
  val operandStage = Module(new FastQueue(new RawOperands, 2)).io
  operandStage.enq.valid := io.in.valid
  io.in.ready := operandStage.enq.ready
  for (lane <- 0 until c.lanes) {
    operandStage.enq.bits.a(lane) := toRawFloat(io.in.bits.a(lane))
    operandStage.enq.bits.b(lane) := toRawFloat(io.in.bits.b(lane))
  }

  val addStage = Module(new FastQueue(new RawSums, 2)).io
  addStage.enq.valid := operandStage.deq.valid
  operandStage.deq.ready := addStage.enq.ready
  for (lane <- 0 until c.lanes) {
    val adder = Module(new AddRawFN(c.outExpWidth, internalSigWidth))
    adder.io.subOp := false.B
    adder.io.a := operandStage.deq.bits.a(lane)
    adder.io.b := operandStage.deq.bits.b(lane)
    adder.io.roundingMode := round_near_even
    addStage.enq.bits.invalid(lane) := adder.io.invalidExc
    addStage.enq.bits.value(lane) := adder.io.rawOut
  }

  val resultStage = Module(new FastQueue(Vec(c.lanes, UInt(outputWidth.W)), 2)).io
  resultStage.enq.valid := addStage.deq.valid
  addStage.deq.ready := resultStage.enq.ready
  for (lane <- 0 until c.lanes) {
    val rounder = Module(new RoundAnyRawFNToRecFN(
      c.outExpWidth,
      internalSigWidth + 2,
      c.outExpWidth,
      c.outSigWidth,
      0
    ))
    rounder.io.invalidExc := addStage.deq.bits.invalid(lane)
    rounder.io.infiniteExc := false.B
    rounder.io.in := addStage.deq.bits.value(lane)
    rounder.io.roundingMode := round_near_even
    rounder.io.detectTininess := tininess_afterRounding
    resultStage.enq.bits(lane) :=
      fNFromRecFN(c.outExpWidth, c.outSigWidth, rounder.io.out)
  }

  io.out <> resultStage.deq
}
