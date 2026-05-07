package rvtng.neodpa

import chisel3._
import chisel3.util._
import hardfloat._
import hardfloat.consts._

class SignedFP(val wE: Int, val wI: Int, val wF: Int) extends Bundle {
  val exp  = SInt(wE.W)
  val frac = new SignedFIX(wI, wF)

  /** 转为内部 RawFloat（保留全精度） */
  def toRawFloat(expWidth: Int, sigWidth: Int): RawFloat = {
    val W      = wI + wF
    // Use ~x+1 for two's-complement absolute value to avoid SInt
    // wrap-around when frac.data is the most-negative value (-2^(W-1)).
    val absVal = Mux(frac.data >= 0.S, frac.data.asUInt, (~frac.data).asUInt + 1.U)
    val sign   = frac.data < 0.S
    val zero   = absVal === 0.U

    val lz         = PriorityEncoder(Reverse(absVal))
    // Zero-extend leadingPos to guard against sign-extension truncation:
    // lz is log2Ceil(W) bits wide; (W-1)-lz can reach W-1, which needs
    // one extra zero MSB to stay non-negative when reinterpreted as SInt.
    val leadingPos = ((W - 1).U - lz).pad(log2Ceil(W) + 1)

    val bias        = ((1 << (expWidth - 1)) - 1)
    val maxUnbiased = ((1 << expWidth) - 2) - bias

    // 无偏指数 = leadingPos - wF + exp
    val expExt      = exp.asSInt.pad(expWidth + 2)
    val unbiasedExp = leadingPos.asSInt - wF.S + expExt

    // HardFloat RawFloat.sExp = unbiased_exp + (1 << expWidth)
    val sExp        = unbiasedExp + (1 << expWidth).S
    val sExpOverflow = sExp > (maxUnbiased + (1 << expWidth)).S

    // 安全左移：扩展 absVal 到 2W 位
    val absExt  = absVal.pad(2 * W)
    val shift   = (W - 1).U - leadingPos
    val shifted = (absExt << shift).asUInt

    val fracBits   = shifted(W - 2, 0)                // W-1 bits of fraction

    // fracAligned must be sigWidth-1 bits so Cat(1, fracAligned) = sigWidth bits,
    // matching the RawFloat convention where sig(sigWidth-1) is the leading 1.
    val fracAligned = if (sigWidth - 1 >= W - 1) {
      Cat(fracBits, 0.U((sigWidth - 1 - (W - 1)).W))
    } else {
      fracBits(W - 2, W - 1 - sigWidth + 1)
    }
    val normalSig = Cat(1.U(1.W), fracAligned)
    val maxSig    = Cat(1.U(1.W), ~(0.U((sigWidth - 1).W)))

    val result = Wire(new RawFloat(expWidth, sigWidth))
    result.isNaN  := false.B
    result.isInf  := false.B
    result.isZero := zero
    result.sign   := sign

    when(zero) {
      result.sExp := 0.S
      result.sig  := 0.U
    }.elsewhen(sExpOverflow) {
      result.sExp := (maxUnbiased + (1 << expWidth)).S
      result.sig  := maxSig
    }.otherwise {
      result.sExp := sExp
      result.sig  := normalSig
    }
    result
  }

  /** 转为 IEEE 754 标准位向量 */
  def toFN(expWidth: Int, sigWidth: Int): Bits = {
    val rawExt = toRawFloat(expWidth, sigWidth + 2)
    val rounder = Module(new RoundAnyRawFNToRecFN(
      inExpWidth   = expWidth,
      inSigWidth   = sigWidth + 2,
      outExpWidth  = expWidth,
      outSigWidth  = sigWidth,
      options      = flRoundOpt_sigMSBitAlwaysZero
    ))
    rounder.io.invalidExc   := false.B
    rounder.io.infiniteExc  := false.B
    rounder.io.in           := rawExt
    rounder.io.roundingMode   := round_near_even
    rounder.io.detectTininess := tininess_beforeRounding
    fNFromRecFN(expWidth, sigWidth, rounder.io.out)
  }
}