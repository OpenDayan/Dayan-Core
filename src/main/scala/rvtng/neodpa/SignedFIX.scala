package rvtng.neodpa

import chisel3._
import chisel3.util._
import hardfloat._
import hardfloat.consts._

class SignedFIX(val wI: Int, val wF: Int) extends Bundle {
  val data = SInt((wI + wF).W)

  /** 转为内部 RawFloat（保留全精度） */
  def toRawFloat(expWidth: Int, sigWidth: Int): RawFloat = {
    val W      = wI + wF
    val absVal = Mux(data >= 0.S, data.asUInt, (-data).asUInt)
    val sign   = data < 0.S
    val zero   = absVal === 0.U

    val lz         = PriorityEncoder(Reverse(absVal))
    val leadingPos = (W - 1).U - lz

    val bias        = ((1 << (expWidth - 1)) - 1)
    val maxUnbiased = ((1 << expWidth) - 2) - bias

    // HardFloat RawFloat.sExp = unbiased_exp + (1 << expWidth)
    // This matches the recFN biased exponent encoding where:
    //   sExp(expWidth-1, 0) - (bias + 1) = IEEE biased exponent (mod 2^expWidth)
    val unbiasedExp = leadingPos.asSInt - wF.S
    val sExp        = unbiasedExp + (1 << expWidth).S
    val sExpOverflow = sExp > (maxUnbiased + (1 << expWidth)).S

    // 安全左移：先扩展 absVal 到 2W 位，防止高位丢失
    val absExt  = absVal.pad(2 * W)             // 宽度 2W
    val shift   = (W - 1).U - leadingPos         // 0 ~ W-1
    val shifted = (absExt << shift).asUInt        // 宽度 2W

    val fracBits   = shifted(W - 2, 0)           // W-1 位小数字段（不含隐含 1）

    val fracAligned = if (sigWidth >= W - 1) {
      Cat(fracBits, 0.U((sigWidth - (W - 1)).W))
    } else {
      fracBits(W - 2, W - 1 - sigWidth)          // 截断
    }
    val normalSig = Cat(1.U(1.W), fracAligned)   // 符合 RawFloat 对最高位的约定
    val maxSig = Cat(1.U(1.W), ~(0.U(sigWidth.W)))

    val result = Wire(new RawFloat(expWidth, sigWidth))
    result.isNaN  := false.B
    result.isInf  := false.B
    result.isZero := zero
    result.sign   := sign

    val sExpWidth = expWidth + 2  // extra bit for sign extension safety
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
      options      = 0
    ))
    rounder.io.invalidExc   := false.B
    rounder.io.infiniteExc  := false.B
    rounder.io.in           := rawExt
    rounder.io.roundingMode   := round_near_even
    rounder.io.detectTininess := tininess_beforeRounding
    fNFromRecFN(expWidth, sigWidth, rounder.io.out)
  }
}
