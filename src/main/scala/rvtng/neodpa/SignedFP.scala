package rvtng.neodpa

import chisel3._
import chisel3.util._
import hardfloat._

// 内部浮点数
class SignedFP(val wE: Int, val wI: Int, val wF: Int) extends Bundle {
  val exp  = SInt(wE.W)
  val frac = new SignedFIX(wI, wF)

  /** 转为内部 RawFloat（保留 full 精度） */
  def toRawFloat(expWidth: Int, sigWidth: Int): RawFloat = {
    val W      = wI + wF
    val absVal = Mux(frac.data >= 0.S, frac.data.asUInt, (-frac.data).asUInt)
    val sign   = frac.data < 0.S
    val zero   = absVal === 0.U

    // 前导零个数，找出最高有效位位置
    val lz         = PriorityEncoder(Reverse(absVal))
    val leadingPos = (W - 1).U - lz

    // 浮点格式参数
    val bias        = ((1 << (expWidth - 1)) - 1).U
    val maxUnbiased = ((1 << expWidth) - 2).S - bias.asSInt  // 有符号，位宽自动扩展

    // 无偏指数 = leadingPos - wF + exp
    val expExt     = exp.asSInt.pad(expWidth + 2)         // 扩展到与 sExp 相同的宽度
    val unbiasedExp = leadingPos.asSInt - wF.S + expExt   // 可能溢出，但用宽位宽暂存

    val overflow = unbiasedExp > maxUnbiased

    // 构造尾数 sig（sigWidth+1 位，最高位固定为 1）
    val shift      = (W - 1).U - leadingPos
    val shifted    = (absVal << shift).asUInt       // 最高位一定为 1
    val fracBits   = shifted(W - 2, 0)             // 除去最高位的小数部分

    val fracAligned = if (sigWidth >= W - 1) {
      Cat(fracBits, 0.U((sigWidth - (W - 1)).W))
    } else {
      fracBits(W - 2, W - 1 - sigWidth)            // 截断高位
    }
    val normalSig = Cat(1.U(1.W), fracAligned)     // 满足“最高两位不能同时为 0”

    val maxSig = Cat(1.U(1.W), ~(0.U(sigWidth.W))) // 溢出时尾数全 1

    // 组合输出 RawFloat
    val result = Wire(new RawFloat(expWidth, sigWidth))
    result.isNaN  := false.B
    result.isInf  := false.B
    result.isZero := zero
    result.sign   := sign

    when(zero) {
      result.sExp := 0.S
      result.sig  := 0.U
    }.elsewhen(overflow) {
      result.sExp := maxUnbiased(expWidth + 1, 0).asSInt
      result.sig  := maxSig
    }.otherwise {
      result.sExp := unbiasedExp(expWidth + 1, 0).asSInt
      result.sig  := normalSig
    }
    result
  }

  /** 转为 IEEE 754 标准位向量，expWidth 指数宽，sigWidth 尾数宽（不含隐含位） */
  def toFN(expWidth: Int, sigWidth: Int): Bits = {
    // 先生成带额外保护位的 RawFloat（+2 位尾数用于 guard/round 信息）
    val rawExt = toRawFloat(expWidth, sigWidth + 2)

    // 舍入模块：将 (sigWidth+2) 位尾数舍入到 sigWidth
    val rounder = Module(new RoundAnyRawFNToRecFN(
      inExpWidth   = expWidth,
      inSigWidth   = sigWidth + 2,
      outExpWidth  = expWidth,
      outSigWidth  = sigWidth,
      options      = 0                     // 默认选项
    ))
    rounder.io.invalidExc   := false.B
    rounder.io.infiniteExc  := false.B
    rounder.io.in           := rawExt
    rounder.io.roundingMode   := consts.round_near_even
    rounder.io.detectTininess := consts.tininess_beforeRounding

    // RecFN -> IEEE 位向量
    fNFromRecFN(expWidth, sigWidth, rounder.io.out)
  }
}