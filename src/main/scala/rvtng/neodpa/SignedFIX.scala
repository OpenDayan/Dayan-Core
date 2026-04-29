package rvtng.neodpa

import chisel3._
import chisel3.util._
import hardfloat._

class SignedFIX(val wI: Int, val wF: Int) extends Bundle {
  val data = SInt((wI + wF).W)

  /** 转为浮点数 (RawFloat)，expWidth:指数位宽，sigWidth:尾数位宽 */
  def toRawFloat(expWidth: Int, sigWidth: Int): RawFloat = {
    val W = wI + wF                         // 定点总位宽
    val absVal = Mux(data >= 0.S, data.asUInt, (-data).asUInt)
    val sign   = data < 0.S
    val zero   = absVal === 0.U

    // 前导零 - 找到最高有效位位置
    val lz         = PriorityEncoder(Reverse(absVal))
    val leadingPos = (W - 1).U - lz         // 0 ~ W-1

    // 浮点格式参数
    val bias       = ((1 << (expWidth - 1)) - 1).U
    val maxUnbiased = ((1 << expWidth) - 2).S - bias.asSInt   // 最大普通数的无偏指数

    // 无偏指数 = 最高有效位位置 - 小数位宽
    val unbiasedExp = leadingPos.asSInt - wF.S

    // 溢出判断
    val overflow = unbiasedExp > maxUnbiased

    // ---- 构造 sig (sigWidth+1 位，最高位固定为 1) ----
    // 将绝对值左移到最高位为 1
    val shift = (W - 1).U - leadingPos
    val shifted = (absVal << shift).asUInt   // 最高位一定是 1

    // 取移位后的小数部分 (去掉最高位的整数 1)
    val fracBits = shifted(W - 2, 0)        // W-1 位

    // 对齐到 sigWidth 位，截断或补零
    val fracAligned = if (sigWidth >= W - 1) {
      Cat(fracBits, 0.U((sigWidth - (W - 1)).W))
    } else {
      fracBits(W - 2, W - 1 - sigWidth)     // 取高 sigWidth 位
    }

    val normalSig = Cat(1.U(1.W), fracAligned)  // 最高位 1, 满足约束

    // 溢出时的尾数为全 1
    val maxSig = Cat(1.U(1.W), ~(0.U(sigWidth.W)))

    // ---- 输出 RawFloat ----
    val result = Wire(new RawFloat(expWidth, sigWidth))
    result.isNaN  := false.B
    result.isInf  := false.B
    result.isZero := zero
    result.sign   := sign

    when(zero) {
      result.sExp := 0.S
      result.sig  := 0.U
    }.elsewhen(overflow) {
      result.sExp := maxUnbiased                // maxUnbiased 已经是 SInt
      result.sig  := maxSig
    }.otherwise {
      result.sExp := unbiasedExp                // 可能为负(次正规区)，合法
      result.sig  := normalSig
    }

    result
  }

  /** 转为 IEEE 754 格式的 Bits，expWidth 指数宽，sigWidth 尾数宽（不含隐含位） */
  def toFN(expWidth: Int = 8, sigWidth: Int = 23): Bits = {
    // 1. 生成带额外尾数位的 RawFloat（+2 位用于 guard/round 信息）
    val rawExt = this.toRawFloat(expWidth, sigWidth + 2)

    // 2. 实例化 Hardfloat 舍入模块，将 (sigWidth+2) 位尾数舍入到 sigWidth 位
    val rounder = Module(new RoundAnyRawFNToRecFN(
      inExpWidth   = expWidth,
      inSigWidth   = sigWidth + 2,   // 对应 rawExt 的 sig 宽度为 (sigWidth+2)+1
      outExpWidth  = expWidth,
      outSigWidth  = sigWidth,
      options      = 0               // 默认选项：不强制 sigMSBit 为 0 等
    ))
    rounder.io.invalidExc  := false.B
    rounder.io.infiniteExc := false.B       // 不产生无穷
    rounder.io.in          := rawExt
    rounder.io.roundingMode   := consts.round_near_even
    rounder.io.detectTininess := consts.tininess_beforeRounding

    // 3. 将 RecFN 格式转为标准 IEEE 位向量
    fNFromRecFN(expWidth, sigWidth, rounder.io.out)
  }

}
