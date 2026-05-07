package rvtng.neodpa

import chisel3._
import chisel3.util._
import hardfloat._
import hardfloat.consts._

class SignedFIX(val wI: Int, val wF: Int) extends Bundle {
  val data = SInt((wI + wF).W)

  // 自动推算的 expWidth / sigWidth：保证无精度损失
  private def autoExpWidth: Int = {
    val W = wI + wF
    math.max(8, util.log2Ceil(W + 1))
  }

  /** 转为内部 RawFloat（全精度，auto 宽度 + 下溢安全） */
  def toRawFloat(): RawFloat = {
    val W        = wI + wF
    val expWidth = autoExpWidth
    val sigWidth = W + 2

    // Use ~x+1 for two's-complement absolute value to avoid SInt
    // wrap-around when data is the most-negative value (-2^(W-1)).
    val absVal = Mux(data >= 0.S, data.asUInt, (~data).asUInt + 1.U)
    val sign   = data < 0.S
    val zero   = absVal === 0.U

    val lz         = PriorityEncoder(Reverse(absVal))
    // Zero-extend leadingPos to guard against sign-extension truncation:
    // lz is log2Ceil(W) bits wide; (W-1)-lz can reach W-1, which needs
    // one extra zero MSB to stay non-negative when reinterpreted as SInt.
    val leadingPos = ((W - 1).U - lz).pad(log2Ceil(W) + 1)

    val bias        = ((1 << (expWidth - 1)) - 1)
    val maxUnbiased = ((1 << expWidth) - 2) - bias

    val unbiasedExp = leadingPos.asSInt - wF.S
    val sExp        = unbiasedExp + (1 << expWidth).S
    val sExpOverflow = sExp > (maxUnbiased + (1 << expWidth)).S

    val absExt  = absVal.pad(2 * W)
    val shift   = (W - 1).U - leadingPos
    val shifted = (absExt << shift).asUInt

    val fracBits   = shifted(W - 2, 0)
    // sigWidth is the total width of the RawFloat sig field.
    // fracAligned must be sigWidth-1 bits so that Cat(1, fracAligned) == sigWidth bits.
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
    when (zero) {
      result.sExp := 0.S
      result.sig  := 0.U
    } .elsewhen (sExpOverflow) {
      result.sExp := (maxUnbiased + (1 << expWidth)).S
      result.sig  := maxSig
    } .otherwise {
      result.sExp := sExp
      result.sig  := normalSig
    }
    result
  }

  /** 从内部 RawFloat 还原为 SignedFIX */
  def fromRawFloat(raw: RawFloat): SignedFIX = {
    val W        = wI + wF
    val expWidth = raw.expWidth
    val sigWidth = raw.sigWidth
    val bias     = (1 << expWidth)

    // shiftAmt = sExp - bias + wF - (sigWidth - 1)
    //   HardFloat 标准编码: 前导 1 在 bit sigWidth-1，分母为 2^(sigWidth-1)
    //   正值: 左移放大；负值: 右移截断 LSB
    val shiftAmt = raw.sExp - bias.S + wF.S - (sigWidth - 1).S
    val negShift = shiftAmt < 0.S
    val absShift = Mux(negShift, (-shiftAmt).asUInt, shiftAmt.asUInt)

    // 将 sig 扩展到安全宽度
    val sigExt = raw.sig.pad(W + sigWidth + 1)
    val absValWide = Mux(negShift, sigExt >> absShift, sigExt << absShift)

    // 符号 + 限幅
    val maxVal = ((BigInt(1) << (W - 1)) - 1).S(W.W)
    val minVal = (-(BigInt(1) << (W - 1))).S(W.W)
    val absSigned = Mux(raw.sign, -absValWide.asSInt, absValWide.asSInt)

    val result = Wire(new SignedFIX(wI, wF))
    when (raw.isZero) {
      result.data := 0.S
    } .elsewhen (raw.isNaN || raw.isInf) {
      result.data := Mux(raw.sign, minVal, maxVal)
    } .elsewhen (absSigned > maxVal) {
      result.data := maxVal
    } .elsewhen (absSigned < minVal) {
      result.data := minVal
    } .otherwise {
      result.data := absSigned(W - 1, 0).asSInt
    }
    result
  }

  /** 从 IEEE 754 位向量还原为 SignedFIX */
  def fromFN(bits: Bits, expWidth: Int, sigWidth: Int): SignedFIX = {
    val W    = wI + wF
    val ieeeBias = (1 << (expWidth - 1)) - 1

    // 分解 IEEE 字段
    val sign = bits(expWidth + sigWidth - 1).asBool
    val exp  = bits(expWidth + sigWidth - 2, sigWidth - 1)
    val frac = bits(sigWidth - 2, 0)

    val isZero     = exp === 0.U && frac === 0.U
    val isSpecial  = exp === ((1 << expWidth) - 1).U
    val isNaN      = isSpecial && frac =/= 0.U
    val isInf      = isSpecial && frac === 0.U
    val isSubnorm  = exp === 0.U && frac =/= 0.U

    // 归一化尾数: 正常数前置 1，次正规数前置 0
    val mant = Mux(isSubnorm, Cat(0.U(1.W), frac),
                              Cat(1.U(1.W), frac))  // sigWidth bits

    // 实际指数 = exp (biased) - bias, 次正规修正 +1
    val unbiased = exp.asSInt - ieeeBias.S + Mux(isSubnorm, 1.S, 0.S)

    // 定点整数 = mantissa × 2^(unbiased - (sigWidth-1) + wF)
    val shiftAmt = unbiased - (sigWidth - 1).S + wF.S
    val negShift = shiftAmt < 0.S

    // 溢出判断: mantissa ≥ 2^(sigWidth-1), shiftAmt ≥ 0 则 absVal ≥ 2^(W-1) 必溢出
    val overflow   = !negShift && shiftAmt >= 0.S

    // 安全移位：溢出时不关心具体值
    val absShift = Mux(negShift, (-shiftAmt).asUInt, Mux(overflow, 0.U, shiftAmt.asUInt))
    val mantExt  = mant.pad(W + sigWidth + 1)
    val absVal   = Mux(negShift, mantExt >> absShift, mantExt << absShift)

    val maxVal = ((BigInt(1) << (W - 1)) - 1).S(W.W)
    val minVal = (-(BigInt(1) << (W - 1))).S(W.W)
    val absSigned = Mux(sign, -absVal.asSInt, absVal.asSInt)

    val result = Wire(new SignedFIX(wI, wF))
    when (isZero) {
      result.data := 0.S
    } .elsewhen (isNaN || isInf) {
      result.data := Mux(sign, minVal, maxVal)
    } .elsewhen (overflow) {
      result.data := Mux(sign, minVal, maxVal)
    } .elsewhen (absSigned > maxVal) {
      result.data := maxVal
    } .elsewhen (absSigned < minVal) {
      result.data := minVal
    } .otherwise {
      result.data := absSigned(W - 1, 0).asSInt
    }
    result
  }

  /** 转为 IEEE 754 标准位向量 */
  def toFN(expWidth: Int, sigWidth: Int): Bits = {
    val rawExt = toRawFloat()
    val rounder = Module(new RoundAnyRawFNToRecFN(
      inExpWidth   = rawExt.expWidth,
      inSigWidth   = rawExt.sigWidth,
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
