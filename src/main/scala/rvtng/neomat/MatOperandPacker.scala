package rvtng.neomat

import chisel3._
import chisel3.util._
import rvtng.fpmath.CLZ

object MatOperandPacker {
  private val minTF32Exp = (-(BigInt(1) << 8)).S(10.W)
  private val minFP14Exp = (-(BigInt(1) << 5)).S(10.W)

  private def tf32ExpBits(exp: SInt): UInt = {
    val clipped = Mux(exp > 255.S, 255.S, Mux(exp < (-256).S, (-256).S, exp))
    clipped.asUInt(8, 0)
  }

  private def fp14ExpBits(exp: SInt): UInt = {
    val clipped = Mux(exp > 31.S, 31.S, Mux(exp < (-32).S, (-32).S, exp))
    clipped.asUInt(5, 0)
  }

  private def packTF32(sign: Bool, exp: SInt, frac: UInt): UInt =
    Cat(sign, 0.U(6.W), tf32ExpBits(exp), 0.U(5.W), frac)

  private def packFP14(sign0: Bool, exp0: SInt, frac0: UInt,
                       sign1: Bool, exp1: SInt, frac1: UInt): UInt =
    Cat(sign1, sign0, 0.U(2.W), fp14ExpBits(exp1), fp14ExpBits(exp0), frac1, frac0)

  private def bf16ToTF32(raw: UInt): UInt = {
    val sign = raw(15).asBool
    val rawExp = raw(14, 7)
    val rawFrac = raw(6, 0)
    val isZero = raw(14, 0) === 0.U
    val isSubnormal = rawExp === 0.U && rawFrac =/= 0.U
    val subnormalClz = CLZ(rawFrac)
    val normalFrac = Cat(1.U(1.W), rawFrac, 0.U(3.W))
    val subnormalFrac = (Cat(rawFrac, 0.U(4.W)) << subnormalClz)(10, 0)
    val frac = Mux(isZero, 0.U(11.W), Mux(isSubnormal, subnormalFrac, normalFrac))
    val normalExp = Wire(SInt(10.W))
    normalExp := rawExp.zext.pad(10) - 127.S(10.W)
    val subnormalExp = Wire(SInt(10.W))
    subnormalExp := (-127).S(10.W) - subnormalClz.zext.pad(10)
    val exp = Mux(isSubnormal, subnormalExp, normalExp)
    packTF32(sign, Mux(isZero, minTF32Exp, exp), frac)
  }

  private def fp16ToTF32(raw: UInt): UInt = {
    val sign = raw(15).asBool
    val rawExp = raw(14, 10)
    val isZero = raw(14, 0) === 0.U
    val frac = Mux(isZero, 0.U(11.W),
      Cat(Mux(rawExp === 0.U, 0.U(1.W), 1.U(1.W)), raw(9, 3), 0.U(3.W)))
    val exp = Wire(SInt(10.W))
    exp := rawExp.zext.pad(10) - 15.S(10.W)
    packTF32(sign, Mux(isZero, minTF32Exp, exp), frac)
  }

  // Finite TF32 values use FP32 containers with ten fraction bits. Recode
  // the bias and hidden bit without losing TF32 precision; discard any
  // additional FP32 fraction bits, consistently with the TF16 packer.
  private def tf32ToInternal(raw: UInt): UInt = {
    val rawExp = raw(30, 23)
    val frac = Cat(rawExp =/= 0.U, raw(22, 13))
    val exp = Wire(SInt(10.W))
    exp := Mux(rawExp === 0.U, (-126).S(10.W),
      rawExp.zext.pad(10) - 127.S(10.W))
    packTF32(raw(31).asBool, Mux(frac === 0.U, minTF32Exp, exp), frac)
  }

  private def fp8ToFP14Fields(raw: UInt, e5m2: Bool, scaleExp: SInt): (Bool, SInt, UInt) = {
    val isZero = raw(6, 0) === 0.U

    val e4RawExp = raw(6, 3)
    val e4Frac = Cat(Mux(e4RawExp === 0.U, 0.U(1.W), 1.U(1.W)), raw(2, 0), 0.U(4.W))
    val e4Exp = Wire(SInt(10.W))
    e4Exp := e4RawExp.zext - 7.S + scaleExp

    val e5RawExp = raw(6, 2)
    val e5Frac = Cat(Mux(e5RawExp === 0.U, 0.U(1.W), 1.U(1.W)), raw(1, 0), 0.U(5.W))
    val e5Exp = Wire(SInt(10.W))
    e5Exp := e5RawExp.zext - 15.S + scaleExp

    val exp = Mux(e5m2, e5Exp, e4Exp)
    val frac = Mux(e5m2, e5Frac, e4Frac)
    (raw(7).asBool, Mux(isZero, minFP14Exp, exp), Mux(isZero, 0.U(8.W), frac))
  }

  private def int8ToFP14Fields(raw: UInt, signedMode: Bool): (Bool, SInt, UInt) = {
    val sign = signedMode && raw(7).asBool
    val signedMag = Mux(raw(7), (~raw + 1.U)(7, 0), raw)
    val mag = Mux(signedMode, signedMag, raw)
    val isZero = mag === 0.U
    val clz = CLZ(mag)
    val exp = Wire(SInt(10.W))
    exp := Mux(isZero, minFP14Exp, (7.U - clz).zext.pad(10))
    val frac = Mux(isZero, 0.U(8.W), (mag << clz)(7, 0))
    (sign, exp, frac)
  }

  // TF16 uses an FP16 container but the 8-bit-class FP14 compute path.  Keep
  // the FP16 sign/exponent and directly truncate the low three fraction bits.
  private def tf16ToFP14Fields(raw: UInt): (Bool, SInt, UInt) = {
    val rawExp = raw(14, 10)
    val isZero = raw(14, 0) === 0.U
    val exp = Wire(SInt(10.W))
    exp := rawExp.zext.pad(10) - 15.S(10.W)
    val frac = Mux(isZero, 0.U(8.W),
      Cat(Mux(rawExp === 0.U, 0.U(1.W), 1.U(1.W)), raw(9, 3)))
    (raw(15).asBool, Mux(isZero, minFP14Exp, exp), frac)
  }

  private def wordToBytes(word: UInt): Vec[UInt] =
    VecInit(Seq(word(7, 0), word(15, 8), word(23, 16), word(31, 24)))

  def makeByteWord(bytes: Vec[UInt], base: Int): UInt =
    Cat(bytes(base + 3), bytes(base + 2), bytes(base + 1), bytes(base))

  private def makeHalfWord(bytes: Vec[UInt], base: Int): UInt =
    Cat(bytes(base + 1), bytes(base))

  private def storageWord(row32: Vec[UInt], operandType: UInt, wordIdx: Int): UInt = {
    val fp8E5M2 = NeoMatDataType.isE5M2(operandType)
    val signedInt8 = NeoMatDataType.isSInt8(operandType)
    val useFP8 = NeoMatDataType.isE4M3(operandType) || fp8E5M2
    val useTF16 = NeoMatDataType.isTF16(operandType)
    val useTF32 = NeoMatDataType.isTF32Operand(operandType)
    val use4BitK = NeoMatDataType.is4BitClass(operandType)

    val packed4BitWord = if (wordIdx < 8) makeByteWord(row32, wordIdx * 4) else 0.U(32.W)
    val bf16Word = bf16ToTF32(makeHalfWord(row32, wordIdx * 2))
    val fp16Word = fp16ToTF32(makeHalfWord(row32, wordIdx * 2))
    // A 32-byte response carries eight TF32 containers. Tile storage joins
    // two responses into the sixteen internal words consumed by the DPA.
    val tf32Word = if (wordIdx < 8) tf32ToInternal(makeByteWord(row32, wordIdx * 4))
      else 0.U(32.W)
    val fp8Lo = fp8ToFP14Fields(row32(wordIdx * 2), fp8E5M2, 0.S(9.W))
    val fp8Hi = fp8ToFP14Fields(row32(wordIdx * 2 + 1), fp8E5M2, 0.S(9.W))
    val int8Lo = int8ToFP14Fields(row32(wordIdx * 2), signedInt8)
    val int8Hi = int8ToFP14Fields(row32(wordIdx * 2 + 1), signedInt8)
    val fp8Word = packFP14(fp8Lo._1, fp8Lo._2, fp8Lo._3, fp8Hi._1, fp8Hi._2, fp8Hi._3)
    val int8Word = packFP14(int8Lo._1, int8Lo._2, int8Lo._3, int8Hi._1, int8Hi._2, int8Hi._3)
    val tf16Word = if (wordIdx < 8) {
      val lo = tf16ToFP14Fields(makeHalfWord(row32, wordIdx * 4))
      val hi = tf16ToFP14Fields(makeHalfWord(row32, wordIdx * 4 + 2))
      packFP14(lo._1, lo._2, lo._3, hi._1, hi._2, hi._3)
    } else 0.U(32.W)

    Mux(use4BitK, packed4BitWord,
      Mux(useTF16, tf16Word,
      Mux(useTF32, tf32Word,
      Mux(NeoMatDataType.isBF16Operand(operandType), bf16Word,
      Mux(NeoMatDataType.isFP16Operand(operandType), fp16Word,
      Mux(NeoMatDataType.isINT8(operandType), int8Word,
      Mux(useFP8, fp8Word, 0.U(32.W))))))))
  }

  def packStorageBytes(row32: Vec[UInt], dataType: UInt,
                       operandB: Boolean = false): Vec[UInt] = {
    require(row32.length == MatProtocol.BaseKBytes,
      "MatOperandPacker.packStorageBytes expects one 32B raw row.")
    val operandType = if (operandB) NeoMatDataType.bType(dataType)
      else NeoMatDataType.aType(dataType)

    val out = Wire(Vec(64, UInt(8.W)))
    for (wordIdx <- 0 until 16) {
      val bytes = wordToBytes(storageWord(row32, operandType, wordIdx))
      for (byteIdx <- 0 until 4) {
        out(wordIdx * 4 + byteIdx) := bytes(byteIdx)
      }
    }
    out
  }

  def wordsFromStorageBytes(row64: Vec[UInt], dpPairs: Int): Vec[Vec[UInt]] = {
    require(row64.length >= dpPairs * 8,
      "MatOperandPacker.wordsFromStorageBytes expects enough bytes for all DP words.")

    val words = Wire(Vec(dpPairs, Vec(2, UInt(32.W))))
    for (p <- 0 until dpPairs) {
      for (c <- 0 until 2) {
        val idx = p * 2 + c
        words(p)(c) := makeByteWord(row64, idx * 4)
      }
    }
    words
  }

}
