package rvtng.sfu

import chisel3._
import chisel3.util._

/** 插值阶段配置 */
object InterpolationStage {
  val LATENCY = 4  // 四级流水线（2个乘加模块串联）
  val SINGLE_CYCLE_LATENCY = 0
}

/** 二次插值：定点运算 c0 + t*(c1 + t*c2) */

class InterpolationOutput extends Bundle {
  val result = UInt(SFUConfig.FIXED_TOTAL_BITS.W)
  val opcode = UInt(3.W)
  val sign = Bool()
  val exponent = SInt(9.W)
  val intPart = SInt(9.W)
  val original_input = UInt(32.W)
  val is_exp2_overflow = Bool()
  val is_exp2_underflow = Bool()
  val is_exp2_extreme_small = Bool()
  val is_sincos_extreme_small = Bool()
}

class InterpolationMetadata extends Bundle {
  val opcode = UInt(3.W)
  val sign = Bool()
  val exponent = SInt(9.W)
  val intPart = SInt(9.W)
  val original_input = UInt(32.W)
  val is_exp2_overflow = Bool()
  val is_exp2_underflow = Bool()
  val is_exp2_extreme_small = Bool()
  val is_sincos_extreme_small = Bool()
}

/** YunSuan-style 4:2 carry-save compressor. */
private class SFUCSA4to2(width: Int) extends Module {
  val in = IO(Input(Vec(4, UInt(width.W))))
  val out = IO(Output(Vec(2, UInt(width.W))))

  private val abcCarry = Wire(Vec(width, Bool()))
  private val sum = Wire(Vec(width, Bool()))
  private val carry = Wire(Vec(width, Bool()))

  for (bit <- 0 until width) {
    val abDifferent = in(0)(bit) ^ in(1)(bit)
    val parity = abDifferent ^ in(2)(bit) ^ in(3)(bit)
    abcCarry(bit) := Mux(abDifferent, in(2)(bit), in(0)(bit))
    if (bit == 0) {
      sum(bit) := parity
      carry(bit) := !parity && in(3)(bit)
    } else {
      sum(bit) := parity ^ abcCarry(bit - 1)
      carry(bit) := Mux(parity, abcCarry(bit - 1), in(3)(bit))
    }
  }

  private val outSum = Wire(Vec(width, Bool()))
  private val outCarry = Wire(Vec(width, Bool()))
  outSum(0) := sum(0)
  outCarry(0) := false.B
  for (bit <- 1 until width) {
    if (bit % 2 == 1) {
      outSum(bit) := carry(bit - 1)
      outCarry(bit) := sum(bit)
    } else {
      outSum(bit) := sum(bit)
      outCarry(bit) := carry(bit - 1)
    }
  }

  out(0) := outSum.asUInt
  out(1) := outCarry.asUInt
}

/** Two-stage signed fixed-point multiply-add.
  *
  * S0 performs radix-4 Booth selection and two 3:2 CSA levels. S1 combines
  * the remaining product rows with c, then folds the original rounding rule
  * into the final carry-save tree. The externally visible arithmetic and
  * two-cycle latency are unchanged.
  */
class FixedPointMultAdd2Stage extends Module {
  val io = IO(new Bundle {
    val a = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val b = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val c = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))  // 加数
    val valid = Input(Bool())
    val result = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  })

  private val operandWidth = SFUConfig.FIXED_TOTAL_BITS
  private val productWidth = operandWidth * 2
  private val boothDigitCount = (operandWidth + 1) / 2
  private val multiplier = Cat(io.b(operandWidth - 1), io.b, 0.U(1.W))
  private val multiplicand = Cat(
    Fill(productWidth - operandWidth, io.a(operandWidth - 1)),
    io.a
  )
  private val multiplicandNot = ~multiplicand
  private val multiplicandTwice = Cat(multiplicand(productWidth - 2, 0), 0.U(1.W))
  private val multiplicandNotTwice = Cat(multiplicandNot(productWidth - 2, 0), 0.U(1.W))

  // Negative Booth digits use complemented rows; their disjoint +1 terms are
  // collected into one correction row, avoiding an adder in partial generation.
  private val boothRowsAndCorrections = Seq.tabulate(boothDigitCount) { index =>
    val digit = multiplier(2 * index + 2, 2 * index)
    val selectOne = digit(1) ^ digit(0)
    val selectTwo = digit(1) === digit(0)
    val selectPositive = !digit(2) && (digit(1) || digit(0))
    val selectNegative = digit(2) && (!digit(1) || !digit(0))

    val selected =
      (Fill(productWidth, selectPositive && selectOne) & multiplicand) |
        (Fill(productWidth, selectPositive && selectTwo) & multiplicandTwice) |
        (Fill(productWidth, selectNegative && selectOne) & multiplicandNot) |
        (Fill(productWidth, selectNegative && selectTwo) & multiplicandNotTwice)
    val shifted = (selected << (2 * index))(productWidth - 1, 0)
    val correctionOne = (BigInt(1) << (2 * index)).U(productWidth.W)
    val correctionTwo = (BigInt(1) << (2 * index + 1)).U(productWidth.W)
    val correction =
      (Fill(productWidth, selectNegative && selectOne) & correctionOne) |
        (Fill(productWidth, selectNegative && selectTwo) & correctionTwo)
    (shifted, correction)
  }

  private def csa3(a: UInt, b: UInt, c: UInt): Seq[UInt] = {
    val sum = a ^ b ^ c
    val carryBits = (a & b) | (a & c) | (b & c)
    Seq(sum, Cat(carryBits(productWidth - 2, 0), 0.U(1.W)))
  }

  private def csaLayer(rows: Seq[UInt]): Seq[UInt] =
    rows.grouped(3).flatMap {
      case Seq(a, b, c) => csa3(a, b, c)
      case remainder => remainder
    }.toSeq

  private val boothRows = boothRowsAndCorrections.map(_._1) :+
    boothRowsAndCorrections.map(_._2).reduce(_ | _)
  private val boothCsa0 = csaLayer(boothRows)
  private val boothCsa1 = csaLayer(boothCsa0)
  require(boothCsa1.length == 7)

  private val s1Valid = RegNext(io.valid, false.B)
  private val s1Rows = boothCsa1.map(row => RegEnable(row, 0.U(productWidth.W), io.valid))
  private val s1C = RegEnable(io.c, 0.U(operandWidth.W), io.valid)

  // c is aligned to the fixed-point product before the remaining compression.
  // Its low fractional bits are zero, so the product rounding bit is preserved.
  private val cExtended = Cat(Fill(productWidth - operandWidth, s1C(operandWidth - 1)), s1C)
  private val cRow = (cExtended << SFUConfig.FIXED_FRAC_BITS)(productWidth - 1, 0)
  private val accumulatorRows = s1Rows :+ cRow
  require(accumulatorRows.length == 8)

  private val accumulatorCsa0 = Seq.fill(2)(Module(new SFUCSA4to2(productWidth)))
  for ((compressor, rows) <- accumulatorCsa0.zip(accumulatorRows.grouped(4))) {
    compressor.in := VecInit(rows.toSeq)
  }
  private val accumulatorCsa1 = Module(new SFUCSA4to2(productWidth))
  accumulatorCsa1.in := VecInit(accumulatorCsa0.flatMap(_.out))

  // Match the existing arithmetic exactly: the one-bit SInt round term is -1
  // when product bit 23 is set. Split the final addition at the binary point so
  // only a 24-bit carry chain precedes the high-half compressor and CPA.
  private val lowSum = accumulatorCsa1.out(0)(SFUConfig.FIXED_FRAC_BITS - 1, 0) +&
    accumulatorCsa1.out(1)(SFUConfig.FIXED_FRAC_BITS - 1, 0)
  private val roundBit = lowSum(SFUConfig.FIXED_FRAC_BITS - 1)
  private val carryIntoHigh = lowSum(SFUConfig.FIXED_FRAC_BITS)
  private val highWidth = productWidth - SFUConfig.FIXED_FRAC_BITS
  private val highAccumulator = Module(new SFUCSA4to2(highWidth))
  highAccumulator.in(0) := accumulatorCsa1.out(0)(productWidth - 1, SFUConfig.FIXED_FRAC_BITS)
  highAccumulator.in(1) := accumulatorCsa1.out(1)(productWidth - 1, SFUConfig.FIXED_FRAC_BITS)
  highAccumulator.in(2) := Cat(0.U((highWidth - 1).W), carryIntoHigh)
  highAccumulator.in(3) := Fill(highWidth, roundBit)

  private val finalSum = highAccumulator.out(0) + highAccumulator.out(1)
  private val resultNext = finalSum(operandWidth - 1, 0)
  io.result := RegEnable(resultNext, 0.U(operandWidth.W), s1Valid)
}

/** 流水线二次插值器：4级流水线（优化版）*/
class PipelinedQuadraticInterpolator extends Module {
  val io = IO(new Bundle {
    val c0 = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val c1 = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val c2 = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val t = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val metadata = Input(new InterpolationMetadata())
    val valid = Input(Bool())
    
    val result = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val metadata_out = Output(new InterpolationMetadata())
    val valid_out = Output(Bool())
  })
  
  // 使用融合的乘加模块
  val multadd1 = Module(new FixedPointMultAdd2Stage())  // 计算 t*c2 + c1
  val multadd2 = Module(new FixedPointMultAdd2Stage())  // 计算 t*(c1+t*c2) + c0
  
  // === 流水级 0-1: multadd1 (2级) 计算 t*c2 + c1 ===
  multadd1.io.a := io.t
  multadd1.io.b := io.c2
  multadd1.io.c := io.c1
  multadd1.io.valid := io.valid
  val c1_tc2_s1 = multadd1.io.result  // multadd1 内部两拍后输出
  
  // 对齐寄存c0和t（需要延迟2拍对齐multadd1的输出）
  val c0_s0 = RegEnable(io.c0, io.valid)
  val t_s0 = RegEnable(io.t, io.valid)
  val metadata_s0 = RegEnable(io.metadata, io.valid)
  val valid_s0 = RegNext(io.valid, false.B)
  
  val c0_s1 = RegEnable(c0_s0, valid_s0)
  val t_s1 = RegEnable(t_s0, valid_s0)
  val metadata_s1 = RegEnable(metadata_s0, valid_s0)
  val valid_s1 = RegNext(valid_s0, false.B)
  
  // === 流水级 2-3: multadd2 (2级) 计算 t*(c1+t*c2) + c0 ===
  multadd2.io.a := t_s1
  multadd2.io.b := c1_tc2_s1
  multadd2.io.c := c0_s1
  multadd2.io.valid := valid_s1
  val final_result_s3 = multadd2.io.result  // multadd2 内部两拍后输出
  
  // 对齐valid信号
  val valid_s2 = RegNext(valid_s1, false.B)
  val metadata_s2 = RegEnable(metadata_s1, valid_s1)
  val valid_s3 = RegNext(valid_s2, false.B)
  val metadata_s3 = RegEnable(metadata_s2, valid_s2)
  
  io.result := final_result_s3
  io.metadata_out := metadata_s3
  io.valid_out := valid_s3
}

/** 插值阶段：执行二次多项式计算 */
class InterpolationStage(singleCycle: Boolean = false) extends Module {
  val io = IO(new Bundle {
    val input = Input(new LUTQueryOutput())
    val valid = Input(Bool())
    
    val output = Output(new InterpolationOutput())
    val valid_out = Output(Bool())
  })
  
  def fixedPointMultAddComb(a: UInt, b: UInt, c: UInt): UInt = {
    val multWidth = SFUConfig.FIXED_TOTAL_BITS * 2
    val multResult = (a.asSInt * b.asSInt).asSInt
    val multHigh = multResult(multWidth - 1, SFUConfig.FIXED_FRAC_BITS).asSInt
    val roundBit = multResult(SFUConfig.FIXED_FRAC_BITS - 1).asSInt
    val cExtended = Cat(
      Fill(SFUConfig.FIXED_INT_BITS, c(SFUConfig.FIXED_TOTAL_BITS - 1)),
      c
    ).asSInt
    (multHigh +& roundBit +& cExtended)(SFUConfig.FIXED_TOTAL_BITS - 1, 0).asUInt
  }

  val interpolated_result = Wire(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  val interpolated_metadata = Wire(new InterpolationMetadata())
  val interpolated_valid = Wire(Bool())

  val input_metadata = Wire(new InterpolationMetadata())
  input_metadata.opcode := io.input.opcode
  input_metadata.sign := io.input.sign
  input_metadata.exponent := io.input.exponent
  input_metadata.intPart := io.input.intPart
  input_metadata.original_input := io.input.original_input
  input_metadata.is_exp2_overflow := io.input.is_exp2_overflow
  input_metadata.is_exp2_underflow := io.input.is_exp2_underflow
  input_metadata.is_exp2_extreme_small := io.input.is_exp2_extreme_small
  input_metadata.is_sincos_extreme_small := io.input.is_sincos_extreme_small

  if (singleCycle) {
    val c1_tc2 = fixedPointMultAddComb(io.input.t, io.input.lut_c2, io.input.lut_c1)
    interpolated_result := fixedPointMultAddComb(io.input.t, c1_tc2, io.input.lut_c0)
    interpolated_metadata := input_metadata
    interpolated_valid := io.valid
  } else {
    val interpolator = Module(new PipelinedQuadraticInterpolator())
    interpolator.io.c0 := io.input.lut_c0
    interpolator.io.c1 := io.input.lut_c1
    interpolator.io.c2 := io.input.lut_c2
    interpolator.io.t := io.input.t
    interpolator.io.metadata := input_metadata
    interpolator.io.valid := io.valid
    interpolated_result := interpolator.io.result
    interpolated_metadata := interpolator.io.metadata_out
    interpolated_valid := interpolator.io.valid_out
  }
  
  // 构造输出（使用延迟后的metadata）
  val output = Wire(new InterpolationOutput())
  output.result := interpolated_result
  output.opcode := interpolated_metadata.opcode
  output.sign := interpolated_metadata.sign
  output.exponent := interpolated_metadata.exponent
  output.intPart := interpolated_metadata.intPart
  output.original_input := interpolated_metadata.original_input
  output.is_exp2_overflow := interpolated_metadata.is_exp2_overflow
  output.is_exp2_underflow := interpolated_metadata.is_exp2_underflow
  output.is_exp2_extreme_small := interpolated_metadata.is_exp2_extreme_small
  output.is_sincos_extreme_small := interpolated_metadata.is_sincos_extreme_small
  
  io.output := output
  io.valid_out := interpolated_valid
  
  
}
