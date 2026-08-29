package rvtng.sfu

import chisel3._
import chisel3.util._

/** 预处理阶段配置 */
object PreprocessStage {
  val LATENCY = 2  // 两级流水线
  val SINGLE_CYCLE_LATENCY = 0
}

/**
 * 预处理阶段：Range Reduction和符号处理
 * 将任意输入规约到硬件表查询的最优域
 * 
 * 流程：
 * - Stage 1: 特殊值检测、浮点数解析、初步转定点、溢出判断
 * - Stage 2: 根据操作码进行Range Reduction、象限分解（SIN/COS）、整数/小数分离（EXP2）
 *            以及TANH绝对值规约
 */

/** 预处理阶段的输出数据包 */
class PreprocessOutput extends Bundle {
  val norm_value = UInt(SFUConfig.FIXED_TOTAL_BITS.W)  // 规约后的值（定点数Q3.24）
  val opcode = UInt(3.W)            // 操作码
  val sign = Bool()                 // 符号位
  val exponent = SInt(9.W)          // 提取的指数
  val intPart = SInt(9.W)           // 整数部分（仅用于EXP2）
  val original_input = UInt(32.W)   // 原始输入
  val is_special = Bool()           // 是否为特殊值（NaN/Inf/0）
  val is_zero = Bool()              // 是否为0（包括±0）
  val is_inf = Bool()               // 是否为无穷大
  val is_nan = Bool()               // 是否为NaN
  val is_denorm = Bool()            // 是否为非规格化数
  val is_negative = Bool()          // 是否为负数
  val is_exp2_overflow = Bool()     // EXP2 溢出标志（x ≥ 128 → Inf）
  val is_exp2_underflow = Bool()    // EXP2 下溢标志（x ≤ -128 → 0）
  val is_exp2_extreme_small = Bool() // EXP2 极端小值标志（x 很小 → 1.0）
  val is_sincos_extreme_small = Bool() // SIN/COS极小值标志（exp<101）
}

/** 浮点数的原始表示（32位IEEE 754） */
class RawFloatingPoint extends Bundle {
  val bits = UInt(32.W)
  
  def sign(): Bool = bits(31)
  def exponent(): UInt = bits(30, 23)
  def mantissa(): UInt = bits(22, 0)
  def isZero(): Bool = bits(30, 0) === 0.U
  def isInf(): Bool = bits(30, 23) === 255.U && bits(22, 0) === 0.U
  def isNaN(): Bool = bits(30, 23) === 255.U && bits(22, 0) =/= 0.U
  def isDenorm(): Bool = bits(30, 23) === 0.U && bits(22, 0) =/= 0.U
}

object RawFloatingPoint {
  def fromBits(bits: UInt): RawFloatingPoint = {
    val fp = Wire(new RawFloatingPoint())
    fp.bits := bits
    fp
  }
}

/**
 * SIN/COS常数和边界检测助手对象
 * 避免在Stage2中重复定义这些常数
 */
object SinCosConstants {
  // 获取PI相关的常数（Q(n+1).m格式）
  def piOver2(bits: Int): UInt = SFUConfig.PI_OVER_2_SCALED.U(bits.W)
  def pi(bits: Int): UInt = SFUConfig.PI_SCALED.U(bits.W)
  def piTimes3Over2(bits: Int): UInt = SFUConfig.PI_3_OVER_2_SCALED.U(bits.W)
  def piTimes2(bits: Int): UInt = SFUConfig.PI_2_SCALED.U(bits.W)
  def boundaryEps(bits: Int): UInt = SFUConfig.SINCOS_BOUNDARY_EPS.U(bits.W)
}

/**
 * 预处理模块：根据操作类型进行Range Reduction
 * 
 * 分为两个流水级：
 * - Stage 1: 输入处理、特殊值检测、EXP2/SIN/COS/TANH转定点（fp2fixed_shifted）
 * - Stage 2: LOG2/RCP/RSQRT/SQRT转定点（fp2fixed）、Range Reduction、象限分解、格式转换
 */
class Preprocessor(singleCycle: Boolean = false) extends Module {
  val io = IO(new Bundle {
    // 输入
    val input = Input(new RawFloatingPoint())
    val opcode = Input(UInt(3.W))
    val valid = Input(Bool())
    
    // 输出
    val output = Output(new PreprocessOutput())
    val valid_out = Output(Bool())
  })

  // ==================== Stage 1: 输入处理和特殊值检测 ====================
  
  val input_bits = io.input.bits
  val sign_bit = io.input.sign()
  val raw_exp = io.input.exponent()
  val raw_mantissa = io.input.mantissa()
  
  // 特殊值检测
  val is_zero = io.input.isZero()
  val is_inf = io.input.isInf()
  val is_nan = io.input.isNaN()
  val is_denorm = io.input.isDenorm()
  val is_special = is_zero || is_inf || is_nan || is_denorm
  
  // Stage 1转定点模块：处理EXP2/SIN/COS/TANH（指数范围101-133）
  val fp2fixed_shifted = Module(new FP32ToFixedShifted())
  fp2fixed_shifted.io.mantissa := raw_mantissa
  fp2fixed_shifted.io.exponent := raw_exp
  
  // ==================== Stage 1: 根据操作码的初步处理 ====================
  
  // LOG2/RCP/RSQRT/SQRT: 准备规范化浮点数输入（在Stage 2转定点）
  // 这些操作需要将尾数规约到[1, 2)或[0.5, 2)范围
  val fp2fixed_input_normalized = Wire(UInt(32.W))
  fp2fixed_input_normalized := Mux(
    (io.opcode === LUTGenerator.OP_LOG2.asUInt) || 
    (io.opcode === LUTGenerator.OP_RCP.asUInt),
    Cat(0.U(1.W), 127.U(8.W), raw_mantissa),  // [1, 2)
    input_bits
  )
  
  // RSQRT/SQRT: 根据指数奇偶调整规约范围
  // 原理：unbiased_exp = raw_exp - 127，由于127是奇数，奇偶性反转
  val root_exp_is_odd = ~raw_exp(0)
  val fp2fixed_input_root = Mux(root_exp_is_odd,
    Cat(0.U(1.W), 126.U(8.W), raw_mantissa),  // [0.5, 1)
    Cat(0.U(1.W), 127.U(8.W), raw_mantissa)   // [1, 2)
  )
  val is_root_op =
    io.opcode === LUTGenerator.OP_RSQRT.asUInt ||
    io.opcode === LUTGenerator.OP_SQRT.asUInt
  val fp2fixed_input_s1 = Mux(
    is_root_op,
    fp2fixed_input_root,
    fp2fixed_input_normalized
  )
  
  // EXP2检测溢出/下溢/极端小值（基于FP32指数）
  val exp_biased = raw_exp.asUInt
  val exp2_is_large_positive = (!sign_bit) && (exp_biased >= 134.U) && (exp_biased < 255.U)
  val exp2_is_large_negative = sign_bit && (exp_biased >= 134.U) && (exp_biased < 255.U)
  val exp2_is_extreme_small = (exp_biased < 101.U)
  
  // EXP2转定点（Q9.24）：使用fp2fixed_shifted处理指数101-133范围
  // 大值或极端小值直接输出0，其他值使用转换模块
  val exp2_fixed_unsigned = Mux(
    exp2_is_large_positive || exp2_is_large_negative || exp2_is_extreme_small,
    0.U(SFUConfig.EXP2_TOTAL_BITS.W),
    fp2fixed_shifted.io.output_bits.asUInt
  )
  
  // SIN/COS转定点：使用fp2fixed_shifted，从Q9.24截断到Q4.24
  val sincos_fixed_unsigned = Mux(
    (io.opcode === LUTGenerator.OP_SIN.asUInt) || 
    (io.opcode === LUTGenerator.OP_COS.asUInt),
    fp2fixed_shifted.io.output_bits(SFUConfig.SINCOS_TOTAL_BITS - 1, 0),
    0.U(SFUConfig.SINCOS_TOTAL_BITS.W)
  )

  // TANH利用奇函数性质，只把|x|送入[0, 8)的正半轴LUT。线性区和饱和区
  // 最终由后处理直接生成结果，这里不让无效的移位结果进入查询地址。
  val tanh_uses_lut =
    raw_exp >= SFUConfig.TANH_LINEAR_BIASED_EXP.U &&
    raw_exp < SFUConfig.TANH_SATURATION_BIASED_EXP.U
  val tanh_fixed_unsigned = Mux(
    io.opcode === LUTGenerator.OP_TANH.asUInt && tanh_uses_lut,
    fp2fixed_shifted.io.output_bits(SFUConfig.FIXED_TOTAL_BITS - 1, 0),
    0.U(SFUConfig.FIXED_TOTAL_BITS.W)
  )
  
  // ==================== Stage 1: 寄存所有信号到Stage 2 ====================
  
  val opcode_s2 = if (singleCycle) io.opcode else RegEnable(io.opcode, io.valid)
  val sign_s2 = if (singleCycle) sign_bit else RegEnable(sign_bit, io.valid)
  val raw_exp_s2 = if (singleCycle) raw_exp else RegEnable(raw_exp, io.valid)
  val original_input_s2 = if (singleCycle) input_bits else RegEnable(input_bits, io.valid)
  val is_special_s2 = if (singleCycle) is_special else RegEnable(is_special, io.valid)
  val is_zero_s2 = if (singleCycle) is_zero else RegEnable(is_zero, io.valid)
  val is_inf_s2 = if (singleCycle) is_inf else RegEnable(is_inf, io.valid)
  val is_nan_s2 = if (singleCycle) is_nan else RegEnable(is_nan, io.valid)
  val is_denorm_s2 = if (singleCycle) is_denorm else RegEnable(is_denorm, io.valid)
  val fp2fixed_input_s2 = if (singleCycle) fp2fixed_input_s1 else RegEnable(fp2fixed_input_s1, io.valid)
  val exp2_fixed_s2 = if (singleCycle) exp2_fixed_unsigned else RegEnable(exp2_fixed_unsigned, io.valid)
  val sincos_fixed_s2 = if (singleCycle) sincos_fixed_unsigned else RegEnable(sincos_fixed_unsigned, io.valid)
  val tanh_fixed_s2 = if (singleCycle) tanh_fixed_unsigned else RegEnable(tanh_fixed_unsigned, io.valid)
  val exp2_overflow_s2 =
    if (singleCycle) exp2_is_large_positive else RegEnable(exp2_is_large_positive, io.valid)
  val exp2_underflow_s2 =
    if (singleCycle) exp2_is_large_negative else RegEnable(exp2_is_large_negative, io.valid)
  val exp2_extreme_small_s2 =
    if (singleCycle) exp2_is_extreme_small else RegEnable(exp2_is_extreme_small, io.valid)
  val valid_s2 = if (singleCycle) io.valid else RegNext(io.valid, false.B)
  
  // ==================== Stage 2: 根据操作码的Range Reduction ====================
  
  // Stage 2转定点模块：处理LOG2/RCP/RSQRT/SQRT（标准范围[1,2)或[0.5,2)）
  val fp2fixed = Module(new FP32ToFixed())
  fp2fixed.io.fp_in := fp2fixed_input_s2
  val fixed_out_s2 = fp2fixed.io.fixed_out
  
  // 创建输出Bundle
  val output = Wire(new PreprocessOutput())
  output.opcode := opcode_s2
  output.sign := sign_s2
  output.original_input := original_input_s2
  output.is_special := is_special_s2
  output.is_zero := is_zero_s2
  output.is_inf := is_inf_s2
  output.is_nan := is_nan_s2
  output.is_denorm := is_denorm_s2
  output.is_negative := sign_s2
  output.norm_value := DontCare
  
  // ==================== Stage 2: 操作码分支处理 ====================
  
  // 统一处理所有操作码
  when(opcode_s2 === LUTGenerator.OP_EXP2.asUInt) {
    processEXP2(output, fixed_out_s2, exp2_fixed_s2, sign_s2, 
                exp2_overflow_s2, exp2_underflow_s2, exp2_extreme_small_s2)
  }.elsewhen(opcode_s2 === LUTGenerator.OP_SIN.asUInt) {
    processSIN(output, sincos_fixed_s2, sign_s2, raw_exp_s2)
  }.elsewhen(opcode_s2 === LUTGenerator.OP_COS.asUInt) {
    processCOS(output, sincos_fixed_s2, raw_exp_s2)
  }.elsewhen(opcode_s2 === LUTGenerator.OP_LOG2.asUInt) {
    processLOG2(output, fixed_out_s2, raw_exp_s2)
  }.elsewhen(opcode_s2 === LUTGenerator.OP_RSQRT.asUInt) {
    processRoot(output, fixed_out_s2, raw_exp_s2)
  }.elsewhen(opcode_s2 === LUTGenerator.OP_SQRT.asUInt) {
    processRoot(output, fixed_out_s2, raw_exp_s2)
  }.elsewhen(opcode_s2 === LUTGenerator.OP_RCP.asUInt) {
    processRCP(output, fixed_out_s2, raw_exp_s2)
  }.elsewhen(opcode_s2 === LUTGenerator.OP_TANH.asUInt) {
    processTANH(output, tanh_fixed_s2)
  }.otherwise {
    // 默认：直接传递
    output.exponent := 0.S
    output.intPart := 0.S
    output.norm_value := fixed_out_s2
    output.is_exp2_overflow := false.B
    output.is_exp2_underflow := false.B
    output.is_exp2_extreme_small := false.B
    output.is_sincos_extreme_small := false.B
  }
  
  // 最终寄存输出
  io.output := (if (singleCycle) output else RegEnable(output, valid_s2))
  io.valid_out := (if (singleCycle) valid_s2 else RegNext(valid_s2, false.B))
  
  // ==================== 辅助方法：各操作的Range Reduction ====================
  
  /**
   * 处理EXP2: 2^x = 2^int_part × 2^frac_part
   * frac_part ∈ [0, 1)，int_part 用于指数计算
   */
  def processEXP2(output: PreprocessOutput, fixed_out_s2: UInt, 
                  exp2_fixed_s2: UInt, sign_s2: Bool,
                  overflow: Bool, underflow: Bool, extreme_small: Bool): Unit = {
    // 处理符号：从无符号转为有符号，然后分离整数和小数部分
    val exp2_fixed_signed = Mux(sign_s2, -exp2_fixed_s2.asSInt, exp2_fixed_s2.asSInt)
    val int_part = exp2_fixed_signed >> SFUConfig.EXP2_FRAC_BITS
    val frac_part = exp2_fixed_signed - (int_part << SFUConfig.EXP2_FRAC_BITS)
    val frac_part_u = frac_part(SFUConfig.EXP2_FRAC_BITS - 1, 0).asUInt
    
    output.norm_value := Cat(0.U(SFUConfig.FIXED_INT_BITS.W), frac_part_u)
    output.intPart := int_part(8, 0).asSInt
    output.exponent := 0.S
    output.is_exp2_overflow := overflow
    output.is_exp2_underflow := underflow
    output.is_exp2_extreme_small := extreme_small
    output.is_sincos_extreme_small := false.B
  }
  
  /**
   * 处理LOG2: log2(x × 2^e) = log2(x) + e
   * 尾数规约到[1, 2)，指数单独提取
   */
  def processLOG2(output: PreprocessOutput, fixed_out_s2: UInt, raw_exp_s2: UInt): Unit = {
    val exp_biased = raw_exp_s2.asSInt
    val unbiased_exp = exp_biased - 127.S
    
    output.exponent := unbiased_exp
    output.intPart := 0.S
    output.norm_value := fixed_out_s2
    output.is_exp2_overflow := false.B
    output.is_exp2_underflow := false.B
    output.is_exp2_extreme_small := false.B
    output.is_sincos_extreme_small := false.B
  }
  
  /**
   * 处理RSQRT/SQRT公共规约：把指数调整为偶数，尾数规约到[0.5, 2)。
   * 后处理根据opcode选择指数恢复方向。
   */
  def processRoot(output: PreprocessOutput, fixed_out_s2: UInt, raw_exp_s2: UInt): Unit = {
    // 使用9位扩展避免8位有符号溢出（例如 raw_exp=254 时 254-126=128）
    val exp_biased = Cat(0.U(1.W), raw_exp_s2).asSInt
    val unbiased_exp = exp_biased - 127.S
    val exp_is_odd = ~raw_exp_s2(0)
    val adjusted_exp = Mux(exp_is_odd, unbiased_exp + 1.S, unbiased_exp)
    
    output.exponent := adjusted_exp
    output.intPart := 0.S
    output.norm_value := fixed_out_s2
    output.is_exp2_overflow := false.B
    output.is_exp2_underflow := false.B
    output.is_exp2_extreme_small := false.B
    output.is_sincos_extreme_small := false.B
  }
  
  /**
   * 处理RCP: 1/(x × 2^e) = (1/x) × 2^(-e)
   * 尾数规约到[1, 2)，指数单独提取
   */
  def processRCP(output: PreprocessOutput, fixed_out_s2: UInt, raw_exp_s2: UInt): Unit = {
    val exp_biased = raw_exp_s2.asSInt
    val unbiased_exp = exp_biased - 127.S
    
    output.exponent := unbiased_exp
    output.intPart := 0.S
    output.norm_value := fixed_out_s2
    output.is_exp2_overflow := false.B
    output.is_exp2_underflow := false.B
    output.is_exp2_extreme_small := false.B
    output.is_sincos_extreme_small := false.B
  }

  /** 处理TANH：tanh(-x) = -tanh(x)，LUT只处理|x|。 */
  def processTANH(output: PreprocessOutput, tanh_fixed_s2: UInt): Unit = {
    output.exponent := 0.S
    output.intPart := 0.S
    output.norm_value := tanh_fixed_s2
    output.is_exp2_overflow := false.B
    output.is_exp2_underflow := false.B
    output.is_exp2_extreme_small := false.B
    output.is_sincos_extreme_small := false.B
  }
  
  /**
   * 处理SIN: 象限分解，将[0, 2π)映射到LUT范围[0, π/2]
   * 根据象限选择基准角α和符号
   * 
   * 象限映射（基准角α ∈ [0, π/2]）：
   *   I:   [0, π/2)      → α = θ,           sin(θ) = sin(α)
   *   II:  [π/2, π)      → α = π - θ,       sin(θ) = sin(α)
   *   III: [π, 3π/2)     → α = θ - π,       sin(θ) = -sin(α)
   *   IV:  [3π/2, 2π)    → α = 2π - θ,      sin(θ) = -sin(α)
   */
  def processSIN(output: PreprocessOutput, theta_extended: UInt, sign_s2: Bool, raw_exp_s2: UInt): Unit = {
    // 极小值检测：exp < 101时，Q24无法准确表示，使用Taylor近似
    val is_extreme_small = raw_exp_s2 < 101.U && raw_exp_s2 > 0.U
    
    val pi_over_2 = SinCosConstants.piOver2(SFUConfig.SINCOS_TOTAL_BITS)
    val pi = SinCosConstants.pi(SFUConfig.SINCOS_TOTAL_BITS)
    val pi_3_over_2 = SinCosConstants.piTimes3Over2(SFUConfig.SINCOS_TOTAL_BITS)
    val pi_2 = SinCosConstants.piTimes2(SFUConfig.SINCOS_TOTAL_BITS)
    
    // 基准角和符号计算（简化版，无边界特殊处理）
    val (alpha_extended, sin_sign_neg) = computeSINQuadrant(
      theta_extended, pi_over_2, pi, pi_3_over_2, pi_2
    )
    
    val alpha_base = alpha_extended(SFUConfig.FIXED_TOTAL_BITS - 1, 0)
    val alpha_is_zero = alpha_base === 0.U
    
    output.exponent := 0.S
    output.intPart := 0.S
    output.norm_value := alpha_base
    output.sign := Mux(alpha_is_zero, false.B, sin_sign_neg ^ sign_s2)
    output.is_exp2_overflow := false.B
    output.is_exp2_underflow := false.B
    output.is_exp2_extreme_small := false.B
    output.is_sincos_extreme_small := is_extreme_small
  }
  
  /**
   * 处理COS: 象限分解，将[0, 2π)映射到LUT范围[0, π/2]
   * COS是偶函数，不受输入符号影响
   * 
   * 象限映射（基准角α ∈ [0, π/2]）：
   *   I:   [0, π/2)      → α = π/2 - θ,     cos(θ) = sin(α)
   *   II:  [π/2, π)      → α = θ - π/2,     cos(θ) = -sin(α)
   *   III: [π, 3π/2)     → α = 3π/2 - θ,    cos(θ) = -sin(α)
   *   IV:  [3π/2, 2π)    → α = θ - 3π/2,    cos(θ) = sin(α)
   */
  def processCOS(output: PreprocessOutput, theta_extended: UInt, raw_exp_s2: UInt): Unit = {
    // 极小值检测：exp < 101时，Q24无法准确表示，使用Taylor近似
    val is_extreme_small = raw_exp_s2 < 101.U && raw_exp_s2 > 0.U
    
    val pi_over_2 = SinCosConstants.piOver2(SFUConfig.SINCOS_TOTAL_BITS)
    val pi = SinCosConstants.pi(SFUConfig.SINCOS_TOTAL_BITS)
    val pi_3_over_2 = SinCosConstants.piTimes3Over2(SFUConfig.SINCOS_TOTAL_BITS)
    val pi_2 = SinCosConstants.piTimes2(SFUConfig.SINCOS_TOTAL_BITS)
    
    // 基准角和符号计算（简化版，无边界特殊处理）
    val (alpha_extended, cos_sign_neg) = computeCOSQuadrant(
      theta_extended, pi_over_2, pi, pi_3_over_2, pi_2
    )
    
    val alpha_base = alpha_extended(SFUConfig.FIXED_TOTAL_BITS - 1, 0)
    val alpha_is_zero = alpha_base === 0.U
    
    output.exponent := 0.S
    output.intPart := 0.S
    output.norm_value := alpha_base
    output.sign := Mux(alpha_is_zero, false.B, cos_sign_neg)
    output.is_exp2_overflow := false.B
    output.is_exp2_underflow := false.B
    output.is_exp2_extreme_small := false.B
    output.is_sincos_extreme_small := is_extreme_small
  }
  
  /**
   * SIN的象限分解：计算基准角和符号（简化版）
   * 直接根据象限进行角度变换，无边界特殊处理
   */
  def computeSINQuadrant(theta: UInt, pi_over_2: UInt, pi: UInt, 
                         pi_3_over_2: UInt, pi_2: UInt): (UInt, Bool) = {
    val alpha = Wire(UInt(SFUConfig.SINCOS_TOTAL_BITS.W))
    val sign_neg = Wire(Bool())
    
    when(theta < pi_over_2) {
      // 象限I: α = θ, 符号为正
      alpha := theta
      sign_neg := false.B
    }.elsewhen(theta < pi) {
      // 象限II: α = π - θ, 符号为正
      alpha := pi - theta
      sign_neg := false.B
    }.elsewhen(theta < pi_3_over_2) {
      // 象限III: α = θ - π, 符号为负
      alpha := theta - pi
      sign_neg := true.B
    }.otherwise {
      // 象限IV: α = 2π - θ, 符号为负
      // 对于接近2π的值，结果接近0
      alpha := pi_2 - theta
      sign_neg := true.B
    }
    
    (alpha, sign_neg)
  }
  
  /**
   * COS的象限分解：计算基准角和符号（简化版）
   * 直接根据象限进行角度变换，无边界特殊处理
   */
  def computeCOSQuadrant(theta: UInt, pi_over_2: UInt, pi: UInt, 
                         pi_3_over_2: UInt, pi_2: UInt): (UInt, Bool) = {
    val alpha = Wire(UInt(SFUConfig.SINCOS_TOTAL_BITS.W))
    val sign_neg = Wire(Bool())
    
    when(theta < pi_over_2) {
      // 象限I: α = π/2 - θ, 符号为正
      alpha := pi_over_2 - theta
      sign_neg := false.B
    }.elsewhen(theta < pi) {
      // 象限II: α = θ - π/2, 符号为负
      alpha := theta - pi_over_2
      sign_neg := true.B
    }.elsewhen(theta < pi_3_over_2) {
      // 象限III: α = 3π/2 - θ, 符号为负
      alpha := pi_3_over_2 - theta
      sign_neg := true.B
    }.otherwise {
      // 象限IV: α = θ - 3π/2, 符号为正
      alpha := theta - pi_3_over_2
      sign_neg := false.B
    }
    
    (alpha, sign_neg)
  }
}

/**
 * 预处理级：包装Preprocessor模块
 * 
 * 职责：
 * - 作为预处理阶段的顶层接口
 * - 连接上游输入和下游的插值查询模块
 */
class PreprocessStage(singleCycle: Boolean = false) extends Module {
  val io = IO(new Bundle {
    val input = Input(new RawFloatingPoint())
    val opcode = Input(UInt(3.W))
    val valid = Input(Bool())
    
    val output = Output(new PreprocessOutput())
    val valid_out = Output(Bool())
  })
  
  val preprocessor = Module(new Preprocessor(singleCycle = singleCycle))
  preprocessor.io.input := io.input
  preprocessor.io.opcode := io.opcode
  preprocessor.io.valid := io.valid
  
  io.output := preprocessor.io.output
  io.valid_out := preprocessor.io.valid_out
}
