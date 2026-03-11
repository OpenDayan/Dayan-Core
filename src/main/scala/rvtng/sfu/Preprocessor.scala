package rvtng.sfu

import chisel3._
import chisel3.util._

/**
 * 预处理阶段：Range Reduction和符号处理
 * 将任意输入规约到硬件表查询的最优域
 */

/** 预处理阶段的输出数据包 */
class PreprocessOutput extends Bundle {
  val norm_value = UInt(SFUConfig.FIXED_TOTAL_BITS.W)  // 规约后的值（定点数Q3.24）
  val opcode = UInt(3.W)            // 操作码
  val sign = Bool()                 // 符号位
  val exponent = SInt(9.W)          // 提取的指数
  val intPart = SInt(9.W)           // 整数部分（for exp2）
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
 * 预处理模块：根据操作类型进行Range Reduction
 */
class Preprocessor extends Module {
  val io = IO(new Bundle {
    // 输入
    val input = Input(new RawFloatingPoint())
    val opcode = Input(UInt(3.W))
    val valid = Input(Bool())
    
    // 输出
    val output = Output(new PreprocessOutput())
    val valid_out = Output(Bool())
  })
  
  val input_bits = io.input.bits
  val sign_bit = io.input.sign()
  val raw_exp = io.input.exponent()
  val raw_mantissa = io.input.mantissa()
  
  // 检测特殊值
  val is_zero = io.input.isZero()
  val is_inf = io.input.isInf()
  val is_nan = io.input.isNaN()
  val is_denorm = io.input.isDenorm()
  val is_special = is_zero || is_inf || is_nan || is_denorm
  
  // FP32到定点转换器（复用Interpolation中的模块）
  val fp2fixed = Module(new FP32ToFixed())
  fp2fixed.io.fp_in := DontCare  // 默认值，各分支会覆盖
  
  // 创建输出Bundle
  val output = Wire(new PreprocessOutput())
  output.opcode := io.opcode
  output.sign := sign_bit
  output.original_input := input_bits
  output.is_special := is_special
  output.is_zero := is_zero
  output.is_inf := is_inf
  output.is_nan := is_nan
  output.is_denorm := is_denorm
  output.is_negative := sign_bit
  output.norm_value := DontCare  // 默认值，各分支会覆盖
  
  // 基于操作码的多路选择
  when(io.opcode === LUTGenerator.OP_LOG2.asUInt) {
    // LOG2: 提取指数和尾数，规约到[1, 2)
    // 数学原理：log2(x * 2^e) = log2(x) + e
    // 支持全范围 (0, +∞)，任意正数通过指数分解实现
    val exp_biased = raw_exp.asSInt
    val unbiased_exp = exp_biased - 127.S
    
    // 创建规范化的尾数为[1, 2)形式: 1.mantissa
    val norm_mantissa_fp = Cat(0.U(1.W), 127.U(8.W), raw_mantissa)  // 指数=127，值在[1,2)
    
    // 转换为定点数
    fp2fixed.io.fp_in := norm_mantissa_fp
    
    output.exponent := unbiased_exp
    output.intPart := 0.S
    output.norm_value := fp2fixed.io.fixed_out
    output.is_exp2_overflow := false.B
    output.is_exp2_underflow := false.B
    output.is_exp2_extreme_small := false.B
    
  }.elsewhen(io.opcode === LUTGenerator.OP_EXP2.asUInt) {
    // EXP2: 使用专用 Q9.24 定点格式进行整数/小数分离
    // 优化方案：直接转换 + 自然分离，无需 +1/-1 技巧
    // 原理：2^x = 2^int_part × 2^frac_part，其中 frac_part ∈ [0, 1)
    
    // 步骤 0: 快速溢出/下溢检测（基于 FP32 指数位）
    // raw_exp是UInt(8.W)，范围0-255，保持为UInt进行比较
    val exp_biased = raw_exp  // UInt(8.W)
    
    // 注意：排除 NaN/Inf（exp=255）的影响
    // 溢出检测：通过 FP32 指数位判断 x ≥ 128
    // x = 128 时，FP32.exp = 127 + 7 = 134
    // x 的 FP32 表示：exp ≥ 134 但 exp < 255 意味着 128 ≤ |x| < Inf
    val is_large_positive = (!sign_bit) && (exp_biased >= 134.U) && (exp_biased < 255.U)  // x ≥ 128 → Overflow
    val is_large_negative = sign_bit && (exp_biased >= 134.U) && (exp_biased < 255.U)      // x ≤ -128 → Underflow
    
    // 优化：当指数很小时（exp < 101），右移会超过25位，结果为0
    // exp < 101 对应 shift_amt < -25，此时 mantissa_sig >> right_shift = 0
    // 提前检测，避免进入复杂的移位器路径
    // 注意：必须排除overflow/underflow的情况
    val is_extreme_small = (exp_biased < 101.U) 
    
    // 步骤 1: FP32 → Q9.24 转换
    // 公式：fixed_val = x × 2^24 = 1.mantissa × 2^(exp-127) × 2^24
    //                             = mantissa_sig × 2^(exp-126)
    val mantissa_sig = Cat(1.U(1.W), raw_mantissa)  // 1.mantissa 作为 24 位整数
    val shift_amt = exp_biased.zext - 126.S  // 转为SInt进行带符号运算
    
    val fixed_unsigned = Wire(UInt(SFUConfig.EXP2_TOTAL_BITS.W))
    when(is_large_positive || is_large_negative || is_extreme_small) {
      // 溢出/下溢/极端小值情况，转换结果无意义，设为0避免硬件浪费
      fixed_unsigned := 0.U
    }.elsewhen(shift_amt >= 0.S) {
      // 左移（正指数）
      fixed_unsigned := (mantissa_sig << shift_amt.asUInt).pad(SFUConfig.EXP2_TOTAL_BITS)
    }.otherwise {
      // 右移（负指数）
      // 此时 shift_amt ∈ [-25, -1]，可以直接移位，无需Mux限制
      val right_shift = (-shift_amt).asUInt
      fixed_unsigned := (mantissa_sig >> right_shift).pad(SFUConfig.EXP2_TOTAL_BITS)
    }
    
    // 应用符号（二补数）
    val fixed_signed = Mux(sign_bit, -fixed_unsigned.asSInt, fixed_unsigned.asSInt)
    
    // 步骤 2: 分离整数和小数部分
    // 使用算术右移自动处理符号（向下取整）
    val int_part = fixed_signed >> SFUConfig.EXP2_FRAC_BITS  // SInt(9.W)
    val frac_part = fixed_signed - (int_part << SFUConfig.EXP2_FRAC_BITS)  // 始终非负
    
    // 提取小数部分的低 24 位（保证为非负数）
    val frac_part_u = frac_part(SFUConfig.EXP2_FRAC_BITS - 1, 0).asUInt  // UInt(24.W)
    
    // 步骤 3: 转换为 Q3.24 格式以匹配下游 LUT 查询模块
    // LUT 期望输入范围 [0, 1)，现在 frac_part 正好在此范围内
    output.norm_value := Cat(0.U(SFUConfig.FIXED_INT_BITS.W), frac_part_u)  // Q3.24
    
    // 步骤 4: 设置溢出/下溢/极端小值标志供后处理使用
    output.is_exp2_overflow := is_large_positive
    output.is_exp2_underflow := is_large_negative
    output.is_exp2_extreme_small := is_extreme_small
    
    // 步骤 5: 输出整数部分（仅用于正常范围）
    output.intPart := int_part(8, 0).asSInt  // 正常范围，取低 9 位
    output.exponent := 0.S
    
  }.elsewhen(io.opcode === LUTGenerator.OP_SIN.asUInt) {
    // SIN: 使用象限分解将[0, 2π)映射到LUT范围[0, π/2]
    // 
    // 象限总结（基准角α ∈ [0, π/2]）：
    //   I:   [0, π/2)      → α = θ,           sin(θ) = sin(α)
    //   II:  [π/2, π)      → α = π - θ,       sin(θ) = sin(α)
    //   III: [π, 3π/2)     → α = θ - π,       sin(θ) = -sin(α)
    //   IV:  [3π/2, 2π)    → α = 2π - θ,      sin(θ) = -sin(α)
    
    // 使用SFUConfig中预计算的常数（Q(n+1).m格式）
    val pi_over_2 = SFUConfig.PI_OVER_2_SCALED.U(SFUConfig.SINCOS_TOTAL_BITS.W)
    val pi = SFUConfig.PI_SCALED.U(SFUConfig.SINCOS_TOTAL_BITS.W)
    val pi_3_over_2 = SFUConfig.PI_3_OVER_2_SCALED.U(SFUConfig.SINCOS_TOTAL_BITS.W)
    val pi_2 = SFUConfig.PI_2_SCALED.U(SFUConfig.SINCOS_TOTAL_BITS.W)
    
    // 边界容差值（可配置）
    val boundary_eps = SFUConfig.SINCOS_BOUNDARY_EPS.U(SFUConfig.SINCOS_TOTAL_BITS.W)
    
    // 取输入绝对值进行Range Reduction
    // 符号单独处理: sin(-x) = -sin(x)
    val input_abs = Cat(0.U(1.W), input_bits(30, 0))
    // 非规约数对sincos直接视作0
    
    // 使用SIN/COS专用转换器（输出Q(n+1).m格式）
    val fp2fixed_sincos = Module(new FP32ToFixedSinCos())
    fp2fixed_sincos.io.fp_in := Mux(is_denorm, 0.U(32.W), input_abs)
    val theta_extended = fp2fixed_sincos.io.fixed_out
    
    // 检测特殊边界点，使用更宽的容差确保捕获边界
    val near_pi_over_2 = (theta_extended >= (pi_over_2 - boundary_eps)) && 
                         (theta_extended <= (pi_over_2 + boundary_eps))
    val near_pi = (theta_extended >= (pi - boundary_eps)) && 
                  (theta_extended <= (pi + boundary_eps))
    val near_3pi_over_2 = (theta_extended >= (pi_3_over_2 - boundary_eps)) && 
                          (theta_extended <= (pi_3_over_2 + boundary_eps))
    val near_2pi = theta_extended >= (pi_2 - boundary_eps)
    
    // 计算基准角α（Q(n+1).m格式）
    val alpha_extended = Wire(UInt(SFUConfig.SINCOS_TOTAL_BITS.W))
    val sin_sign_neg = Wire(Bool())
    
    when(near_pi) {
      // 边界点 π: sin(π) = 0，直接输出0而不是计算sin(epsilon)
      alpha_extended := 0.U
      sin_sign_neg := false.B
    }.elsewhen(near_pi_over_2) {
      // 边界点 π/2: sin(π/2) = 1.0，使用最大α
      alpha_extended := pi_over_2 - 1.U
      sin_sign_neg := false.B
    }.elsewhen(near_3pi_over_2) {
      // 边界点 3π/2: sin(3π/2) = -1.0
      alpha_extended := pi_over_2 - 1.U
      sin_sign_neg := true.B
    }.elsewhen(near_2pi) {
      // 接近或超过2π: sin(2π) = 0
      alpha_extended := 0.U
      sin_sign_neg := false.B
    }.elsewhen(theta_extended < pi_over_2) {
      // 象限I: α = θ, 符号为正
      alpha_extended := theta_extended
      sin_sign_neg := false.B
    }.elsewhen(theta_extended < pi) {
      // 象限II: α = π - θ, 符号为正
      alpha_extended := pi - theta_extended
      sin_sign_neg := false.B
    }.elsewhen(theta_extended < pi_3_over_2) {
      // 象限III: α = θ - π, 符号为负
      alpha_extended := theta_extended - pi
      sin_sign_neg := true.B
    }.otherwise {
      // 象限IV: α = 2π - θ, 符号为负
      alpha_extended := pi_2 - theta_extended
      sin_sign_neg := true.B
    }
    
    // 将α截断回Q(n).m格式（用于LUT查询）
    val alpha_base = alpha_extended(SFUConfig.FIXED_TOTAL_BITS - 1, 0)
    
    output.exponent := 0.S
    output.intPart := 0.S
    output.norm_value := alpha_base
    // 当alpha为0或输入为非规约数时强制输出+0，避免出现-0
    val alpha_is_zero = alpha_base === 0.U
    output.sign := Mux(alpha_is_zero || is_denorm, false.B, sin_sign_neg ^ sign_bit)
    output.is_exp2_overflow := false.B
    output.is_exp2_underflow := false.B
    output.is_exp2_extreme_small := false.B
    
  }.elsewhen(io.opcode === LUTGenerator.OP_COS.asUInt) {
    // COS: 使用象限分解将[0, 2π)映射到LUT范围[0, π/2]
    // 
    // 象限总结（基准角α ∈ [0, π/2]）：
    //   I:   [0, π/2)      → α = π/2 - θ,     cos(θ) = sin(α)
    //   II:  [π/2, π)      → α = θ - π/2,     cos(θ) = -sin(α)
    //   III: [π, 3π/2)     → α = 3π/2 - θ,    cos(θ) = -sin(α)
    //   IV:  [3π/2, 2π)    → α = θ - 3π/2,    cos(θ) = sin(α)
    
    // 使用SFUConfig中预计算的常数（Q(n+1).m格式）
    val pi_over_2 = SFUConfig.PI_OVER_2_SCALED.U(SFUConfig.SINCOS_TOTAL_BITS.W)
    val pi = SFUConfig.PI_SCALED.U(SFUConfig.SINCOS_TOTAL_BITS.W)
    val pi_3_over_2 = SFUConfig.PI_3_OVER_2_SCALED.U(SFUConfig.SINCOS_TOTAL_BITS.W)
    val pi_2 = SFUConfig.PI_2_SCALED.U(SFUConfig.SINCOS_TOTAL_BITS.W)
    
    // 边界容差值（可配置）
    val boundary_eps = SFUConfig.SINCOS_BOUNDARY_EPS.U(SFUConfig.SINCOS_TOTAL_BITS.W)
    
    // COS: 取绝对值 (cos(-x) = cos(x))
    val input_abs = Cat(0.U(1.W), input_bits(30, 0))
    // 非规约数对sincos直接视作0
    
    // 使用SIN/COS专用转换器（输出Q(n+1).m格式）
    val fp2fixed_sincos = Module(new FP32ToFixedSinCos())
    fp2fixed_sincos.io.fp_in := Mux(is_denorm, 0.U(32.W), input_abs)
    val theta_extended = fp2fixed_sincos.io.fixed_out
    
    // 检测特殊边界点
    val near_0 = theta_extended <= boundary_eps
    val near_pi_over_2 = (theta_extended >= (pi_over_2 - boundary_eps)) && 
                         (theta_extended <= (pi_over_2 + boundary_eps))
    val near_pi = (theta_extended >= (pi - boundary_eps)) && 
                  (theta_extended <= (pi + boundary_eps))
    val near_3pi_over_2 = (theta_extended >= (pi_3_over_2 - boundary_eps)) && 
                          (theta_extended <= (pi_3_over_2 + boundary_eps))
    val near_2pi = theta_extended >= (pi_2 - boundary_eps)
    
    // 计算基准角α（Q(n+1).m格式）
    val alpha_extended = Wire(UInt(SFUConfig.SINCOS_TOTAL_BITS.W))
    val cos_sign_neg = Wire(Bool())
    
    when(near_0 || near_2pi) {
      // cos(0) = cos(2π) = 1.0，使用最大α
      alpha_extended := pi_over_2 - 1.U
      cos_sign_neg := false.B
    }.elsewhen(near_pi_over_2) {
      // cos(π/2) = 0，直接输出0
      alpha_extended := 0.U
      cos_sign_neg := false.B
    }.elsewhen(near_pi) {
      // cos(π) = -1.0
      alpha_extended := pi_over_2 - 1.U
      cos_sign_neg := true.B
    }.elsewhen(near_3pi_over_2) {
      // cos(3π/2) = 0
      alpha_extended := 0.U
      cos_sign_neg := false.B
    }.elsewhen(theta_extended < pi_over_2) {
      // 象限I: α = π/2 - θ, 符号为正
      alpha_extended := pi_over_2 - theta_extended
      cos_sign_neg := false.B
    }.elsewhen(theta_extended < pi) {
      // 象限II: α = θ - π/2, 符号为负
      alpha_extended := theta_extended - pi_over_2
      cos_sign_neg := true.B
    }.elsewhen(theta_extended < pi_3_over_2) {
      // 象限III: α = 3π/2 - θ, 符号为负
      alpha_extended := pi_3_over_2 - theta_extended
      cos_sign_neg := true.B
    }.otherwise {
      // 象限IV: α = θ - 3π/2, 符号为正
      alpha_extended := theta_extended - pi_3_over_2
      cos_sign_neg := false.B
    }
    
    // 将α截断回Q(n).m格式（用于LUT查询）
    val alpha_base = alpha_extended(SFUConfig.FIXED_TOTAL_BITS - 1, 0)
    
    output.exponent := 0.S
    output.intPart := 0.S
    output.norm_value := alpha_base
    // 当alpha为0或输入为非规约数时强制输出+0，避免出现-0
    val alpha_is_zero = alpha_base === 0.U
    output.sign := Mux(alpha_is_zero || is_denorm, false.B, cos_sign_neg)
    output.is_exp2_overflow := false.B
    output.is_exp2_underflow := false.B
    output.is_exp2_extreme_small := false.B
    
  }.elsewhen(io.opcode === LUTGenerator.OP_RSQRT.asUInt) {
    // RSQRT: 1/sqrt(x)
    // 数学原理：rsqrt(x * 2^e) = 1/sqrt(x) * 2^(-e/2)
    // 支持全范围 (0, +∞)，通过指数奇偶处理实现
    // 插值范围：[0.5, 2)
    // 当指数为奇数时：x * 2^e = (x/2) * 2^(e+1)，将尾数/2，指数+1变为偶数
    
    val exp_biased = raw_exp.asSInt
    val unbiased_exp = exp_biased - 127.S
    
    // 如果指数是奇数，将尾数/2（即设置为[0.5,1)），指数+1（变为偶数）
    val exp_is_odd = unbiased_exp(0)
    val adjusted_exp = Mux(exp_is_odd, unbiased_exp + 1.S, unbiased_exp)
    
    // 尾数规约：
    // - 奇数指数：[0.5, 1) (exp=126，相当于尾数/2)
    // - 偶数指数：[1, 2) (exp=127)
    val norm_mantissa_fp = Mux(exp_is_odd,
      Cat(0.U(1.W), 126.U(8.W), raw_mantissa),  // [0.5, 1) 如果是奇数
      Cat(0.U(1.W), 127.U(8.W), raw_mantissa)   // [1, 2) 如果是偶数
    )
    
    // 转换为定点数
    fp2fixed.io.fp_in := norm_mantissa_fp
    
    output.exponent := adjusted_exp
    output.intPart := 0.S
    output.norm_value := fp2fixed.io.fixed_out
    output.is_exp2_overflow := false.B
    output.is_exp2_underflow := false.B
    output.is_exp2_extreme_small := false.B
    
  }.elsewhen(io.opcode === LUTGenerator.OP_RCP.asUInt) {
    // RCP: 1/x
    // 数学原理：1/(x * 2^e) = (1/x) * 2^(-e)
    // 支持全范围 (-∞, +∞) \ {0}，任意非零实数通过指数分解实现
    
    val exp_biased = raw_exp.asSInt
    val unbiased_exp = exp_biased - 127.S
    
    // 尾数规约到[1, 2)
    val norm_mantissa_fp = Cat(0.U(1.W), 127.U(8.W), raw_mantissa)
    
    // 转换为定点数
    fp2fixed.io.fp_in := norm_mantissa_fp
    
    output.exponent := unbiased_exp
    output.intPart := 0.S
    output.norm_value := fp2fixed.io.fixed_out
    output.is_exp2_overflow := false.B
    output.is_exp2_underflow := false.B
    output.is_exp2_extreme_small := false.B
    
  }.otherwise {
    // 默认：直接传递（转换为定点数）
    fp2fixed.io.fp_in := input_bits
    
    output.exponent := 0.S
    output.intPart := 0.S
    output.norm_value := fp2fixed.io.fixed_out
    output.is_exp2_overflow := false.B
    output.is_exp2_underflow := false.B
    output.is_exp2_extreme_small := false.B
  }
  
  // 寄存输出
  io.output := RegNext(output)
  io.valid_out := RegNext(io.valid)
}

/**
 * 预处理级：包装Preprocessor模块
 */
class PreprocessStage extends Module {
  val io = IO(new Bundle {
    val input = Input(new RawFloatingPoint())
    val opcode = Input(UInt(3.W))
    val valid = Input(Bool())
    
    val output = Output(new PreprocessOutput())
    val valid_out = Output(Bool())
  })
  
  val preprocessor = Module(new Preprocessor())
  preprocessor.io.input := io.input
  preprocessor.io.opcode := io.opcode
  preprocessor.io.valid := io.valid
  
  io.output := preprocessor.io.output
  io.valid_out := preprocessor.io.valid_out
}
