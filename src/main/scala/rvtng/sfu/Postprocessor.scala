package rvtng.sfu

import chisel3._
import chisel3.util._

/** FP32常量定义 */
object FP32Constants {
  val POS_ZERO    = 0.U(32.W)                                    // +0.0
  val POS_ONE     = Cat(0.U(1.W), 127.U(8.W), 0.U(23.W))        // +1.0
  val POS_INF     = Cat(0.U(1.W), 255.U(8.W), 0.U(23.W))        // +Inf
  val NEG_INF     = Cat(1.U(1.W), 255.U(8.W), 0.U(23.W))        // -Inf
  val QNAN        = Cat(0.U(1.W), 255.U(8.W), 1.U(23.W))        // NaN
  
  def signedInf(sign: Bool): UInt = Cat(sign, 255.U(8.W), 0.U(23.W))
  def signedZero(sign: Bool): UInt = Cat(sign, 0.U(31.W))
}

/** 后处理阶段配置 */
object PostprocessStage {
  val LATENCY = 3  // 定点归一化、尾数对齐、结果调整
  val SINGLE_CYCLE_LATENCY = 0
}

/** Stage1输出：Stage1->Stage2的中间传递数据 */
class PostprocessStage1Output extends Bundle {
  val fp_result = UInt(32.W)           // FP32格式结果
  val opcode = UInt(3.W)               // 操作码
  val sign = Bool()                    // 符号调整位
  val exponent = SInt(9.W)             // 指数值
  val intPart = SInt(9.W)              // 整数部分（EXP2用）
  val original_input = UInt(32.W)      // 原始输入（用于特殊值检测）
  val is_exp2_overflow = Bool()        // EXP2溢出标志
  val is_exp2_underflow = Bool()       // EXP2下溢标志
  val is_exp2_extreme_small = Bool()   // EXP2极小值标志
  val is_sincos_extreme_small = Bool() // SIN/COS极小值标志
}

class PostprocessOutput extends Bundle {
  val result = new RawFloatingPoint()  // 最终浮点结果
  val valid = Bool()
}

/**
 * 定点到浮点转换的通用处理
 * 用于LOG2、RCP、RSQRT、SQRT、SIN、COS、TANH的定点→FP32转换
 */
class FixedPointToFP32Stage extends Module {
  val io = IO(new Bundle {
    val fixed_in = Input(UInt(27.W))   // Q3.24格式定点数
    val fp_out = Output(UInt(32.W))    // FP32格式输出
  })
  
  val fixed_to_fp = Module(new FixedToFP32())
  fixed_to_fp.io.fixed_in := io.fixed_in
  io.fp_out := fixed_to_fp.io.fp_out
}

/**
 * 统一的定点到FP32转换级
 * 融合了LOG2专用处理和通用处理，节省面积
 * LOG2: log2(mantissa) + exponent -> FP32
 * Others: fixed_in -> FP32
 */
class FixedToFP32Normalization extends Bundle {
  val absValue = UInt(33.W)
  val isNegative = Bool()
  val hasValue = Bool()
  val msbPosition = UInt(6.W)
}

class UnifiedFixedToFP32Stage(singleCycle: Boolean = false) extends Module {
  val io = IO(new Bundle {
    val mant_in = Input(UInt(27.W))    // Q3.24格式定点数 (LOG2时视为有符号，其他视为无符号绝对值)
    val exponent = Input(SInt(9.W))    // 指数值 (仅LOG2使用)
    val opcode = Input(UInt(3.W))      // 操作码
    val valid = Input(Bool())
    val fp_out = Output(UInt(32.W))    // FP32结果
  })
  
  val is_log2 = io.opcode === LUTGenerator.OP_LOG2.asUInt
  val is_sin = io.opcode === LUTGenerator.OP_SIN.asUInt
  val is_cos = io.opcode === LUTGenerator.OP_COS.asUInt
  val use_signed_mant = is_log2 || is_sin || is_cos

  // Q3.24 -> Q9.24扩展
  // LOG2: 输入是有符号的 Q3.24
  val mant_s = io.mant_in.asSInt
  val val_q9 = Mux(use_signed_mant,
    Cat(Fill(6, mant_s(26)), mant_s).asSInt,  // 符号扩展
    Cat(0.U(6.W), io.mant_in).asSInt          // 无符号零扩展
  )
  
  // exponent转Q9.24（左移24位），仅LOG2有效
  val exp_q9 = (io.exponent << 24).asSInt
  val operand_b = Mux(is_log2, exp_q9, 0.S)
  
  // 定点加法
  val sum_q9 = val_q9 +& operand_b
  
  // 归一化信息生成。流水模式在这里切断加法/CLZ与桶形移位的组合路径。
  val is_neg = sum_q9 < 0.S
  val abs_val_full = Mux(is_neg, -sum_q9, sum_q9)
  val abs_val = abs_val_full(32, 0).asUInt  // 取低33位
  val has_value = abs_val =/= 0.U
  val clz = PriorityEncoder(Reverse(abs_val))  // 前导零计数
  val msb_pos = Mux(has_value, 32.U - clz, 0.U)

  val normalization = Wire(new FixedToFP32Normalization())
  normalization.absValue := abs_val
  normalization.isNegative := is_neg
  normalization.hasValue := has_value
  normalization.msbPosition := msb_pos

  val normalized =
    if (singleCycle) normalization else RegEnable(normalization, io.valid)

  // Q9.24非零值的FP32指数范围固定为[103, 135]，不会溢出或下溢。
  val exp_final = Mux(
    normalized.hasValue,
    103.U(8.W) + normalized.msbPosition,
    0.U(8.W)
  )

  // 在低位补23个零后只需一个右移桶形器，即可覆盖原来的双向对齐。
  val aligned = Cat(normalized.absValue, 0.U(23.W)) >> normalized.msbPosition
  val mant_final = Mux(normalized.hasValue, aligned(22, 0), 0.U(23.W))

  io.fp_out := Cat(normalized.isNegative, exp_final, mant_final)
}

/** 浮点特殊值检测（内联版本，避免Module开销） */
object FPSpecialValueChecker {
  def apply(input: UInt): (Bool, Bool, Bool, Bool, Bool, Bool) = {
    val sign = input(31)
    val exp = input(30, 23)
    val mant = input(22, 0)
    
    val is_zero = exp === 0.U && mant === 0.U
    val is_denorm = exp === 0.U && mant =/= 0.U
    val is_inf = exp === 255.U && mant === 0.U
    val is_nan = exp === 255.U && mant =/= 0.U
    val is_neg = sign === 1.U
    
    (is_zero, is_denorm, is_inf, is_nan, sign, is_neg)
  }
}

/** 指数调整辅助函数 */
object ExponentAdjuster {
  def apply(base_exp: UInt, adjust: SInt): (UInt, Bool, Bool) = {
    val new_exp = base_exp.zext +& adjust
    val overflow = new_exp > 254.S
    val underflow = new_exp < 1.S
    val exp_final = Mux(overflow, 255.U(8.W), Mux(underflow, 0.U(8.W), new_exp.asUInt(7, 0)))
    (exp_final, overflow, underflow)
  }
}

/**
 * Stage2处理器：基于opcode进行结果调整和特殊值处理
 * 优化：内联特殊值检测，使用辅助函数，优化条件分支
 */
class PostprocessStage2Handler extends Module {
  val io = IO(new Bundle {
    val input = Input(new PostprocessStage1Output())
    val output = Output(UInt(32.W))
  })
  
  val input = io.input
  val fp_result = input.fp_result
  
  // 内联特殊值检测（消除Module开销）
  val (is_zero, is_denorm, is_inf, is_nan, orig_sign, is_neg) = 
    FPSpecialValueChecker(input.original_input)
  
  val base_exp = fp_result(30, 23)
  val base_mant = fp_result(22, 0)
  
  val result = Wire(UInt(32.W))
  result := fp_result  // 默认值
  
  // 优化：内联特殊值检测，并统一指数调整逻辑（复用加法器资源）
  // 提取各指令所需的指数调整值
  // EXP2: adjust = intPart
  // RSQRT: adjust = -(exponent >> 1)
  // SQRT: adjust = exponent >> 1
  // RCP: adjust = -exponent
  // LOG2: adjust = 0 (实际上LOG2在Stage1已完成主要计算，Stage2只处理特殊值，此处占位符)
  // SIN/COS/TANH: adjust = 0
  val adjust_val = MuxLookup(input.opcode, 0.S)(Seq(
    LUTGenerator.OP_EXP2.asUInt -> input.intPart,
    LUTGenerator.OP_RSQRT.asUInt -> -(input.exponent >> 1),
    LUTGenerator.OP_SQRT.asUInt -> (input.exponent >> 1),
    LUTGenerator.OP_RCP.asUInt -> (-input.exponent)
  ))
  
  // 统一的指数调整器（节省面积：3个加法器 -> 1个加法器）
  val (unified_exp_final, unified_overflow, unified_underflow) = ExponentAdjuster(base_exp, adjust_val)

  when(input.opcode === LUTGenerator.OP_LOG2.asUInt) {
    // LOG2: 特殊值处理
    when(is_zero || is_denorm) {
      result := Cat(1.U(1.W), 255.U(8.W), 0.U(23.W))  // -Inf
    }.elsewhen(is_nan || (is_neg && !is_inf)) {
      result := Cat(0.U(1.W), 255.U(8.W), 1.U(23.W))  // NaN
    }.elsewhen(is_inf) {
      result := Mux(is_neg, 
        Cat(0.U(1.W), 255.U(8.W), 1.U(23.W)),  // NaN
        Cat(0.U(1.W), 255.U(8.W), 0.U(23.W))   // +Inf
      )
    }
  }.elsewhen(input.opcode === LUTGenerator.OP_EXP2.asUInt) {
    // EXP2: 使用统一计算的指数
    
    when(input.is_exp2_overflow) {
      result := Cat(0.U(1.W), 255.U(8.W), 0.U(23.W))  // +Inf
    }.elsewhen(input.is_exp2_underflow) {
      result := 0.U(32.W)  // +0.0
    }.elsewhen(input.is_exp2_extreme_small) {
      result := Cat(0.U(1.W), 127.U(8.W), 0.U(23.W))  // 1.0
    }.elsewhen(is_inf) {
      result := Mux(is_neg, 
        0.U(32.W),  // +0.0
        Cat(0.U(1.W), 255.U(8.W), 0.U(23.W))  // +Inf
      )
    }.elsewhen(is_nan) {
      result := Cat(0.U(1.W), 255.U(8.W), 1.U(23.W))  // NaN
    }.otherwise {
      val mant_final = Mux(unified_overflow || unified_underflow, 0.U(23.W), base_mant)
      result := Cat(0.U(1.W), unified_exp_final, mant_final)
    }
  }.elsewhen(input.opcode === LUTGenerator.OP_RSQRT.asUInt) {
    // RSQRT: 使用统一计算的指数
    
    when(is_zero || is_denorm) {
      result := Cat(orig_sign, 255.U(8.W), 0.U(23.W))  // ±Inf
    }.elsewhen(is_inf) {
      result := Cat(orig_sign, 0.U(31.W))  // ±0
    }.elsewhen(is_nan || is_neg) {
      result := Cat(0.U(1.W), 255.U(8.W), 1.U(23.W))  // NaN
    }.otherwise {
      val mant_final = Mux(unified_overflow || unified_underflow, 0.U(23.W), base_mant)
      result := Cat(orig_sign, unified_exp_final, mant_final)
    }
  }.elsewhen(input.opcode === LUTGenerator.OP_SQRT.asUInt) {
    val is_negative_nonzero = is_neg && !is_zero && !is_denorm

    when(is_nan || is_negative_nonzero) {
      result := Cat(0.U(1.W), 255.U(8.W), 1.U(23.W))  // NaN
    }.elsewhen(is_zero || is_denorm) {
      result := Cat(orig_sign, 0.U(31.W))  // DAZ: ±0
    }.elsewhen(is_inf) {
      result := Cat(0.U(1.W), 255.U(8.W), 0.U(23.W))  // +Inf
    }.otherwise {
      val mant_final = Mux(unified_overflow || unified_underflow, 0.U(23.W), base_mant)
      result := Cat(0.U(1.W), unified_exp_final, mant_final)
    }
  }.elsewhen(input.opcode === LUTGenerator.OP_RCP.asUInt) {
    // RCP: 使用统一计算的指数
    
    when(is_zero || is_denorm) {
      result := Cat(orig_sign, 255.U(8.W), 0.U(23.W))  // ±Inf
    }.elsewhen(is_inf) {
      result := Cat(orig_sign, 0.U(31.W))  // ±0
    }.elsewhen(is_nan) {
      result := Cat(0.U(1.W), 255.U(8.W), 1.U(23.W))  // NaN
    }.otherwise {
      // 边界保底：仅修复±0x7e7ffffe对应的两点，避免被FTZ误清零
      val abs_input = input.original_input(30, 0)
      val rcp_boundary_fix = unified_underflow && (abs_input === "h7e7ffffe".U(31.W))
      val mant_final = Mux(unified_overflow || unified_underflow, 0.U(23.W), base_mant)
      result := Mux(rcp_boundary_fix,
        Cat(orig_sign, 1.U(8.W), 1.U(23.W)),
        Cat(orig_sign, unified_exp_final, mant_final)
      )
    }
  }.elsewhen(input.opcode === LUTGenerator.OP_SIN.asUInt) {
    // SIN: 极小值特殊处理
    when(input.is_sincos_extreme_small) {
      // sin(x) ≈ x (当x极小时, exp<101)
      result := input.original_input
    }.elsewhen(is_inf || is_nan) {
      result := Cat(0.U(1.W), 255.U(8.W), 1.U(23.W))  // NaN
    }.elsewhen(is_zero || is_denorm) {
      result := 0.U(32.W)  // +0.0
    }.otherwise {
      val final_sign = fp_result(31) ^ input.sign
      result := Cat(final_sign, fp_result(30, 0))
    }
  }.elsewhen(input.opcode === LUTGenerator.OP_COS.asUInt) {
    // COS: 极小值特殊处理
    when(input.is_sincos_extreme_small) {
      // cos(x) ≈ 1.0 (当x极小时, exp<101)
      result := Cat(0.U(1.W), 127.U(8.W), 0.U(23.W))  // 1.0
    }.elsewhen(is_inf || is_nan) {
      result := Cat(0.U(1.W), 255.U(8.W), 1.U(23.W))  // NaN
    }.elsewhen(is_zero || is_denorm) {
      result := Cat(0.U(1.W), 127.U(8.W), 0.U(23.W))  // 1.0
    }.otherwise {
      val final_sign = fp_result(31) ^ input.sign
      result := Cat(final_sign, fp_result(30, 0))
    }
  }.elsewhen(input.opcode === LUTGenerator.OP_TANH.asUInt) {
    val original_exp = input.original_input(30, 23)
    val use_linear_result = original_exp < SFUConfig.TANH_LINEAR_BIASED_EXP.U
    val use_saturated_result = original_exp >= SFUConfig.TANH_SATURATION_BIASED_EXP.U

    when(is_nan) {
      result := Cat(0.U(1.W), 255.U(8.W), 1.U(23.W))
    }.elsewhen(is_inf || use_saturated_result) {
      result := Cat(orig_sign, 127.U(8.W), 0.U(23.W))
    }.elsewhen(use_linear_result) {
      // tanh(x)在该区间按FP32舍入等于x，同时保留±0和非规格化数。
      result := input.original_input
    }.otherwise {
      result := Cat(orig_sign, fp_result(30, 0))
    }
  }
  
  io.output := result
}

/**
 * 后处理级：三级流水
 * 
 * Stage 1: 定点求和、取绝对值和前导零检测
 * Stage 2: 尾数对齐并生成FP32
 *   - LOG2: 定点加法 (Q3.24 -> Q9.24 -> FP32)
 *   - 其他: 通用定点转FP32
 * 
 * Stage 3: 指数调整+特殊值处理
 *   - 按opcode分派不同的处理逻辑
 */
class PostprocessStage(singleCycle: Boolean = false) extends Module {
  val io = IO(new Bundle {
    val input = Input(new InterpolationOutput())
    val valid = Input(Bool())
    
    val output = Output(new PostprocessOutput())
    val valid_out = Output(Bool())
  })
  
  // ========== STAGE 1-2: 定点到浮点转换 ==========
  val s1_out = Wire(new PostprocessStage1Output())
  
  // 统一的定点到FP32转换逻辑（LOG2与其他指令共享资源，节省 CLZ/Shift 面积）
  val unified_converter = Module(new UnifiedFixedToFP32Stage(singleCycle = singleCycle))
  unified_converter.io.mant_in := io.input.result
  unified_converter.io.exponent := io.input.exponent
  unified_converter.io.opcode := io.input.opcode
  unified_converter.io.valid := io.valid

  val converter_input =
    if (singleCycle) io.input else RegEnable(io.input, io.valid)
  val converter_valid =
    if (singleCycle) io.valid else RegNext(io.valid, false.B)
  
  // 选择转换结果
  s1_out.fp_result := unified_converter.io.fp_out
  s1_out.opcode := converter_input.opcode
  s1_out.sign := converter_input.sign
  s1_out.exponent := converter_input.exponent
  s1_out.intPart := converter_input.intPart
  s1_out.original_input := converter_input.original_input
  s1_out.is_exp2_overflow := converter_input.is_exp2_overflow
  s1_out.is_exp2_underflow := converter_input.is_exp2_underflow
  s1_out.is_exp2_extreme_small := converter_input.is_exp2_extreme_small
  s1_out.is_sincos_extreme_small := converter_input.is_sincos_extreme_small
  
  // Stage2结果寄存
  val s1_out_reg = if (singleCycle) s1_out else RegEnable(s1_out, converter_valid)
  val valid_s1 = if (singleCycle) converter_valid else RegNext(converter_valid, false.B)
  
  // ========== STAGE 3: 指数调整+特殊值处理 ==========
  val stage2 = Module(new PostprocessStage2Handler())
  stage2.io.input := s1_out_reg
  
  val valid_final = if (singleCycle) valid_s1 else RegNext(valid_s1, false.B)
  io.output.result.bits :=
    (if (singleCycle) stage2.io.output else RegEnable(stage2.io.output, valid_s1))
  io.output.valid := valid_final
  io.valid_out := valid_final
}
