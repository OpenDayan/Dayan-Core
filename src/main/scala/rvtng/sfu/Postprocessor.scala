package rvtng.sfu

import chisel3._
import chisel3.util._

/**
 * 后处理阶段：
 * 根据操作类型和前面保留的元数据还原完整的输出
 * 包括定点到浮点转换、符号处理、指数调整等
 */

class PostprocessOutput extends Bundle {
  val result = new RawFloatingPoint()  // 最终浮点结果
  val valid = Bool()
}

/**
 * 后处理级：两级流水
 * - 第一级：定点到浮点转换（LOG2使用专用定点加法路径）
 * - 第二级：指数调整+特殊值处理
 * 
 * LOG2优化（v0.5.1）：
 * - 将log2(mantissa) + exponent的浮点加法改为定点加法
 * - Q3.24扩展到Q9.24，定点加法后直接转FP32
 * - 删除了浮点加法器，时序从45-50 FO4降低到18-22 FO4
 */
class PostprocessStage extends Module {
  val io = IO(new Bundle {
    val input = Input(new InterpolationOutput())
    val valid = Input(Bool())
    
    val output = Output(new PostprocessOutput())
    val valid_out = Output(Bool())
  })
  
  // Stage 1: 定点到浮点转换 + LOG2专用定点加法路径
  
  // 通用路径：定点到浮点（用于非LOG2操作）
  val fixed_to_fp = Module(new FixedToFP32())
  fixed_to_fp.io.fixed_in := io.input.result
  
  // LOG2专用路径：定点加法 log2(mantissa) + exponent (Q3.24 -> Q9.24 -> FP32)
  // Q3.24: 3位整数+24位小数=27位
  // Q9.24: 9位整数+24位小数=33位
  
  // log2(mantissa)从Q3.24扩展到Q9.24（符号扩展整数部分）
  val log2_mant_q3 = io.input.result.asSInt  // Q3.24, 27位
  val log2_mant_q9 = Cat(Fill(6, log2_mant_q3(26)), log2_mant_q3).asSInt  // Q9.24, 33位
  
  // exponent转为Q9.24: 整数部分左移24位，保持符号
  val log2_exp_q9 = Wire(SInt(33.W))
  log2_exp_q9 := (io.input.exponent << 24)
  
  // 定点加法
  val log2_sum_q9 = log2_mant_q9 +& log2_exp_q9  // 使用+&获取34位结果
  
  // 将Q9.24有符号定点转为FP32
  val log2_is_neg = log2_sum_q9 < 0.S
  val log2_abs_full = Mux(log2_is_neg, -log2_sum_q9, log2_sum_q9)
  val log2_abs = log2_abs_full(32, 0)  // 33位UInt
  
  // 查找MSB（PriorityEncoder）
  val log2_msb_pos = Wire(UInt(6.W))  // 0-32
  val log2_has_value = Wire(Bool())
  when(log2_abs === 0.U) {
    log2_msb_pos := 0.U
    log2_has_value := false.B
  }.otherwise {
    val log2_rev = Reverse(log2_abs)
    val log2_lzc = PriorityEncoder(log2_rev)
    log2_msb_pos := 32.U - log2_lzc
    log2_has_value := true.B
  }
  
  // 计算FP32指数：Q9.24小数点在bit24，MSB在bit24时值为1.0，指数127
  // 使用10位避免溢出（127+32-24=135需要8位，但带符号需要更宽）
  val log2_exp_raw = 127.S(10.W) + log2_msb_pos.zext - 24.S(10.W)
  
  // 提取尾数：将MSB对齐到bit23
  val log2_mant_shifted = Mux(
    log2_msb_pos >= 23.U,
    log2_abs >> (log2_msb_pos - 23.U),
    log2_abs << (23.U - log2_msb_pos)
  )
  val log2_mant_23 = log2_mant_shifted(22, 0)
  
  // 处理下溢和溢出
  val log2_underflow = log2_exp_raw < 1.S || !log2_has_value
  val log2_overflow = log2_exp_raw > 254.S
  val log2_exp_final = Mux(log2_underflow, 0.U(8.W),
                           Mux(log2_overflow, 255.U(8.W), log2_exp_raw.asUInt(7, 0)))
  val log2_mant_final = Mux(log2_underflow || log2_overflow, 0.U(23.W), log2_mant_23)
  val log2_fp_result = Cat(log2_is_neg, log2_exp_final, log2_mant_final)
  
  // 根据opcode选择使用哪个结果
  val is_log2_op = io.input.opcode === LUTGenerator.OP_LOG2.asUInt
  val fp_result_selected = Mux(is_log2_op, log2_fp_result, fixed_to_fp.io.fp_out)
  
  // 寄存Stage1输出
  val fp_result_s1 = RegNext(fp_result_selected)
  val opcode_s1 = RegNext(io.input.opcode)
  val sign_s1 = RegNext(io.input.sign)
  val exponent_s1 = RegNext(io.input.exponent)
  val intPart_s1 = RegNext(io.input.intPart)
  val original_input_s1 = RegNext(io.input.original_input)
  val is_exp2_overflow_s1 = RegNext(io.input.is_exp2_overflow)
  val is_exp2_underflow_s1 = RegNext(io.input.is_exp2_underflow)
  val is_exp2_extreme_small_s1 = RegNext(io.input.is_exp2_extreme_small)
  val valid_s1 = RegNext(io.valid)
  
  // Stage 2: 指数调整和特殊值处理
  val orig_sign = original_input_s1(31)
  val orig_exp = original_input_s1(30, 23)
  val orig_mant = original_input_s1(22, 0)
  
  val is_zero = orig_exp === 0.U && orig_mant === 0.U
  val is_inf = orig_exp === 255.U && orig_mant === 0.U
  val is_nan = orig_exp === 255.U && orig_mant =/= 0.U
  val is_denorm = orig_exp === 0.U && orig_mant =/= 0.U
  
  val output = Wire(new PostprocessOutput())
  output.valid := valid_s1
  
  val result_bits = Wire(UInt(32.W))
  
  // 根据操作码分派处理逻辑
  when(opcode_s1 === LUTGenerator.OP_LOG2.asUInt) {
    // LOG2: Stage1已完成定点加法和FP32转换，只需处理特殊值
    when(is_zero || is_denorm) {
      result_bits := Cat(1.U(1.W), 255.U(8.W), 0.U(23.W))  // log2(0) = -Inf
    }.elsewhen(is_nan || (orig_sign && !is_inf)) {
      result_bits := Cat(0.U(1.W), 255.U(8.W), 1.U(23.W))  // NaN
    }.elsewhen(is_inf) {
       result_bits := Mux(orig_sign, 
          Cat(0.U(1.W), 255.U(8.W), 1.U(23.W)), // log2(-Inf) = NaN
          Cat(0.U(1.W), 255.U(8.W), 0.U(23.W))  // log2(+Inf) = +Inf
       )
    }.otherwise {
      result_bits := fp_result_s1  // 直接使用Stage1结果
    }
  }.elsewhen(opcode_s1 === LUTGenerator.OP_EXP2.asUInt) {
    val base_exp = fp_result_s1(30, 23).zext
    val base_mant = fp_result_s1(22, 0)
    val new_exp = base_exp +& intPart_s1
    
    val overflow = new_exp > 254.S
    val underflow = new_exp < 1.S
    val final_exp = Mux(overflow, 255.U, Mux(underflow, 0.U, new_exp.asUInt(7, 0)))
    
    when(is_exp2_overflow_s1) {
      result_bits := Cat(0.U(1.W), 255.U(8.W), 0.U(23.W))  // +Inf
    }.elsewhen(is_exp2_underflow_s1) {
      result_bits := 0.U(32.W)  // 0.0
    }.elsewhen(is_exp2_extreme_small_s1) {
      result_bits := Cat(0.U(1.W), 127.U(8.W), 0.U(23.W))  // 1.0
    }.elsewhen(is_inf) {
      result_bits := Mux(orig_sign, 0.U(32.W), Cat(0.U(1.W), 255.U(8.W), 0.U(23.W)))
    }.elsewhen(is_nan) {
      result_bits := Cat(0.U(1.W), 255.U(8.W), 1.U(23.W))
    }.otherwise {
      val final_mant = Mux(overflow || underflow, 0.U(23.W), base_mant)
      result_bits := Cat(0.U(1.W), final_exp, final_mant)
    }
  }.elsewhen(opcode_s1 === LUTGenerator.OP_RSQRT.asUInt || opcode_s1 === LUTGenerator.OP_RCP.asUInt) {
    val base_exp = fp_result_s1(30, 23).asSInt
    val base_mant = fp_result_s1(22, 0)
    val exp_adjust = Mux(opcode_s1 === LUTGenerator.OP_RSQRT.asUInt, -(exponent_s1 >> 1), -exponent_s1)
    val new_exp = base_exp + exp_adjust
    val final_exp = Mux(new_exp > 254.S, 255.U, Mux(new_exp < 1.S, 0.U, new_exp.asUInt(7, 0)))
    
    when(is_zero || is_denorm) {
      when(opcode_s1 === LUTGenerator.OP_RSQRT.asUInt) {
        val result_sign = Mux(orig_sign, 1.U, 0.U)
        result_bits := Cat(result_sign, 255.U(8.W), 0.U(23.W))  // ±Inf
      }.otherwise {
        result_bits := Cat(orig_sign, 255.U(8.W), 0.U(23.W))  // ±Inf
      }
    }.elsewhen(is_inf) {
      result_bits := Cat(orig_sign, 0.U(31.W))  // ±0
    }.elsewhen(is_nan || (orig_sign && opcode_s1 === LUTGenerator.OP_RSQRT.asUInt)) {
      result_bits := Cat(0.U(1.W), 255.U(8.W), 1.U(23.W))  // NaN
    }.otherwise {
      result_bits := Cat(orig_sign, final_exp, base_mant)
    }
  }.elsewhen(opcode_s1 === LUTGenerator.OP_SIN.asUInt || opcode_s1 === LUTGenerator.OP_COS.asUInt) {
    val final_sign = fp_result_s1(31) ^ sign_s1
    when(is_inf || is_nan) {
      result_bits := Cat(0.U(1.W), 255.U(8.W), 1.U(23.W))  // NaN
    }.otherwise {
      result_bits := Cat(final_sign, fp_result_s1(30, 0))
    }
  }.otherwise {
    val final_sign = fp_result_s1(31) ^ sign_s1
    when(is_inf || is_nan) {
      result_bits := Cat(0.U(1.W), 255.U(8.W), 1.U(23.W))
    }.otherwise {
      result_bits := Cat(final_sign, fp_result_s1(30, 0))
    }
  }
  
  output.result.bits := result_bits
  
  io.output := RegNext(output)
  io.valid_out := RegNext(valid_s1)
}
