package rvtng.sfu

import chisel3._
import chisel3.util._

/** 二次插值：定点运算 c0 + t*(c1 + t*c2) */

class InterpolationOutput extends Bundle {
  val result = UInt(SFUConfig.FIXED_TOTAL_BITS.W)
  val opcode = UInt(3.W)
  val sign = Bool()
  val exponent = SInt(9.W)
  val intPart = SInt(9.W)
  val original_input = UInt(32.W)
  val is_exp2_overflow = Bool()     // EXP2 溢出标志
  val is_exp2_underflow = Bool()    // EXP2 下溢标志
  val is_exp2_extreme_small = Bool() // EXP2 极端小值标志
}

/** 定点乘法器 */
class FixedPointMult extends Module {
  val io = IO(new Bundle {
    val a = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val b = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val result = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  })
  
  val a_s = io.a.asSInt
  val b_s = io.b.asSInt
  val mult_result = a_s * b_s
  val rounding_bit = (1.S << (SFUConfig.FIXED_FRAC_BITS - 1))
  val rounded = mult_result + rounding_bit
  val shifted = (rounded >> SFUConfig.FIXED_FRAC_BITS).asSInt
  val shifted_u = shifted.asUInt
  io.result := shifted_u(SFUConfig.FIXED_TOTAL_BITS - 1, 0)
}

/** 定点加法器 */
class FixedPointAdd extends Module {
  val io = IO(new Bundle {
    val a = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val b = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val result = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  })
  
  val sum = (io.a.asSInt + io.b.asSInt).asSInt
  val sum_u = sum.asUInt
  io.result := sum_u(SFUConfig.FIXED_TOTAL_BITS - 1, 0)
}

/** 流水线二次插值器：4级流水线 */
class PipelinedQuadraticInterpolator extends Module {
  val io = IO(new Bundle {
    val c0 = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val c1 = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val c2 = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val t = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val valid = Input(Bool())
    
    val result = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val valid_out = Output(Bool())
  })
  
  val mult1 = Module(new FixedPointMult())
  val add1 = Module(new FixedPointAdd())
  val mult2 = Module(new FixedPointMult())
  val add2 = Module(new FixedPointAdd())
  
  // 流水级 0
  val c0_s0 = RegNext(io.c0)
  val c1_s0 = RegNext(io.c1)
  val c2_s0 = RegNext(io.c2)
  val t_s0 = RegNext(io.t)
  val valid_s0 = RegNext(io.valid)
  
  // 流水级 1
  mult1.io.a := t_s0
  mult1.io.b := c2_s0
  val tc2_s1 = mult1.io.result
  
  val c0_s1 = RegNext(c0_s0)
  val c1_s1 = RegNext(c1_s0)
  val t_s1 = RegNext(t_s0)
  val tc2_s1_reg = RegNext(tc2_s1)
  val valid_s1 = RegNext(valid_s0)
  
  // === 流水级 2: 计算 c1 + t*c2 ===
  add1.io.a := c1_s1
  add1.io.b := tc2_s1_reg
  val c1_tc2_s2 = add1.io.result
  
  val c0_s2 = RegNext(c0_s1)
  val t_s2 = RegNext(t_s1)
  val c1_tc2_s2_reg = RegNext(c1_tc2_s2)
  val valid_s2 = RegNext(valid_s1)
  
  // === 流水级 3: 计算 t*(c1 + t*c2) ===
  mult2.io.a := t_s2
  mult2.io.b := c1_tc2_s2_reg
  val t_c1_tc2_s3 = mult2.io.result
  
  val c0_s3 = RegNext(c0_s2)
  val t_c1_tc2_s3_reg = RegNext(t_c1_tc2_s3)
  val valid_s3 = RegNext(valid_s2)
  
  // 流水级 4
  add2.io.a := c0_s3
  add2.io.b := t_c1_tc2_s3_reg
  val final_result_s4 = add2.io.result
  
  val result_reg = RegNext(final_result_s4)
  val valid_s4 = RegNext(valid_s3)
  
  io.result := result_reg
  io.valid_out := valid_s4
  
}

/** 浮点转定点：FP32转Qm.n */
class FP32ToFixed extends Module {
  val io = IO(new Bundle {
    val fp_in = Input(UInt(32.W))
    val fixed_out = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  })
  
  val sign = io.fp_in(31)
  val exponent = io.fp_in(30, 23).zext
  val mantissa = io.fp_in(22, 0)
  
  val mantissa_full = Mux(exponent === 0.S, 
    Cat(0.U(1.W), mantissa),
    Cat(1.U(1.W), mantissa)
  )
  
  val shift_amount = exponent - (150 - SFUConfig.FIXED_FRAC_BITS).S
  
  val shifted = Wire(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  when(shift_amount >= 0.S) {
    val extended = Cat(0.U((SFUConfig.FIXED_TOTAL_BITS - 24).W), mantissa_full)
    shifted := (extended << shift_amount.asUInt)(SFUConfig.FIXED_TOTAL_BITS - 1, 0)
  }.otherwise {
    val right_shift = -shift_amount
    shifted := (mantissa_full >> right_shift.asUInt).asUInt
  }
  
  io.fixed_out := Mux(sign, (~shifted + 1.U), shifted)
}

/** 定点转浮点：Qm.n转FP32 */
class FixedToFP32 extends Module {
  val io = IO(new Bundle {
    val fixed_in = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val fp_out = Output(UInt(32.W))
  })
  
  val abs_value = io.fixed_in
  val is_zero = abs_value === 0.U
  
  val msb_position = Wire(UInt(log2Ceil(SFUConfig.FIXED_TOTAL_BITS).W))
  val found = Wire(Bool())
  
  val reversed = Reverse(abs_value)
  val low_msb_pos = PriorityEncoder(reversed)
  msb_position := (SFUConfig.FIXED_TOTAL_BITS - 1).U - low_msb_pos
  found := abs_value.orR
  
  val exponent_raw = msb_position +& (127 - SFUConfig.FIXED_FRAC_BITS).U
  
  val mantissa_raw = Mux(
    msb_position >= 23.U,
    abs_value >> (msb_position - 23.U),
    abs_value << (23.U - msb_position)
  )
  val mantissa = mantissa_raw(22, 0)
  
  val underflow = exponent_raw < 1.U || !found
  val overflow = exponent_raw > 254.U
  
  val exponent_final = Mux(is_zero || underflow, 0.U(8.W),
                        Mux(overflow, 255.U(8.W), exponent_raw(7, 0)))
  val mantissa_final = Mux(is_zero || underflow || overflow, 0.U(23.W), mantissa)
  
  io.fp_out := Cat(0.U(1.W), exponent_final, mantissa_final)
}

/** 插值阶段：执行二次多项式计算 */
class InterpolationStage extends Module {
  val io = IO(new Bundle {
    val input = Input(new LUTQueryOutput())
    val valid = Input(Bool())
    
    val output = Output(new InterpolationOutput())
    val valid_out = Output(Bool())
  })
  
  val interpolator = Module(new PipelinedQuadraticInterpolator())
  
  interpolator.io.c0 := io.input.lut_c0
  interpolator.io.c1 := io.input.lut_c1
  interpolator.io.c2 := io.input.lut_c2
  interpolator.io.t := io.input.t
  interpolator.io.valid := io.valid
  
  val PIPELINE_DELAY = 5
  val opcode_delayed = ShiftRegister(io.input.opcode, PIPELINE_DELAY)
  val sign_delayed = ShiftRegister(io.input.sign, PIPELINE_DELAY)
  val exponent_delayed = ShiftRegister(io.input.exponent, PIPELINE_DELAY)
  val intPart_delayed = ShiftRegister(io.input.intPart, PIPELINE_DELAY)
  val original_input_delayed = ShiftRegister(io.input.original_input, PIPELINE_DELAY)
  val is_exp2_overflow_delayed = ShiftRegister(io.input.is_exp2_overflow, PIPELINE_DELAY)
  val is_exp2_underflow_delayed = ShiftRegister(io.input.is_exp2_underflow, PIPELINE_DELAY)
  val is_exp2_extreme_small_delayed = ShiftRegister(io.input.is_exp2_extreme_small, PIPELINE_DELAY)
  
  // 构造输出（使用延迟后的metadata）
  val output = Wire(new InterpolationOutput())
  output.result := interpolator.io.result
  output.opcode := opcode_delayed
  output.sign := sign_delayed
  output.exponent := exponent_delayed
  output.intPart := intPart_delayed
  output.original_input := original_input_delayed
  output.is_exp2_overflow := is_exp2_overflow_delayed
  output.is_exp2_underflow := is_exp2_underflow_delayed
  output.is_exp2_extreme_small := is_exp2_extreme_small_delayed
  
  io.output := output
  io.valid_out := interpolator.io.valid_out
  
  
}

/**
 * 格式转换级（已弃用，现在直接在后处理中转换）
 */
class FormatConverterStage extends Module {
  val io = IO(new Bundle {
    val input = Input(new PostprocessOutput())
    val valid = Input(Bool())
    
    val output = Output(new RawFloatingPoint())
    val valid_out = Output(Bool())
  })
  
  io.output := io.input.result
  io.valid_out := RegNext(io.valid)
}
