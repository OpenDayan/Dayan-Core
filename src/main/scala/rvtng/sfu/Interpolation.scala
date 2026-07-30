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

/** 定点乘加融合器（2级流水，优化版）
 *  Stage 0: 乘法结果寄存
 *  Stage 1: 截断 + 舍入 + 加法（三输入加法优化）+ 寄存输出
 *  计算 a*b + c （定点运算）
 *  
 *  优化：Stage 1使用三输入加法代替两个串行加法
 *  - Stage 0: ~25-30 FO4 (27位乘法)
 *  - Stage 1: ~5-7 FO4 (三输入加法)
 *  逻辑深度优于原始的两个串行加法(~8-10 FO4)
 */
class FixedPointMultAdd2Stage extends Module {
  val io = IO(new Bundle {
    val a = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val b = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val c = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))  // 加数
    val result = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  })
  
  // Stage 0: 乘法
  val mult_width = SFUConfig.FIXED_TOTAL_BITS * 2
  val a_s = io.a.asSInt
  val b_s = io.b.asSInt
  val mult_result = (a_s * b_s).asSInt
  val mult_reg = RegInit(0.S(mult_width.W))
  mult_reg := mult_result
  
  // 同时寄存加数c
  val c_reg = RegInit(0.S(SFUConfig.FIXED_TOTAL_BITS.W))
  c_reg := io.c.asSInt
  
  // Stage 1: 截断 + 舍入 + 加法（优化为三输入加法）
  // 右移FIXED_FRAC_BITS相当于截取高位[mult_width-1 : FIXED_FRAC_BITS]
  val mult_high = mult_reg(mult_width - 1, SFUConfig.FIXED_FRAC_BITS).asSInt  // 高位截断
  
  // 舍入位：bit[FIXED_FRAC_BITS - 1]
  val round_bit = mult_reg(SFUConfig.FIXED_FRAC_BITS - 1).asSInt
  
  // c_reg符号扩展到mult_high同宽
  val c_extended = Cat(
    Fill(SFUConfig.FIXED_INT_BITS, c_reg(SFUConfig.FIXED_TOTAL_BITS - 1)), 
    c_reg
  ).asSInt
  
  // 三输入加法（逻辑深度~5-7 FO4，优于两个串行加法的~8-10 FO4）
  val sum_all = mult_high +& round_bit +& c_extended
  val result_truncated = sum_all(SFUConfig.FIXED_TOTAL_BITS - 1, 0).asUInt
  
  // 寄存最终结果
  val result_reg = RegInit(0.U(SFUConfig.FIXED_TOTAL_BITS.W))
  result_reg := result_truncated
  io.result := result_reg
}

/** 流水线二次插值器：4级流水线（优化版）*/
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
  
  // 使用融合的乘加模块
  val multadd1 = Module(new FixedPointMultAdd2Stage())  // 计算 t*c2 + c1
  val multadd2 = Module(new FixedPointMultAdd2Stage())  // 计算 t*(c1+t*c2) + c0
  
  // === 流水级 0-1: multadd1 (2级) 计算 t*c2 + c1 ===
  multadd1.io.a := io.t
  multadd1.io.b := io.c2
  multadd1.io.c := io.c1
  val c1_tc2_s1 = multadd1.io.result  // multadd1 内部两拍后输出
  
  // 对齐寄存c0和t（需要延迟2拍对齐multadd1的输出）
  val c0_s0 = RegNext(io.c0)
  val t_s0 = RegNext(io.t)
  val valid_s0 = RegNext(io.valid, false.B)
  
  val c0_s1 = RegNext(c0_s0)
  val t_s1 = RegNext(t_s0)
  val valid_s1 = RegNext(valid_s0, false.B)
  
  // === 流水级 2-3: multadd2 (2级) 计算 t*(c1+t*c2) + c0 ===
  multadd2.io.a := t_s1
  multadd2.io.b := c1_tc2_s1
  multadd2.io.c := c0_s1
  val final_result_s3 = multadd2.io.result  // multadd2 内部两拍后输出
  
  // 对齐valid信号
  val valid_s2 = RegNext(valid_s1, false.B)
  val valid_s3 = RegNext(valid_s2, false.B)
  
  io.result := final_result_s3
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
  val interpolated_valid = Wire(Bool())

  if (singleCycle) {
    val c1_tc2 = fixedPointMultAddComb(io.input.t, io.input.lut_c2, io.input.lut_c1)
    interpolated_result := fixedPointMultAddComb(io.input.t, c1_tc2, io.input.lut_c0)
    interpolated_valid := io.valid
  } else {
    val interpolator = Module(new PipelinedQuadraticInterpolator())
    interpolator.io.c0 := io.input.lut_c0
    interpolator.io.c1 := io.input.lut_c1
    interpolator.io.c2 := io.input.lut_c2
    interpolator.io.t := io.input.t
    interpolator.io.valid := io.valid
    interpolated_result := interpolator.io.result
    interpolated_valid := interpolator.io.valid_out
  }

  def delay[T <: Data](signal: T, cycles: Int): T = {
    if (singleCycle || cycles == 0) signal else ShiftRegister(signal, cycles)
  }
  
  val PIPELINE_DELAY = if (singleCycle) InterpolationStage.SINGLE_CYCLE_LATENCY else InterpolationStage.LATENCY
  val opcode_delayed = delay(io.input.opcode, PIPELINE_DELAY)
  val sign_delayed = delay(io.input.sign, PIPELINE_DELAY)
  val exponent_delayed = delay(io.input.exponent, PIPELINE_DELAY)
  val intPart_delayed = delay(io.input.intPart, PIPELINE_DELAY)
  val original_input_delayed = delay(io.input.original_input, PIPELINE_DELAY)
  val is_exp2_overflow_delayed = delay(io.input.is_exp2_overflow, PIPELINE_DELAY)
  val is_exp2_underflow_delayed = delay(io.input.is_exp2_underflow, PIPELINE_DELAY)
  val is_exp2_extreme_small_delayed = delay(io.input.is_exp2_extreme_small, PIPELINE_DELAY)
  val is_sincos_extreme_small_delayed = delay(io.input.is_sincos_extreme_small, PIPELINE_DELAY)
  
  // 构造输出（使用延迟后的metadata）
  val output = Wire(new InterpolationOutput())
  output.result := interpolated_result
  output.opcode := opcode_delayed
  output.sign := sign_delayed
  output.exponent := exponent_delayed
  output.intPart := intPart_delayed
  output.original_input := original_input_delayed
  output.is_exp2_overflow := is_exp2_overflow_delayed
  output.is_exp2_underflow := is_exp2_underflow_delayed
  output.is_exp2_extreme_small := is_exp2_extreme_small_delayed
  output.is_sincos_extreme_small := is_sincos_extreme_small_delayed
  
  io.output := output
  io.valid_out := interpolated_valid
  
  
}
