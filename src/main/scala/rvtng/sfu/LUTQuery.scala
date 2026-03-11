package rvtng.sfu

import chisel3._
import chisel3.util._
import scala.math._

/**
 * LUT查询阶段：
 * 并行查询多个LUT，为每个操作获取对应的系数
 * 输出配置的定点格式（当前：" + SFUConfig.FIXED_FORMAT_NAME + "）
 */

class LUTQueryOutput extends Bundle {
  val opcode = UInt(3.W)
  val sign = Bool()
  
  // LUT查询结果（定点格式）
  val lut_c0 = UInt(SFUConfig.FIXED_TOTAL_BITS.W)
  val lut_c1 = UInt(SFUConfig.FIXED_TOTAL_BITS.W)
  val lut_c2 = UInt(SFUConfig.FIXED_TOTAL_BITS.W)
  
  // 插值参数（定点格式）
  val t = UInt(SFUConfig.FIXED_TOTAL_BITS.W)
  
  // 额外的参数
  val exponent = SInt(9.W)
  val intPart = SInt(9.W)
  val original_input = UInt(32.W)
  val is_exp2_overflow = Bool()     // EXP2 溢出标志
  val is_exp2_underflow = Bool()    // EXP2 下溢标志
  val is_exp2_extreme_small = Bool() // EXP2 极端小值标志
}

/**
 * LUT ROM：以参数化的方式存储LUT系数
 * 系数以配置的定点格式存储（当前：" + SFUConfig.FIXED_FORMAT_NAME + "）
 */
class LUTROM(lutData: LUTData) extends Module {
  val io = IO(new Bundle {
    val addr = Input(UInt(log2Ceil(lutData.segCount).W))
    val c0 = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val c1 = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val c2 = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  })
  
  // 将浮点系数转换为配置的定点格式
  // 返回位模式（补码表示）
  def floatToFixed(f: Float): BigInt = {
    val scaled = Math.round(f * SFUConfig.FIXED_FRAC_SCALE).toLong
    // 保留低 FIXED_TOTAL_BITS 位作为无符号位模式
    BigInt(scaled & SFUConfig.FIXED_BIT_MASK)
  }
  
  // 使用Scala集合生成ROM内容（直接使用UInt字面量，存储补码）
  val rom_c0 = VecInit(lutData.coeffs.map(c => floatToFixed(c.c0).U(SFUConfig.FIXED_TOTAL_BITS.W)).toSeq)
  val rom_c1 = VecInit(lutData.coeffs.map(c => floatToFixed(c.c1).U(SFUConfig.FIXED_TOTAL_BITS.W)).toSeq)
  val rom_c2 = VecInit(lutData.coeffs.map(c => floatToFixed(c.c2).U(SFUConfig.FIXED_TOTAL_BITS.W)).toSeq)
  
  io.c0 := rom_c0(io.addr)
  io.c1 := rom_c1(io.addr)
  io.c2 := rom_c2(io.addr)
}

/**
 * 索引计算单元：从定点输入计算LUT索引和局部坐标t
 * 
 * 新设计：Preprocessor直接输出定点数（Q3.24格式）
 * - 3位整数位支持范围[0, 8)，完全覆盖所有LUT需要的范围
 * - LOG2/RCP: [1, 2)
 * - EXP2: [1, 2)
 * - SIN: [0, π/2] ≈ [0, 1.57]
 * - RSQRT: [0.5, 2)
 * 
 * 索引计算：直接使用定点数的高位比特
 * - 对于segCount段，需要log2(segCount)位索引
 * - 定点数Q3.24：bit 26-24是整数部分，bit 23-0是小数部分
 * - 索引从小数部分的高位提取
 */
class IndexCalculator(lutData: LUTData) extends Module {
  val io = IO(new Bundle {
    val x = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))  // 定点数Q3.24
    val idx = Output(UInt(log2Ceil(lutData.segCount).W))
    val t = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W)) // 本地坐标（定点表示）
  })
  
  // Q3.24格式：bit 26-24是整数位，bit 23-0是小数位
  // 对于范围[1, 2)的LUT，整数部分应该是1（bit 24 = 1）
  // 索引来自小数部分的高位
  
  val idx_bits = log2Ceil(lutData.segCount)
  
  // 从小数部分的高位提取索引
  // Q3.24的小数部分是bit 23-0
  // 索引 = fractional_bits[23 : 24-idx_bits]
  val idx_raw = io.x(SFUConfig.FIXED_FRAC_BITS - 1, SFUConfig.FIXED_FRAC_BITS - idx_bits)
  
  // 边界保护：确保索引不超过最大值
  val max_idx = (lutData.segCount - 1).U
  val idx = Mux(idx_raw >= max_idx, max_idx, idx_raw)
  
  // 计算局部坐标t：段内偏移
  // t是在当前段内的位置，范围[0, 1)
  // 使用小数部分的低位作为t
  val remaining_bits = SFUConfig.FIXED_FRAC_BITS - idx_bits
  val t_bits = io.x(remaining_bits - 1, 0)
  
  // t_bits已经以2^-FIXED_FRAC_BITS为单位，直接零扩展到FIXED_FRAC_BITS
  val t_fixed = Cat(0.U((SFUConfig.FIXED_FRAC_BITS - remaining_bits).W), t_bits)
  
  io.idx := idx
  io.t := Cat(0.U(SFUConfig.FIXED_INT_BITS.W), t_fixed)
}

/**
 * SIN/COS专用索引计算器：处理[0, 2)范围的64段LUT
 * 
 * 虽然实际数据范围是[0, 1.625)，但使用64段的标准映射方法：
 * - 完整的[0, 2)用64段，索引 = value >> 20（27 - 6 - 1 = 20）
 * - [1.625, 2)的索引会被钳位到63
 * 
 * Q3.24定点格式：
 * - [0.0, 0.5)：整数部分=0，小数部分[0, 2^23)
 * - [0.5, 1.0)：整数部分=0，小数部分[2^23, 2^24)  
 * - [1.0, 1.5)：整数部分=1，小数部分[0, 2^23)
 * - [1.5, 2.0)：整数部分=1，小数部分[2^23, 2^24)
 *
 * 对于64段均匀分布在[0, 2)：
 * - 每段宽度 = 2.0 / 64 = 0.03125 = 2^-5
 * - 在定点域：每段 = 0x0080000
 * - 索引计算：使用高6位直接提取
 */
class IndexCalculatorSINGeneral(lutData: LUTData) extends Module {
  val io = IO(new Bundle {
    val x = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val idx = Output(UInt(log2Ceil(lutData.segCount).W))
    val t = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  })
  
  // 对于64段，log2(64) = 6
  val idx_bits = 6
  
  // [0, 2)范围映射到64段的索引
  // 高6位直接作为段索引
  // 索引取值 bits [24:19] (bit 24 is weight 1.0, bit 19 is weight 1/32)
  val shift_amount = 19
  val idx_raw = io.x >> shift_amount
  
  // 钳位到最大索引63
  val max_idx = ((1 << idx_bits) - 1).U  // 63
  val idx = Mux(idx_raw > max_idx, max_idx, idx_raw(idx_bits - 1, 0))
  
  // 计算t：段内的相对位置 (物理距离，非归一化)
  // LUT系数是在物理域 [x, x+w] 上生成的，因此t应该是 (x - x_base)
  // 这正好对应输入x的低19位 (Q3.24格式)
  val t_mask = ((1 << shift_amount) - 1).U  // 0x7FFFF (19位掩码)
  val t_low_bits = io.x & t_mask
  
  // 不要移动！保持在低位以表示正确的小数值
  // 只需填充高位0到24位
  val t_fixed = Cat(0.U(5.W), t_low_bits)
  
  io.idx := idx
  io.t := Cat(0.U(SFUConfig.FIXED_INT_BITS.W), t_fixed(SFUConfig.FIXED_FRAC_BITS - 1, 0))
}

/**
 * RSQRT专用索引计算器：处理[0.5, 2)范围
 * 
 * RSQRT的输入范围是[0.5, 2)，在Q3.24定点格式中：
 * - 0.5 = 0x0800000 (整数部分=0, 小数部分=0x800000)
 * - 1.0 = 0x1000000 (整数部分=1, 小数部分=0x000000)
 * - 2.0 = 0x2000000 (整数部分=2, 小数部分=0x000000)
 * 
 * 线性映射策略：
 * - 值从0.5到2.0跨越1.5个单位
 * - 对于64段：每段 = 1.5 / 64 ≈ 0.0234
 * - index = (value - 0.5) / 0.0234 = (value - 0.5) * 42.67
 * 
 * 实现：value_q324 - 0x0800000，然后右移适当位数
 * - 0x0800000到0x2000000跨越0x1800000
 * - 对于64段，每段 = 0x1800000 / 64 = 0x60000
 * - index = (value_q324 - 0x0800000) >> 18 (因为0x60000 = 0x18 << 16)
 * 
 * 简化：直接从Q3.24中提取，将[0.5, 2)的27位值映射到[0, 64)
 * offset = value - 0.5 = value_q324 - 0x0800000
 * index = offset >> (24 - log2(64) + 整数位数调整)
 */
class IndexCalculatorRSQRT(lutDataLow: LUTData, lutDataHigh: LUTData) extends Module {
  val io = IO(new Bundle {
    val x = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val use_high = Output(Bool())
    val idx_low = Output(UInt(log2Ceil(lutDataLow.segCount).W))
    val idx_high = Output(UInt(log2Ceil(lutDataHigh.segCount).W))
    val t = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  })
  
  // 判断使用哪个LUT：x >= 1.0 使用HIGH，否则使用LOW
  // 在Q3.24中，1.0 = 0x01000000 （25位，整数部分在26-24位）
  val use_high_lut = io.x >= 0x1000000.U
  io.use_high := use_high_lut
  
  // === LOW LUT [0.5, 1) → [0, 32) ===
  // 输入范围0.5(0x800000) 到 1.0(0x1000000)，跨度0x800000
  // 分段数：32，段宽 = 0x800000 / 32 = 0x40000
  // log2(0x40000) = 18。所以右移18位。
  
  // 首先减去偏置 0.5
  val offset_low = io.x -& 0x0800000.U
  
  // 右移18位得到索引
  val shift_low = 18
  val idx_raw_low = offset_low >> shift_low
  val max_idx_low = (lutDataLow.segCount - 1).U
  
  // 保护：如果offset_low溢出或者本身x就很大（例如进入high区域），这里需要clamp
  // 如果x在[0.5, 1.0)内，idx_raw_low范围[0, 31]。
  // 如果x >= 1.0，比如x=1.5，offset=1.0，index会超。
  // 但我们只在use_high=false时使用它，所以x<1.0。
  // 唯一的危险是x < 0.5，offset会下溢（由于是无符号减法，变成巨大正数）。
  // 假设Preprocess保证 x >= 0.5。
  
  val idx_low = Mux(idx_raw_low >= max_idx_low, max_idx_low, idx_raw_low)
  
  val t_mask_low = ((1 << shift_low) - 1).U
  val t_offset_low = offset_low & t_mask_low
  
  // t 是段内偏移（物理距离），保持与LUT系数生成一致的量纲
  // t_offset_low 是段内的定点偏移，直接零扩展到24位小数
  val t_pad_low = SFUConfig.FIXED_FRAC_BITS - shift_low
  val t_frac_low = Cat(0.U(t_pad_low.W), t_offset_low)
  
  // === HIGH LUT [1, 2) → [0, 64) ===
  // 输入范围1.0(0x1000000) 到 2.0(0x2000000)，跨度0x1000000
  // 分段数：64，段宽 = 0x1000000 / 64 = 0x40000
  // log2(0x40000) = 18。同样是右移18位。
  
  val offset_high = io.x -& 0x1000000.U
  val shift_high = 18
  val idx_raw_high = offset_high >> shift_high
  val max_idx_high = (lutDataHigh.segCount - 1).U
  val idx_high = Mux(idx_raw_high >= max_idx_high, max_idx_high, idx_raw_high)
  
  val t_mask_high = ((1 << shift_high) - 1).U
  val t_offset_high = offset_high & t_mask_high
  
  // 同样保持物理距离的量纲，零扩展到24位小数
  val t_pad_high = SFUConfig.FIXED_FRAC_BITS - shift_high
  val t_frac_high = Cat(0.U(t_pad_high.W), t_offset_high)
  
  io.idx_low := idx_low
  io.idx_high := idx_high
  
  // 根据区间选择 t
  // t_frac 是小数部分 [0, 2^24)，需要加上整数部分0
  io.t := Mux(use_high_lut,
    Cat(0.U(SFUConfig.FIXED_INT_BITS.W), t_frac_high(SFUConfig.FIXED_FRAC_BITS - 1, 0)),
    Cat(0.U(SFUConfig.FIXED_INT_BITS.W), t_frac_low(SFUConfig.FIXED_FRAC_BITS - 1, 0))
  )
}

/**
 * LUT查询级：可配置的单级或两级流水
 * - 单级模式：索引计算+ROM读取在同一周期
 * - 两级模式：第一级索引计算+寄存，第二级ROM读取+MUX
 */
class LUTQueryStage extends Module {
  val io = IO(new Bundle {
    val input = Input(new PreprocessOutput())
    val valid = Input(Bool())
    
    val output = Output(new LUTQueryOutput())
    val valid_out = Output(Bool())
  })
  
  val opcode = io.input.opcode
  
  // 为每种操作创建独立的LUT ROM和索引计算器
  // 注意：COS复用SIN的ROM（通过前处理的象限分解实现）
  val lut_log2_rom = Module(new LUTROM(LUTGenerator.LUT_LOG2))
  val lut_exp2_rom = Module(new LUTROM(LUTGenerator.LUT_EXP2))
  val lut_sin_rom = Module(new LUTROM(LUTGenerator.LUT_SIN))  // SIN和COS共用，domain [0, 1.625]，分段: 32+16+4
  val lut_rsqrt_low_rom = Module(new LUTROM(LUTGenerator.LUT_RSQRT_LOW))  // RSQRT低段 [0.5, 1)
  val lut_rsqrt_high_rom = Module(new LUTROM(LUTGenerator.LUT_RSQRT_HIGH))  // RSQRT高段 [1, 2)
  val lut_rcp_rom = Module(new LUTROM(LUTGenerator.LUT_RCP))
  
  // 为每个操作计算索引
  val idx_log2 = Module(new IndexCalculator(LUTGenerator.LUT_LOG2))
  val idx_exp2 = Module(new IndexCalculator(LUTGenerator.LUT_EXP2))
  val idx_sin = Module(new IndexCalculatorSINGeneral(LUTGenerator.LUT_SIN))  // SIN domain [0, 1.625]
  val idx_rsqrt = Module(new IndexCalculatorRSQRT(LUTGenerator.LUT_RSQRT_LOW, LUTGenerator.LUT_RSQRT_HIGH))
  val idx_rcp = Module(new IndexCalculator(LUTGenerator.LUT_RCP))
  
  // 连接输入
  idx_log2.io.x := io.input.norm_value
  idx_exp2.io.x := io.input.norm_value
  idx_sin.io.x := io.input.norm_value
  idx_rsqrt.io.x := io.input.norm_value
  idx_rcp.io.x := io.input.norm_value
  
  // === 固定两级流水线实现 ===
  // Stage 1: 索引计算 + 寄存
  val idx_log2_reg = RegNext(idx_log2.io.idx)
  val idx_exp2_reg = RegNext(idx_exp2.io.idx)    
  
  val idx_sin_reg = RegNext(idx_sin.io.idx)
  val idx_rsqrt_low_reg = RegNext(idx_rsqrt.io.idx_low)
  val idx_rsqrt_high_reg = RegNext(idx_rsqrt.io.idx_high)
  val rsqrt_use_high_reg = RegNext(idx_rsqrt.io.use_high)
  val idx_rcp_reg = RegNext(idx_rcp.io.idx)
  
  val t_log2_reg = RegNext(idx_log2.io.t)
  val t_exp2_reg = RegNext(idx_exp2.io.t)
  val t_sin_reg = RegNext(idx_sin.io.t)
  val t_rsqrt_reg = RegNext(idx_rsqrt.io.t)
  val t_rcp_reg = RegNext(idx_rcp.io.t)
  
  val opcode_s1 = RegNext(opcode)
  val sign_s1 = RegNext(io.input.sign)
  val exponent_s1 = RegNext(io.input.exponent)
  val intPart_s1 = RegNext(io.input.intPart)
  val original_input_s1 = RegNext(io.input.original_input)
  val is_exp2_overflow_s1 = RegNext(io.input.is_exp2_overflow)
  val is_exp2_underflow_s1 = RegNext(io.input.is_exp2_underflow)
  val is_exp2_extreme_small_s1 = RegNext(io.input.is_exp2_extreme_small)
  val valid_s1 = RegNext(io.valid)
  
  // Stage 2: ROM读取（使用寄存后的索引）
  lut_log2_rom.io.addr := idx_log2_reg
  lut_exp2_rom.io.addr := idx_exp2_reg
  lut_sin_rom.io.addr := idx_sin_reg
  lut_rsqrt_low_rom.io.addr := idx_rsqrt_low_reg
  lut_rsqrt_high_rom.io.addr := idx_rsqrt_high_reg
  lut_rcp_rom.io.addr := idx_rcp_reg
  
  // 创建输出
  val output = Wire(new LUTQueryOutput())
  output.opcode := opcode_s1
  output.sign := sign_s1
  output.exponent := exponent_s1
  output.intPart := intPart_s1
  output.original_input := original_input_s1
  output.is_exp2_overflow := is_exp2_overflow_s1
  output.is_exp2_underflow := is_exp2_underflow_s1
  output.is_exp2_extreme_small := is_exp2_extreme_small_s1
  
  // 多路选择LUT输出（COS复用SIN的ROM）
  when(opcode_s1 === LUTGenerator.OP_LOG2.asUInt) {
    output.lut_c0 := lut_log2_rom.io.c0
    output.lut_c1 := lut_log2_rom.io.c1
    output.lut_c2 := lut_log2_rom.io.c2
    output.t := t_log2_reg
  }.elsewhen(opcode_s1 === LUTGenerator.OP_EXP2.asUInt) {
    output.lut_c0 := lut_exp2_rom.io.c0
    output.lut_c1 := lut_exp2_rom.io.c1
    output.lut_c2 := lut_exp2_rom.io.c2
    output.t := t_exp2_reg
  }.elsewhen(opcode_s1 === LUTGenerator.OP_SIN.asUInt || opcode_s1 === LUTGenerator.OP_COS.asUInt) {
    // SIN和COS都使用同一个SIN LUT（前处理已完成转换）
    output.lut_c0 := lut_sin_rom.io.c0
    output.lut_c1 := lut_sin_rom.io.c1
    output.lut_c2 := lut_sin_rom.io.c2
    output.t := t_sin_reg
  }.elsewhen(opcode_s1 === LUTGenerator.OP_RSQRT.asUInt) {
    // RSQRT根据use_high选择LOW或HIGH LUT
    output.lut_c0 := Mux(rsqrt_use_high_reg, lut_rsqrt_high_rom.io.c0, lut_rsqrt_low_rom.io.c0)
    output.lut_c1 := Mux(rsqrt_use_high_reg, lut_rsqrt_high_rom.io.c1, lut_rsqrt_low_rom.io.c1)
    output.lut_c2 := Mux(rsqrt_use_high_reg, lut_rsqrt_high_rom.io.c2, lut_rsqrt_low_rom.io.c2)
    output.t := t_rsqrt_reg
  }.elsewhen(opcode_s1 === LUTGenerator.OP_RCP.asUInt) {
    output.lut_c0 := lut_rcp_rom.io.c0
    output.lut_c1 := lut_rcp_rom.io.c1
    output.lut_c2 := lut_rcp_rom.io.c2
    output.t := t_rcp_reg
  }.otherwise {
    output.lut_c0 := 0.U
    output.lut_c1 := 0.U
    output.lut_c2 := 0.U
    output.t := 0.U
  }
  
  // 输出寄存
  io.output := RegNext(output)
  io.valid_out := RegNext(valid_s1)
}

// 辅助函数
object doubleToLong {
  def apply(d: Double): Long = java.lang.Double.doubleToLongBits(d)
}
