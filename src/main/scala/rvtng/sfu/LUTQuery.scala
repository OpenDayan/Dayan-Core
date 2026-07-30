package rvtng.sfu

import chisel3._
import chisel3.util._
import scala.math._

/** LUT查询阶段配置 */
object LUTQueryStage {
  val LATENCY = 1  // 单级流水线
  val SINGLE_CYCLE_LATENCY = 0
}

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
  val is_sincos_extreme_small = Bool() // SIN/COS 极小值标志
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
  
  def floatToFixed(f: Float): BigInt = {
    val scaled = Math.round(f * SFUConfig.FIXED_FRAC_SCALE).toLong
    BigInt(scaled & SFUConfig.FIXED_BIT_MASK)
  }
  
  def buildRom(coeffExtractor: QuadCoeff => Float) = 
    VecInit(lutData.coeffs.map(c => floatToFixed(coeffExtractor(c)).U(SFUConfig.FIXED_TOTAL_BITS.W)).toSeq)
  
  val rom_c0 = buildRom(_.c0)
  val rom_c1 = buildRom(_.c1)
  val rom_c2 = buildRom(_.c2)
  
  io.c0 := rom_c0(io.addr)
  io.c1 := rom_c1(io.addr)
  io.c2 := rom_c2(io.addr)
}

/**
 * 索引计算单元：从定点输入计算LUT索引和局部坐标t
 * 
 * 输入Q3.24定点数，根据段数和范围提取索引和段内偏移
 */
class IndexCalculator(lutData: LUTData) extends Module {
  val io = IO(new Bundle {
    val x = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val idx = Output(UInt(log2Ceil(lutData.segCount).W))
    val t = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  })
  
  val idx_bits = log2Ceil(lutData.segCount)
  val idx_raw = io.x(SFUConfig.FIXED_FRAC_BITS - 1, SFUConfig.FIXED_FRAC_BITS - idx_bits)
  val max_idx = (lutData.segCount - 1).U
  val idx = Mux(idx_raw >= max_idx, max_idx, idx_raw)
  
  val remaining_bits = SFUConfig.FIXED_FRAC_BITS - idx_bits
  val t_bits = io.x(remaining_bits - 1, 0)
  val t_fixed = Cat(0.U((SFUConfig.FIXED_FRAC_BITS - remaining_bits).W), t_bits)
  
  io.idx := idx
  io.t := Cat(0.U(SFUConfig.FIXED_INT_BITS.W), t_fixed)
}

/**
 * 零起点、2的幂区间LUT的索引计算器。
 * SIN/COS使用[0, 2)，TANH使用[0, 8)，二者共享同一套地址逻辑。
 */
class IndexCalculatorZeroBased(lutData: LUTData) extends Module {
  val io = IO(new Bundle {
    val x = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val idx = Output(UInt(log2Ceil(lutData.segCount).W))
    val t = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  })

  private val rangeScaled = BigInt(Math.round(lutData.domainMax * SFUConfig.FIXED_FRAC_SCALE))
  private val segmentScaled = rangeScaled / lutData.segCount
  require(lutData.domainMin == 0.0, s"${lutData.name} LUT must start at zero")
  require(rangeScaled % lutData.segCount == 0, s"${lutData.name} LUT segments must be uniform in Q24")
  require(segmentScaled > 0 && (segmentScaled & (segmentScaled - 1)) == 0,
    s"${lutData.name} LUT segment width must be a power of two in Q24")

  val shift_amount = segmentScaled.bitLength - 1
  val idx_bits = log2Ceil(lutData.segCount)
  val idx_raw = io.x >> shift_amount
  val max_idx = (lutData.segCount - 1).U
  val in_range = idx_raw < lutData.segCount.U

  io.idx := Mux(in_range, idx_raw(idx_bits - 1, 0), max_idx)
  io.t := Mux(
    in_range,
    io.x(shift_amount - 1, 0),
    (segmentScaled - 1).U(SFUConfig.FIXED_TOTAL_BITS.W)
  )
}

/**
 * RSQRT/SQRT索引计算器：处理[0.5, 2)范围（分为LOW和HIGH两个LUT）
 * 自动适配LUT段数变化
 */
class IndexCalculatorRoot(lutDataLow: LUTData, lutDataHigh: LUTData) extends Module {
  val io = IO(new Bundle {
    val x = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val use_high = Output(Bool())
    val idx_low = Output(UInt(log2Ceil(lutDataLow.segCount).W))
    val idx_high = Output(UInt(log2Ceil(lutDataHigh.segCount).W))
    val t = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  })
  
  val use_high_lut = io.x >= 0x1000000.U
  io.use_high := use_high_lut
  
  // 动态计算shift值：shift = log2(range / segCount)
  def log2Floor(n: BigInt): Int = {
    var result = 0
    var value = n
    while (value > 1) {
      value = value >> 1
      result += 1
    }
    result
  }
  
  val rangeLow = BigInt(0x0800000)   // 0.5 in Q3.24
  val rangeHigh = BigInt(0x1000000)  // 1.0 in Q3.24
  val shiftLow = log2Floor(rangeLow / lutDataLow.segCount)
  val shiftHigh = log2Floor(rangeHigh / lutDataHigh.segCount)
  
  // 计算索引的通用方法
  def calcIdxAndT(offset: UInt, shift: Int, maxIdx: UInt) = {
    val idx_raw = offset >> shift
    val idx = Mux(idx_raw >= maxIdx, maxIdx, idx_raw)
    val t_offset = offset & ((1 << shift) - 1).U
    val t_frac = Cat(0.U((SFUConfig.FIXED_FRAC_BITS - shift).W), t_offset)
    (idx, t_frac)
  }
  
  // LOW [0.5, 1): 根据segCount自动计算shift
  val offset_low = io.x -& 0x0800000.U
  val (idx_low_val, t_frac_low) = calcIdxAndT(offset_low, shiftLow, (lutDataLow.segCount - 1).U)
  io.idx_low := idx_low_val
  
  // HIGH [1, 2): 根据segCount自动计算shift
  val offset_high = io.x -& 0x1000000.U
  val (idx_high_val, t_frac_high) = calcIdxAndT(offset_high, shiftHigh, (lutDataHigh.segCount - 1).U)
  io.idx_high := idx_high_val
  
  io.t := Mux(use_high_lut,
    Cat(0.U(SFUConfig.FIXED_INT_BITS.W), t_frac_high(SFUConfig.FIXED_FRAC_BITS - 1, 0)),
    Cat(0.U(SFUConfig.FIXED_INT_BITS.W), t_frac_low(SFUConfig.FIXED_FRAC_BITS - 1, 0))
  )
}

/**
 * LUT查询级：并行查询所有操作的LUT系数
 * 索引计算和ROM读取在同一周期完成
 */
class LUTQueryStage(singleCycle: Boolean = false) extends Module {
  val io = IO(new Bundle {
    val input = Input(new PreprocessOutput())
    val valid = Input(Bool())
    
    val output = Output(new LUTQueryOutput())
    val valid_out = Output(Bool())
  })
  
  // 创建所有LUT ROM
  val lut_log2_rom = Module(new LUTROM(LUTGenerator.LUT_LOG2))
  val lut_exp2_rom = Module(new LUTROM(LUTGenerator.LUT_EXP2))
  val lut_sin_rom = Module(new LUTROM(LUTGenerator.LUT_SIN))
  val lut_rcp_rom = Module(new LUTROM(LUTGenerator.LUT_RCP))
  val lut_rsqrt_low_rom = Module(new LUTROM(LUTGenerator.LUT_RSQRT_LOW))
  val lut_rsqrt_high_rom = Module(new LUTROM(LUTGenerator.LUT_RSQRT_HIGH))
  val lut_sqrt_low_rom = Module(new LUTROM(LUTGenerator.LUT_SQRT_LOW))
  val lut_sqrt_high_rom = Module(new LUTROM(LUTGenerator.LUT_SQRT_HIGH))
  val lut_tanh_rom = Module(new LUTROM(LUTGenerator.LUT_TANH))
  
  // 创建索引计算器
  val idx_log2 = Module(new IndexCalculator(LUTGenerator.LUT_LOG2))
  val idx_exp2 = Module(new IndexCalculator(LUTGenerator.LUT_EXP2))
  val idx_sin = Module(new IndexCalculatorZeroBased(LUTGenerator.LUT_SIN))
  val idx_rcp = Module(new IndexCalculator(LUTGenerator.LUT_RCP))
  val idx_root = Module(new IndexCalculatorRoot(LUTGenerator.LUT_RSQRT_LOW, LUTGenerator.LUT_RSQRT_HIGH))
  val idx_tanh = Module(new IndexCalculatorZeroBased(LUTGenerator.LUT_TANH))
  
  // 连接所有索引计算器的输入
  idx_log2.io.x := io.input.norm_value
  idx_exp2.io.x := io.input.norm_value
  idx_sin.io.x := io.input.norm_value
  idx_rcp.io.x := io.input.norm_value
  idx_root.io.x := io.input.norm_value
  idx_tanh.io.x := io.input.norm_value
  
  // 连接ROM地址
  lut_log2_rom.io.addr := idx_log2.io.idx
  lut_exp2_rom.io.addr := idx_exp2.io.idx
  lut_sin_rom.io.addr := idx_sin.io.idx
  lut_rcp_rom.io.addr := idx_rcp.io.idx
  lut_rsqrt_low_rom.io.addr := idx_root.io.idx_low
  lut_rsqrt_high_rom.io.addr := idx_root.io.idx_high
  lut_sqrt_low_rom.io.addr := idx_root.io.idx_low
  lut_sqrt_high_rom.io.addr := idx_root.io.idx_high
  lut_tanh_rom.io.addr := idx_tanh.io.idx
  
  // 创建输出
  val output = Wire(new LUTQueryOutput())
  output.opcode := io.input.opcode
  output.sign := io.input.sign
  output.exponent := io.input.exponent
  output.intPart := io.input.intPart
  output.original_input := io.input.original_input
  output.is_exp2_overflow := io.input.is_exp2_overflow
  output.is_exp2_underflow := io.input.is_exp2_underflow
  output.is_exp2_extreme_small := io.input.is_exp2_extreme_small
  output.is_sincos_extreme_small := io.input.is_sincos_extreme_small
  
  // 根据操作类型选择LUT输出
  when(io.input.opcode === LUTGenerator.OP_LOG2.asUInt) {
    output.lut_c0 := lut_log2_rom.io.c0
    output.lut_c1 := lut_log2_rom.io.c1
    output.lut_c2 := lut_log2_rom.io.c2
    output.t := idx_log2.io.t
  }.elsewhen(io.input.opcode === LUTGenerator.OP_EXP2.asUInt) {
    output.lut_c0 := lut_exp2_rom.io.c0
    output.lut_c1 := lut_exp2_rom.io.c1
    output.lut_c2 := lut_exp2_rom.io.c2
    output.t := idx_exp2.io.t
  }.elsewhen((io.input.opcode === LUTGenerator.OP_SIN.asUInt) || 
             (io.input.opcode === LUTGenerator.OP_COS.asUInt)) {
    output.lut_c0 := lut_sin_rom.io.c0
    output.lut_c1 := lut_sin_rom.io.c1
    output.lut_c2 := lut_sin_rom.io.c2
    output.t := idx_sin.io.t
  }.elsewhen(io.input.opcode === LUTGenerator.OP_RSQRT.asUInt) {
    output.lut_c0 := Mux(idx_root.io.use_high, lut_rsqrt_high_rom.io.c0, lut_rsqrt_low_rom.io.c0)
    output.lut_c1 := Mux(idx_root.io.use_high, lut_rsqrt_high_rom.io.c1, lut_rsqrt_low_rom.io.c1)
    output.lut_c2 := Mux(idx_root.io.use_high, lut_rsqrt_high_rom.io.c2, lut_rsqrt_low_rom.io.c2)
    output.t := idx_root.io.t
  }.elsewhen(io.input.opcode === LUTGenerator.OP_SQRT.asUInt) {
    output.lut_c0 := Mux(idx_root.io.use_high, lut_sqrt_high_rom.io.c0, lut_sqrt_low_rom.io.c0)
    output.lut_c1 := Mux(idx_root.io.use_high, lut_sqrt_high_rom.io.c1, lut_sqrt_low_rom.io.c1)
    output.lut_c2 := Mux(idx_root.io.use_high, lut_sqrt_high_rom.io.c2, lut_sqrt_low_rom.io.c2)
    output.t := idx_root.io.t
  }.elsewhen(io.input.opcode === LUTGenerator.OP_RCP.asUInt) {
    output.lut_c0 := lut_rcp_rom.io.c0
    output.lut_c1 := lut_rcp_rom.io.c1
    output.lut_c2 := lut_rcp_rom.io.c2
    output.t := idx_rcp.io.t
  }.elsewhen(io.input.opcode === LUTGenerator.OP_TANH.asUInt) {
    output.lut_c0 := lut_tanh_rom.io.c0
    output.lut_c1 := lut_tanh_rom.io.c1
    output.lut_c2 := lut_tanh_rom.io.c2
    output.t := idx_tanh.io.t
  }.otherwise {
    output.lut_c0 := 0.U
    output.lut_c1 := 0.U
    output.lut_c2 := 0.U
    output.t := 0.U
  }
  
  val output_final = if (singleCycle) output else RegNext(output)
  val valid_final = if (singleCycle) io.valid else RegNext(io.valid, false.B)
  io.output := output_final
  io.valid_out := valid_final
}

// 辅助函数
object doubleToLong {
  def apply(d: Double): Long = java.lang.Double.doubleToLongBits(d)
}
