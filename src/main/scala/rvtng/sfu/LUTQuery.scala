package rvtng.sfu

import chisel3._
import chisel3.util._
import rvtng.utils.ROMWrapper
import scala.math._

/** LUT查询阶段配置 */
object LUTQueryStage {
  val LATENCY = 1  // 单级流水线
  val SINGLE_CYCLE_LATENCY = 0
}

/**
 * LUT查询阶段：
 * 按深度划分 ROM bank，bank 间并行读，同深度表在 bank 内互斥选择。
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
 * 同深度 LUT 共享的组合读 ROM。
 *
 * - 广度：每行打包 c0/c1/c2，形成 3 * FIXED_TOTAL_BITS 的单个读口。
 * - 深度：只把 segCount 相同的表纵向拼接，table 作为高位地址。
 *
 * 这保持异步组合读语义，不增加流水级。
 */
class LUTROM(name: String, lutTables: Seq[LUTData]) extends Module {
  require(lutTables.nonEmpty, "LUT ROM must contain at least one table")

  private val tableDepth = lutTables.head.segCount
  private val tableCount = lutTables.size
  private val addrWidth = log2Ceil(tableDepth)
  private val tableWidth = math.max(1, log2Ceil(tableCount))
  private val coeffWidth = SFUConfig.FIXED_TOTAL_BITS
  private val rowWidth = 3 * coeffWidth

  require(lutTables.forall(_.segCount == tableDepth),
    s"Only LUTs with the same depth may share one ROM: ${lutTables.map(t => s"${t.name}:${t.segCount}").mkString(", ")}")
  require((tableCount & (tableCount - 1)) == 0,
    s"Merged LUT table count must be a power of two to avoid ROM padding, got $tableCount")
  require(tableDepth > 1 && (tableDepth & (tableDepth - 1)) == 0,
    s"Merged LUT depth must be a power of two, got $tableDepth")

  val io = IO(new Bundle {
    val table = Input(UInt(tableWidth.W))
    val addr = Input(UInt(addrWidth.W))
    val c0 = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val c1 = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val c2 = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  })
  
  private def floatToFixed(f: Float): BigInt = {
    val scaled = Math.round(f * SFUConfig.FIXED_FRAC_SCALE).toLong
    BigInt(scaled & SFUConfig.FIXED_BIT_MASK)
  }

  private def pack(coeff: QuadCoeff): BigInt =
    (floatToFixed(coeff.c0) << (2 * coeffWidth)) |
      (floatToFixed(coeff.c1) << coeffWidth) |
      floatToFixed(coeff.c2)

  private val rows = lutTables.flatMap(_.coeffs).map(pack)
  private val flatAddr = if (tableCount == 1) io.addr else Cat(io.table, io.addr)
  private val rom = Module(new ROMWrapper(name, rows.size, rowWidth, rows.map(Some(_))))
  rom.io.addr := flatAddr
  private val row = rom.io.data

  io.c0 := row(rowWidth - 1, 2 * coeffWidth)
  io.c1 := row(2 * coeffWidth - 1, coeffWidth)
  io.c2 := row(coeffWidth - 1, 0)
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
 * LUT查询级：选择同深度表，并行读取不同深度的 ROM bank。
 * 索引计算和ROM读取在同一周期完成
 */
class LUTQueryStage(singleCycle: Boolean = false) extends Module {
  val io = IO(new Bundle {
    val input = Input(new PreprocessOutput())
    val valid = Input(Bool())
    
    val output = Output(new LUTQueryOutput())
    val valid_out = Output(Bool())
  })
  
  // 同深度表合并成宽 ROM；不同深度保持独立 bank。
  // 6 张 64 深度表按 4+2 分组，避免 384 行被工具补齐为 512 行。
  // 最终形状：256x81、128x81、256x81、512x81。
  private val Lut64CommonSin = 0
  private val Lut64CommonExp2 = 1
  private val Lut64CommonRSqrtLow = 2
  private val Lut64CommonRSqrtHigh = 3
  private val lut64CommonTables = Seq(
    LUTGenerator.LUT_SIN,
    LUTGenerator.LUT_EXP2,
    LUTGenerator.LUT_RSQRT_LOW,
    LUTGenerator.LUT_RSQRT_HIGH
  )

  private val Lut64SqrtLow = 0
  private val Lut64SqrtHigh = 1
  private val lut64SqrtTables = Seq(
    LUTGenerator.LUT_SQRT_LOW,
    LUTGenerator.LUT_SQRT_HIGH
  )

  private val Lut128Rcp = 0
  private val Lut128Tanh = 1
  private val lut128Tables = Seq(
    LUTGenerator.LUT_RCP,
    LUTGenerator.LUT_TANH
  )

  val lut64_common_rom = Module(new LUTROM("sfu_lut64_common", lut64CommonTables))
  val lut64_sqrt_rom = Module(new LUTROM("sfu_lut64_sqrt", lut64SqrtTables))
  val lut128_rom = Module(new LUTROM("sfu_lut128", lut128Tables))
  val lut512_rom = Module(new LUTROM("sfu_lut512_log2", Seq(LUTGenerator.LUT_LOG2)))
  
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
  
  // 64 深度 bank：先选表和局部地址，再读对应的合并 ROM。
  val root_idx = Mux(idx_root.io.use_high, idx_root.io.idx_high, idx_root.io.idx_low)
  val lut64_common_t = WireDefault(idx_sin.io.t)
  lut64_common_rom.io.table := Lut64CommonSin.U
  lut64_common_rom.io.addr := idx_sin.io.idx

  when(io.input.opcode === LUTGenerator.OP_EXP2.asUInt) {
    lut64_common_rom.io.table := Lut64CommonExp2.U
    lut64_common_rom.io.addr := idx_exp2.io.idx
    lut64_common_t := idx_exp2.io.t
  }.elsewhen(io.input.opcode === LUTGenerator.OP_RSQRT.asUInt) {
    lut64_common_rom.io.table :=
      Mux(idx_root.io.use_high, Lut64CommonRSqrtHigh.U, Lut64CommonRSqrtLow.U)
    lut64_common_rom.io.addr := root_idx
    lut64_common_t := idx_root.io.t
  }

  lut64_sqrt_rom.io.table := Mux(idx_root.io.use_high, Lut64SqrtHigh.U, Lut64SqrtLow.U)
  lut64_sqrt_rom.io.addr := root_idx

  // 128 深度 bank：RCP 和 TANH 互斥访问。
  val use_tanh_table = io.input.opcode === LUTGenerator.OP_TANH.asUInt
  lut128_rom.io.table := Mux(use_tanh_table, Lut128Tanh.U, Lut128Rcp.U)
  lut128_rom.io.addr := Mux(use_tanh_table, idx_tanh.io.idx, idx_rcp.io.idx)
  val lut128_t = Mux(use_tanh_table, idx_tanh.io.t, idx_rcp.io.t)

  // LOG2 是唯一的 512 深度表，不与其他深度合并。
  lut512_rom.io.table := 0.U
  lut512_rom.io.addr := idx_log2.io.idx
  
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
  
  val uses64CommonBank =
    io.input.opcode === LUTGenerator.OP_EXP2.asUInt ||
    io.input.opcode === LUTGenerator.OP_SIN.asUInt ||
    io.input.opcode === LUTGenerator.OP_COS.asUInt ||
    io.input.opcode === LUTGenerator.OP_RSQRT.asUInt
  val uses128Bank =
    io.input.opcode === LUTGenerator.OP_RCP.asUInt ||
    io.input.opcode === LUTGenerator.OP_TANH.asUInt

  output.lut_c0 := 0.U
  output.lut_c1 := 0.U
  output.lut_c2 := 0.U
  output.t := 0.U

  // 操作码只在合并后的 ROM bank 之间选择。
  when(io.input.opcode === LUTGenerator.OP_LOG2.asUInt) {
    output.lut_c0 := lut512_rom.io.c0
    output.lut_c1 := lut512_rom.io.c1
    output.lut_c2 := lut512_rom.io.c2
    output.t := idx_log2.io.t
  }.elsewhen(uses64CommonBank) {
    output.lut_c0 := lut64_common_rom.io.c0
    output.lut_c1 := lut64_common_rom.io.c1
    output.lut_c2 := lut64_common_rom.io.c2
    output.t := lut64_common_t
  }.elsewhen(io.input.opcode === LUTGenerator.OP_SQRT.asUInt) {
    output.lut_c0 := lut64_sqrt_rom.io.c0
    output.lut_c1 := lut64_sqrt_rom.io.c1
    output.lut_c2 := lut64_sqrt_rom.io.c2
    output.t := idx_root.io.t
  }.elsewhen(uses128Bank) {
    output.lut_c0 := lut128_rom.io.c0
    output.lut_c1 := lut128_rom.io.c1
    output.lut_c2 := lut128_rom.io.c2
    output.t := lut128_t
  }
  
  val output_final = if (singleCycle) output else RegEnable(output, io.valid)
  val valid_final = if (singleCycle) io.valid else RegNext(io.valid, false.B)
  io.output := output_final
  io.valid_out := valid_final
}

// 辅助函数
object doubleToLong {
  def apply(d: Double): Long = java.lang.Double.doubleToLongBits(d)
}
