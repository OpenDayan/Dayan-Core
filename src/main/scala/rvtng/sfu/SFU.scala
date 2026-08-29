package rvtng.sfu

import chisel3._
import chisel3.experimental.hierarchy.{instantiable, public}
import chisel3.util._

/** 
 * SFU带FIFO的完整接口：用于SFUWrapper
 * 支持握手协议和背压
 */
class SFUInterface extends Bundle {
  val opcode = Input(UInt(3.W))
  val input = Input(UInt(32.W))
  val valid_in = Input(Bool())
  val ready_in = Output(Bool())
  val task_id = Input(UInt(SFUConfig.TASK_ID_WIDTH.W))
  
  val output = Output(UInt(32.W))
  val valid_out = Output(Bool())
  val ready_out = Input(Bool())
  val task_id_out = Output(UInt(SFUConfig.TASK_ID_WIDTH.W))
  val busy = Output(Bool())
}

/** SFU纯流水线核心接口 */
class SFUCoreInterface extends Bundle {
  val opcode = Input(UInt(3.W))
  val input = Input(UInt(32.W))
  val valid_in = Input(Bool())
  val task_id = Input(UInt(SFUConfig.TASK_ID_WIDTH.W))
  
  val output = Output(UInt(32.W))
  val valid_out = Output(Bool())
  val task_id_out = Output(UInt(SFUConfig.TASK_ID_WIDTH.W))
  val pipeline_busy = Output(Bool())
}

/** SFU处理单元：纯流水线计算模块（无FIFO）
 *  流水线：预处理(2) -> LUT查询(1) -> 插值(4) -> 后处理(2)，总延迟9周期
 *  总延迟自动从各阶段配置汇总（PreprocessStage.LATENCY + LUTQueryStage.LATENCY + InterpolationStage.LATENCY + PostprocessStage.LATENCY）
 *  
 *  流水线打满设计：
 *  - 纯流水线模块允许持续进料（只要valid_in=1就能接收）
 *  - pipeline_busy仅用于监控，不用于背压控制
 *  - 外部背压通过输入FIFO的ready_in信号传递
 */
@instantiable
class SpecialFunctionUnit(singleCycle: Boolean = false) extends Module {
  @public val io = IO(new SFUCoreInterface())
  
  val PIPELINE_DEPTH = SFUConfig.totalLatency(singleCycle)
  
  val input_fp = Wire(new RawFloatingPoint())
  input_fp.bits := io.input
  
  // 流水线阶段
  val stage_preprocess = Module(new PreprocessStage(singleCycle = singleCycle))
  stage_preprocess.io.input := input_fp
  stage_preprocess.io.opcode := io.opcode
  stage_preprocess.io.valid := io.valid_in
  
  // === 第二阶段：LUT查询 ===
  val stage_lut_query = Module(new LUTQueryStage(singleCycle = singleCycle))
  stage_lut_query.io.input := stage_preprocess.io.output
  stage_lut_query.io.valid := stage_preprocess.io.valid_out
  
  // === 第三阶段：二次插值（5级流水）===
  val stage_interpolation = Module(new InterpolationStage(singleCycle = singleCycle))
  stage_interpolation.io.input := stage_lut_query.io.output
  stage_interpolation.io.valid := stage_lut_query.io.valid_out
  
  // === 第四阶段：后处理 ===
  val stage_postprocess = Module(new PostprocessStage(singleCycle = singleCycle))
  stage_postprocess.io.input := stage_interpolation.io.output
  stage_postprocess.io.valid := stage_interpolation.io.valid_out
  
  // === 输出 ===
  io.output := stage_postprocess.io.output.result.bits
  io.valid_out := stage_postprocess.io.valid_out

  if (PIPELINE_DEPTH > 0) {
    // 流水线追踪
    val valid_pipeline = RegInit(VecInit(Seq.fill(PIPELINE_DEPTH)(false.B)))
    val task_id_pipeline = Wire(Vec(PIPELINE_DEPTH, UInt(SFUConfig.TASK_ID_WIDTH.W)))

    valid_pipeline(0) := io.valid_in
    task_id_pipeline(0) := RegEnable(io.task_id, io.valid_in)
    for (i <- 1 until PIPELINE_DEPTH) {
      valid_pipeline(i) := valid_pipeline(i - 1)
      task_id_pipeline(i) := RegEnable(task_id_pipeline(i - 1), valid_pipeline(i - 1))
    }

    io.task_id_out := task_id_pipeline(PIPELINE_DEPTH - 1)
    io.pipeline_busy := valid_pipeline.asUInt.orR
  } else {
    io.task_id_out := io.task_id
    io.pipeline_busy := io.valid_in
  }
}

/** 输入FIFO数据包 */
class InputFIFOEntry extends Bundle {
  val opcode = UInt(3.W)
  val input = UInt(32.W)
  val task_id = UInt(SFUConfig.TASK_ID_WIDTH.W)
}

/** 输出FIFO数据包 */
class OutputFIFOEntry extends Bundle {
  val output = UInt(32.W)
  val task_id = UInt(SFUConfig.TASK_ID_WIDTH.W)
}

/** SFU配置对象 */
object SFUConfig {
  val OPCODE_WIDTH = 3
  val FLOAT_WIDTH = 32
  val MANTISSA_WIDTH = 23
  val EXPONENT_WIDTH = 8
  
  // 流水线配置（自动汇总各阶段延迟）
  // 注意：各阶段延迟定义在对应的Stage对象中
  val TOTAL_LATENCY = PreprocessStage.LATENCY + 
                      LUTQueryStage.LATENCY + 
                      InterpolationStage.LATENCY + 
                      PostprocessStage.LATENCY  // 动态计算总延迟
  val TOTAL_LATENCY_SINGLE_CYCLE = 0
  def totalLatency(singleCycle: Boolean): Int = {
    if (singleCycle) TOTAL_LATENCY_SINGLE_CYCLE else TOTAL_LATENCY
  }
  
  val NUM_OPERATIONS = 8
  val MAX_LUT_ENTRIES = 256
  
  val TASK_ID_WIDTH = 8
  val INPUT_FIFO_DEPTH = 16
  val OUTPUT_FIFO_DEPTH = 16
  
  val ENABLE_FTZ = true
  val ENABLE_DAZ = true

  // TANH使用|x|的正半轴LUT。[0, 2^-12)内tanh(x)按FP32舍入等于x，
  // |x| >= 8时直接饱和到±1（边界绝对误差小于2.4e-7）。
  val TANH_LINEAR_BIASED_EXP = 115
  val TANH_SATURATION_BIASED_EXP = 130
  
  // 定点格式配置：Qm.n（基础格式）
  val FIXED_INT_BITS = 3           // 基础整数位数（适用于大多数函数）
  val FIXED_FRAC_BITS = 24         // 小数位数
  val FIXED_TOTAL_BITS = FIXED_INT_BITS + FIXED_FRAC_BITS
  val FIXED_FRAC_SCALE = 1L << FIXED_FRAC_BITS
  val FIXED_BIT_MASK = (1L << FIXED_TOTAL_BITS) - 1
  val FIXED_FORMAT_NAME = s"Q$FIXED_INT_BITS.$FIXED_FRAC_BITS"
  
  // EXP2专用定点格式：Q9.24（支持输入范围 [-256, 256)）
  val EXP2_INT_BITS = 9            // 9位有符号整数（范围 [-256, 256)）
  val EXP2_FRAC_BITS = FIXED_FRAC_BITS  // 保持24位小数精度
  val EXP2_TOTAL_BITS = EXP2_INT_BITS + EXP2_FRAC_BITS  // 33位总宽度
  
  // SIN/COS专用定点格式：需要额外1位整数以表示[0, 2π) ≈ 6.28
  val SINCOS_INT_BITS = FIXED_INT_BITS + 1  // 4位整数（范围[0, 8)）
  val SINCOS_TOTAL_BITS = SINCOS_INT_BITS + FIXED_FRAC_BITS  // 28位总宽度
  
  // 生成SIN/COS常数（Q(n+1).m格式）
  def genSinCosConstant(value: Double): BigInt = {
    val scaled = Math.round(value * FIXED_FRAC_SCALE).toLong
    BigInt(scaled) & ((BigInt(1) << SINCOS_TOTAL_BITS) - 1)
  }
  
  // π相关常数（预计算）
  val PI_OVER_2_SCALED = genSinCosConstant(Math.PI / 2.0)
  val PI_SCALED = genSinCosConstant(Math.PI)
  val PI_3_OVER_2_SCALED = genSinCosConstant(Math.PI * 3.0 / 2.0)
  val PI_2_SCALED = genSinCosConstant(Math.PI * 2.0)
  
  // 边界容差：约2^-18弧度（平衡精度与覆盖范围）
  val SINCOS_BOUNDARY_EPS = 64
}

/** SFU包装器：带异步FIFO隔离的完整模块
 *  架构：异步输入FIFO -> SFU核心流水线 -> 异步输出FIFO
 *  支持跨时钟域操作（外部提供三个时钟域）
 */
class SFUWrapper(singleCycle: Boolean = false) extends Module {
  val io = IO(new Bundle {
    // 输入侧时钟域
    val enq_clock = Input(Clock())
    val enq_reset = Input(Bool())
    val opcode = Input(UInt(3.W))
    val input = Input(UInt(32.W))
    val valid_in = Input(Bool())
    val ready_in = Output(Bool())
    val task_id = Input(UInt(SFUConfig.TASK_ID_WIDTH.W))
    
    // SFU核心时钟域
    val sfu_clock = Input(Clock())
    val sfu_reset = Input(Bool())
    
    // 输出侧时钟域
    val deq_clock = Input(Clock())
    val deq_reset = Input(Bool())
    val output = Output(UInt(32.W))
    val valid_out = Output(Bool())
    val ready_out = Input(Bool())
    val task_id_out = Output(UInt(SFUConfig.TASK_ID_WIDTH.W))
    val busy = Output(Bool())
  })
  
  val PIPELINE_DEPTH = SFUConfig.totalLatency(singleCycle)
  
  // === 输入异步FIFO ===
  val input_fifo = Module(new AsyncQueue(new InputFIFOEntry, SFUConfig.INPUT_FIFO_DEPTH))
  
  input_fifo.io.enq_clock := io.enq_clock
  input_fifo.io.enq_reset := io.enq_reset
  input_fifo.io.enq.valid := io.valid_in
  input_fifo.io.enq.bits.opcode := io.opcode
  input_fifo.io.enq.bits.input := io.input
  input_fifo.io.enq.bits.task_id := io.task_id
  io.ready_in := input_fifo.io.enq.ready
  
  input_fifo.io.deq_clock := io.sfu_clock
  input_fifo.io.deq_reset := io.sfu_reset
  
  // === 输出异步FIFO ===
  val output_fifo = Module(new AsyncQueue(new OutputFIFOEntry, SFUConfig.OUTPUT_FIFO_DEPTH))
  
  output_fifo.io.enq_clock := io.sfu_clock
  output_fifo.io.enq_reset := io.sfu_reset
  
  output_fifo.io.deq_clock := io.deq_clock
  output_fifo.io.deq_reset := io.deq_reset
  output_fifo.io.deq.ready := io.ready_out
  io.valid_out := output_fifo.io.deq.valid
  io.output := output_fifo.io.deq.bits.output
  io.task_id_out := output_fifo.io.deq.bits.task_id
  
  // === SFU核心流水线（运行在sfu_clock） ===
  withClockAndReset(io.sfu_clock, io.sfu_reset) {
    val sfu = Module(new SpecialFunctionUnit(singleCycle = singleCycle))
    
    // 背压机制：输出FIFO满时停止处理
    // 这会传播背压到输入FIFO，最终通过io_ready_in告知外部系统
    val can_process = input_fifo.io.deq.valid && output_fifo.io.enq.ready
    input_fifo.io.deq.ready := output_fifo.io.enq.ready
    
    // 连接SFU核心
    sfu.io.opcode := input_fifo.io.deq.bits.opcode
    sfu.io.input := input_fifo.io.deq.bits.input
    sfu.io.valid_in := can_process
    sfu.io.task_id := input_fifo.io.deq.bits.task_id
    
    // 输出连接到输出FIFO
    output_fifo.io.enq.valid := sfu.io.valid_out
    output_fifo.io.enq.bits.output := sfu.io.output
    output_fifo.io.enq.bits.task_id := sfu.io.task_id_out
    
    // === 流水线打满策略 ===
    // busy信号应仅表示"能否接受新输入"，通过input_fifo的ready_in表示
    // 不再因为流水线有数据就阻止新输入，确保流水线保持满载
    // FIFO的背压机制自动管理流量控制：
    // - 当输入FIFO满时，ready_in=0，外部系统停止送入
    // - 当输出FIFO满时，输入FIFO背压输出FIFO，ready_in=0
    // - 这样流水线可以持续进料，实现最大吞吐
    io.busy := !input_fifo.io.enq.ready
  }
}

/** 同步模式SFU包装器：供测试使用，所有时钟域使用同一个主时钟 */
class SFUWrapperSync(singleCycle: Boolean = false) extends Module {
  val io = IO(new SFUInterface())
  
  val sfu = Module(new SFUWrapper(singleCycle = singleCycle))
  
  // 所有时钟域连接到主时钟
  sfu.io.enq_clock := clock
  sfu.io.enq_reset := reset.asBool
  sfu.io.sfu_clock := clock
  sfu.io.sfu_reset := reset.asBool
  sfu.io.deq_clock := clock
  sfu.io.deq_reset := reset.asBool
  
  // 数据信号直连
  sfu.io.opcode := io.opcode
  sfu.io.input := io.input
  sfu.io.valid_in := io.valid_in
  sfu.io.task_id := io.task_id
  io.ready_in := sfu.io.ready_in
  
  sfu.io.ready_out := io.ready_out
  io.output := sfu.io.output
  io.valid_out := sfu.io.valid_out
  io.task_id_out := sfu.io.task_id_out
  io.busy := sfu.io.busy
}

/** SFU监控模块：性能计数器 */
class SFUWithCounters extends Module {
  val io = IO(new Bundle {
    val opcode = Input(UInt(3.W))
    val input = Input(UInt(32.W))
    val valid_in = Input(Bool())
    val ready_in = Output(Bool())
    
    val output = Output(UInt(32.W))
    val valid_out = Output(Bool())
    val busy = Output(Bool())
    
    val total_ops = Output(UInt(32.W))
    val busy_cycles = Output(UInt(32.W))
    val stall_cycles = Output(UInt(32.W))
  })
  
  val sfu = Module(new SpecialFunctionUnit())
  
  sfu.io <> io
  
  val total_ops_reg = RegInit(0.U(32.W))
  val busy_cycles_reg = RegInit(0.U(32.W))
  val stall_cycles_reg = RegInit(0.U(32.W))
  
  when(io.valid_in && io.ready_in) {
    total_ops_reg := total_ops_reg + 1.U
  }
  
  when(io.busy) {
    busy_cycles_reg := busy_cycles_reg + 1.U
  }
  
  when(io.valid_in && !io.ready_in) {
    stall_cycles_reg := stall_cycles_reg + 1.U
  }
  
  io.total_ops := total_ops_reg
  io.busy_cycles := busy_cycles_reg
  io.stall_cycles := stall_cycles_reg
}

class SFUSingle extends SpecialFunctionUnit(singleCycle = true) {
  override def desiredName: String = "sfu_single"
}

/** 测试工具 */
object SFUTestUtils {
  
  def floatToRaw(f: Float): Long = {
    java.lang.Float.floatToIntBits(f).toLong & 0xFFFFFFFFL
  }
  
  def rawToFloat(bits: Long): Float = {
    java.lang.Float.intBitsToFloat((bits & 0xFFFFFFFFL).toInt)
  }
  
  val opcodeNames: Map[Int, String] = Map(
    0 -> "log2",
    1 -> "exp2",
    2 -> "sin",
    3 -> "cos",
    4 -> "rsqrt",
    5 -> "rcp",
    6 -> "tanh",
    7 -> "sqrt"
  )
  
  /** 操作函数映射（用于参考计算） */
  val opcodeFunctions: Map[Int, Float => Float] = Map(
    0 -> ((x: Float) => math.log(x).toFloat / math.log(2).toFloat),
    1 -> ((x: Float) => math.pow(2, x).toFloat),
    2 -> ((x: Float) => math.sin(x).toFloat),
    3 -> ((x: Float) => math.cos(x).toFloat),
    4 -> ((x: Float) => (1.0 / math.sqrt(x)).toFloat),
    5 -> ((x: Float) => (1.0 / x).toFloat),
    6 -> ((x: Float) => math.tanh(x).toFloat),
    7 -> ((x: Float) => math.sqrt(x).toFloat)
  )
  
  /** 计算误差 */
  def relativeError(actual: Float, expected: Float): Float = {
    if (expected == 0.0f) {
      if (actual == 0.0f) 0.0f else Float.PositiveInfinity
    } else {
      math.abs((actual - expected) / expected).toFloat
    }
  }
  
  /** 计算ULP误差 */
  def ulpError(actual: Float, expected: Float): Int = {
    val actualBits = java.lang.Float.floatToIntBits(actual)
    val expectedBits = java.lang.Float.floatToIntBits(expected)
    math.abs(actualBits - expectedBits)
  }
}
