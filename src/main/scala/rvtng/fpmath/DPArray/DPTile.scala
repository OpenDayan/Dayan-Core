package rvtng.fpmath.DPArray

import chisel3._
import chisel3.util._
import chisel3.experimental.hierarchy.{Definition, Instance, instantiable, public}

// ============================================================================
// DPTile — 封装 DPArray 的 Tile 模块 (bM×bN = 4×4)
// ============================================================================
// DPTile 位于 DPArrayTop 和 DPArray 之间，负责:
//   1. 封装一个 bM×bN 的 DPArray 进行局部同步计算
//   2. 内部维护 numRegs 路缓冲寄存器，专职负责向下的数据流动
//   3. 控制信号 (valid/mode) 纵向流动 (从上到下经过每个 Tile)
//   4. 累加器控制信号 (acc_idx/acc_clear) 同样纵向流动
//
// ── 模块层次 ──────────────────────────────────────────────────────────
//
//   MatExec
//   └─ DPArrayTop  (cM×cN×cK 阵列, 管理 Tile 网格和纵向流动)
//      └─ DPTile   (bM×bN=4×4 局部封装, 内部 numRegs 路寄存器)
//         └─ DPArray (bM×bN 局部同步计算, 接口不变, 规模缩小)
//            └─ DPUnit (tM=2,tN=2,tK=2 最细粒度计算, 内部 4 路累加寄存器)
//
// ── state 状态机已迁至 DPArrayTop ─────────────────────────────────────
//
//   16 状态机的状态与 state 推导的 flow_reg_idx / is_load / is_flow /
//   transmit_valid 均迁到 DPArrayTop 的 for 循环中 (在该 tile 的 gatedClock
//   域内), 使 DPTile 参数与位置无关, 从而可用 @instantiable 模板只
//   elaborate 一次。DPTile 仅保留:
//     - 4 路缓冲寄存器的写入消费端: 按输入 is_load / is_flow 决定写哪路
//     - 输出选择: 按输入 flow_reg_idx 组合选出输出寄存器 (脉动下移)
//     - 横向/纵向传播链 (a/b/控制信号/writeback 的 RegNext)
//
// ── 寄存器写入 (由 DPArrayTop 驱动) ──────────────────────────────────
//
//   每个时钟沿, 对每个 reg(i):
//     is_load(i): reg(i) ← DPArray 输出 (Load 优先)
//     is_flow(i): reg(i) ← 上方 Tile 数据 (refill, 脉动下移)
//   二者由 DPArrayTop 在 gatedClock 域内按 state 产生, 语义与迁移前一致。
//
// ── 参数 ──────────────────────────────────────────────────────────────
//
//   bM:        Tile 行数 (默认 4)
//   bN:        Tile 列数 (默认 4)
//   fracWidth: 尾数位宽 (默认 32)
//   numRegs:   缓冲寄存器路数 (默认 4, 与 DPArrayTop 的 NUM_REGS 一致)
// ============================================================================

@instantiable
class DPTile(val bM: Int = 4, val bN: Int = 4,
             val fracWidth: Int = 32,
             val numRegs: Int = 4) extends Module {
  val sum_width = fracWidth + 4
  val NUM_REGS  = numRegs   // 缓冲寄存器路数

  // =========================================================================
  // IO
  // =========================================================================

  @public val io = IO(new Bundle {
    // ---- 控制信号输入 (从上方 Tile 或 DPArrayTop 流入) ----
    val in_valid      = Input(Bool())
    val in_mode_tf32  = Input(Bool())
    val in_mode_fp14  = Input(Bool())
    val in_mode_4bit = Input(Bool())
    val in_mode_a_is_fp4 = Input(Bool())
    val in_mode_b_is_fp4 = Input(Bool())
    val in_mode_a_is_s4 = Input(Bool())
    val in_mode_b_is_s4 = Input(Bool())

    // ---- 控制信号输出 (向下方 Tile 流出) ----
    val out_valid_down     = Output(Bool())
    val out_mode_tf32_down = Output(Bool())
    val out_mode_fp14_down = Output(Bool())
    val out_mode_4bit_down = Output(Bool())
    val out_mode_a_is_fp4_down = Output(Bool())
    val out_mode_b_is_fp4_down = Output(Bool())
    val out_mode_a_is_s4_down = Output(Bool())
    val out_mode_b_is_s4_down = Output(Bool())

    // ---- 累加器控制信号 (从上方流入) ----
    val in_acc_idx   = Input(UInt(2.W))
    val in_acc_clear = Input(Bool())

    // ---- 累加器控制信号输出 (向下方 Tile 流出) ----
    val out_acc_idx_down   = Output(UInt(2.W))
    val out_acc_clear_down = Output(Bool())

    // ---- Writeback 信号 ----
    // 每组按 C0~C3 顺序接收 4 个 token：writeback 捕获对应累加结果，
    // dummy_writeback 占用缺席槽并推进相位，但不捕获计算结果。
    // 两者均为 0 时，S0~S3 保持并等待，token 不要求连续四拍到达。
    // 接收完 4 个 token 后自动排空其余行；单 tile 行没有额外排空阶段。
    // 上游须保证槽位顺序，并在排空窗口结束后才提交下一组 token。
    val in_writeback       = Input(Bool())
    val in_dummy_writeback = Input(Bool())

    // ---- Writeback 纵向传递 (内部 RegNext 1 拍, 向下方 Tile 流出) ----
    val out_writeback_down       = Output(Bool())
    val out_dummy_writeback_down = Output(Bool())

    // ---- 寄存器写入控制 (来自 DPArrayTop, gatedClock 域) ----
    // state 状态机在 DPArrayTop 侧, 此处仅消费其结果决定缓冲寄存器写入。
    val flow_reg_idx = Input(UInt(2.W))                 // 输出/refill 寄存器选择 (行相位对齐后的 flow 索引)
    val is_load      = Input(Vec(NUM_REGS, Bool()))     // reg(i) 捕获 DPArray 输出
    val is_flow      = Input(Vec(NUM_REGS, Bool()))     // reg(i) 从上方 refill (脉动下移)

    // ---- 数据输入 ----
    // a 数据: bM 行, 每行固定 16 路 (按 8 对组织)
    // in_scale_a / in_u8_scale_a 透传给 DPArray (FP14/MXFP8 模式用)
    val in_a       = Input(Vec(bM, Vec(8, Vec(2, UInt(32.W)))))
    val in_scale_a = Input(Vec(bM, Vec(8, SInt(9.W))))
    val in_u8_scale_a = Input(Vec(bM, SInt(9.W)))

    // ---- a 数据横向右传 (脉动: 内部 RegNext 1 拍后送给右侧 Tile) ----
    val out_a          = Output(Vec(bM, Vec(8, Vec(2, UInt(32.W)))))
    val out_scale_a    = Output(Vec(bM, Vec(8, SInt(9.W))))
    val out_u8_scale_a = Output(Vec(bM, SInt(9.W)))

    // b 数据: bN 列, 每列固定 16 路 (按 8 对组织)
    val in_b       = Input(Vec(bN, Vec(8, Vec(2, UInt(32.W)))))
    val in_scale_b = Input(Vec(bN, Vec(8, SInt(9.W))))
    val in_u8_scale_b = Input(Vec(bN, SInt(9.W)))

    // ---- b 数据纵向下传 (脉动: 内部 RegNext 1 拍后送给下方 Tile) ----
    val out_b          = Output(Vec(bN, Vec(8, Vec(2, UInt(32.W)))))
    val out_scale_b    = Output(Vec(bN, Vec(8, SInt(9.W))))
    val out_u8_scale_b = Output(Vec(bN, SInt(9.W)))

    // ---- 纵向数据流: 从上方 Tile 输入 ----
    val in_data_valid_from_up = Input(Bool())
    val in_data_clear_from_up = Input(Bool())
    val in_exp_from_up  = Input(Vec(bM, Vec(bN, SInt(10.W))))
    val in_frac_from_up = Input(Vec(bM, Vec(bN, SInt(sum_width.W))))

    // ---- 纵向数据流: 向下方 Tile 输出 ----
    val out_data_valid_to_down = Output(Bool())   // 数据有效 (载荷意义, 可因补零/小矩阵为假)
    val out_data_clear_to_down = Output(Bool())
    val out_exp_to_down        = Output(Vec(bM, Vec(bN, SInt(10.W))))
    val out_frac_to_down       = Output(Vec(bM, Vec(bN, SInt(sum_width.W))))
  })

  // =========================================================================
  // DPArray 实例化 — bM×bN 局部同步计算阵列
  // =========================================================================

  val dpArray = Module(new DPArray(bM, bN, fracWidth))

  dpArray.io.in_valid      := io.in_valid
  dpArray.io.in_mode_tf32  := io.in_mode_tf32
  dpArray.io.in_mode_fp14  := io.in_mode_fp14
  dpArray.io.in_mode_4bit := io.in_mode_4bit
  dpArray.io.in_mode_a_is_fp4 := io.in_mode_a_is_fp4
  dpArray.io.in_mode_b_is_fp4 := io.in_mode_b_is_fp4
  dpArray.io.in_mode_a_is_s4 := io.in_mode_a_is_s4
  dpArray.io.in_mode_b_is_s4 := io.in_mode_b_is_s4
  dpArray.io.in_a           := io.in_a
  dpArray.io.in_u4_scale_a  := io.in_scale_a   // DPArray 端口名为 in_u4_scale_a (DPTile 对外仍叫 in_scale_a)
  dpArray.io.in_b           := io.in_b
  dpArray.io.in_u4_scale_b  := io.in_scale_b   // DPArray 端口名为 in_u4_scale_b
  dpArray.io.in_u8_scale_a  := io.in_u8_scale_a
  dpArray.io.in_u8_scale_b  := io.in_u8_scale_b
  dpArray.io.in_acc_idx     := io.in_acc_idx
  dpArray.io.in_acc_clear   := io.in_acc_clear

  // =========================================================================
  // 缓冲寄存器
  // =========================================================================
  // 每路存储完整的 bM×bN 个 DPUnit 的 exp/frac/valid/clear。
  // 写入由 DPArrayTop 驱动的 is_load (从 DPArray 输出捕获) 与 is_flow (从上方 refill) 控制。

  // exp/frac 由 valid/clear 元数据限定，数据通路本身不复位。
  val reg_exp   = Reg(Vec(NUM_REGS, Vec(bM, Vec(bN, SInt(10.W)))))
  val reg_frac  = Reg(Vec(NUM_REGS, Vec(bM, Vec(bN, SInt(sum_width.W)))))
  val reg_valid = RegInit(VecInit.fill(NUM_REGS)(false.B))
  val reg_clear = RegInit(VecInit.fill(NUM_REGS)(false.B))

  // =========================================================================
  // 缓冲寄存器写入: Load 与脉动下移 (refill) 合并, 按寄存器逐路写入
  // =========================================================================
  // - Load:  is_load(i) 时 reg(i) ← DPArray 输出
  // - refill: is_flow(i) 时 reg(i) ← 上方 Tile 数据 (脉动下移; 顶行上方=0 → 排空)
  // is_load / is_flow 由 DPArrayTop 按 state 产生 (Load 优先, 见 DPArrayTop)。

  for (i <- 0 until NUM_REGS) {
    when (io.is_load(i)) {
      // Load: 捕获 DPArray 输出到 reg(i)
      for (r <- 0 until bM) {
        for (c <- 0 until bN) {
          reg_exp(i)(r)(c)  := dpArray.io.out_exp(r)(c)   // 首拍 writeback 到达时 DPUnit 必须传出 0 号结果
          reg_frac(i)(r)(c) := dpArray.io.out_frac(r)(c)
        }
      }
      reg_valid(i) := dpArray.io.out_valid(0)(0)
      reg_clear(i) := dpArray.io.out_clear(0)(0)
    }.elsewhen (io.is_flow(i)) {
      // refill: 上方 Tile 数据下移到 reg(i) (脉动排空)
      reg_exp(i)   := io.in_exp_from_up
      reg_frac(i)  := io.in_frac_from_up
      reg_valid(i) := io.in_data_valid_from_up
      reg_clear(i) := io.in_data_clear_from_up
    }
  }

  // =========================================================================
  // 纵向传输输出 (Flow)
  // =========================================================================
  // 始终按输入 flow_reg_idx 组合选出输出寄存器 (含数据有效位 reg_valid, 可因补零/小矩阵为假)。
  // flow_reg_idx 由 DPArrayTop 的 state 派生, 与本 tile 行相位对齐。

  io.out_exp_to_down        := reg_exp(io.flow_reg_idx)
  io.out_frac_to_down       := reg_frac(io.flow_reg_idx)
  io.out_data_valid_to_down := reg_valid(io.flow_reg_idx)
  io.out_data_clear_to_down := reg_clear(io.flow_reg_idx)

  // =========================================================================
  // 控制信号纵向流动
  // =========================================================================
  // valid / mode / acc_idx / acc_clear 在 Tile 之间纵向流动，
  // 每个 Tile 增加一个周期的延迟 (RegNext)。

  io.out_valid_down      := RegNext(io.in_valid, false.B)
  io.out_mode_tf32_down  := RegNext(io.in_mode_tf32, false.B)
  io.out_mode_fp14_down  := RegNext(io.in_mode_fp14, false.B)
  io.out_mode_4bit_down := RegNext(io.in_mode_4bit, false.B)
  io.out_mode_a_is_fp4_down := RegNext(io.in_mode_a_is_fp4, false.B)
  io.out_mode_b_is_fp4_down := RegNext(io.in_mode_b_is_fp4, false.B)
  io.out_mode_a_is_s4_down := RegNext(io.in_mode_a_is_s4, false.B)
  io.out_mode_b_is_s4_down := RegNext(io.in_mode_b_is_s4, false.B)
  io.out_acc_idx_down    := RegNext(io.in_acc_idx, 0.U)   // acc_idx 纵向传递, 内部 RegNext 1 拍
  io.out_acc_clear_down  := RegNext(io.in_acc_clear, false.B)

  // writeback / dummy_writeback 纵向传递: 内部 RegNext 1 拍后向下方 Tile 流出 (带 false.B reset, 避免仿真随机初值漏写回)
  io.out_writeback_down       := RegNext(io.in_writeback, false.B)
  io.out_dummy_writeback_down := RegNext(io.in_dummy_writeback, false.B)

  // =========================================================================
  // a/b 数据脉动传递 — 脉动延迟由 DPTile 内部的 RegNext 提供
  // =========================================================================
  // a 相关 (in_a/in_scale_a/in_u8_scale_a): 内部 RegNext 1 拍后横向右传给右侧 Tile。
  // b 相关 (in_b/in_scale_b/in_u8_scale_b): 内部 RegNext 1 拍后纵向下传给下方 Tile。
  // (DPArray 的输入仍直接取本 Tile 的 in_*, 不受影响; out_* 仅供相邻 Tile 链式相接)
  io.out_a          := RegNext(io.in_a)
  io.out_scale_a    := RegNext(io.in_scale_a)
  io.out_u8_scale_a := RegNext(io.in_u8_scale_a)
  io.out_b          := RegNext(io.in_b)
  io.out_scale_b    := RegNext(io.in_scale_b)
  io.out_u8_scale_b := RegNext(io.in_u8_scale_b)
}
