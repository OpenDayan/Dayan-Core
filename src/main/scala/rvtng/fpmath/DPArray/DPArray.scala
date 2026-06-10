package rvtng.fpmath.DPArray

import chisel3._
import chisel3.experimental.hierarchy.{Definition, Instance, instantiable, public}
import chisel3.util._

// ============================================================================
// DPArray — 可配置 rows×cols DPUnit 网格
// ============================================================================
// 将 DPUnit 按 rows×cols 网格排列，采用全局广播拓扑：
// a / u4_scale_a / u8_scale_a 按行广播（同行所有列共享），b / u4_scale_b / u8_scale_b 按列广播（同列所有行共享）。
// valid / mode 全局广播至所有单元。
//
// ── 广播拓扑 ────────────────────────────────────────────────────────
//
//   in_a[0] ──→ [0,0]  [0,1]  [0,2]  ...  [0,cols-1]
//   in_a[1] ──→ [1,0]  [1,1]  [1,2]  ...  [1,cols-1]
//   ...
//
//   in_b[0] ──→ [0,0]  [1,0]  [2,0]  ...  [rows-1,0]
//   in_b[1] ──→ [0,1]  [1,1]  [2,1]  ...  [rows-1,1]
//   ...
//
//   所有 DPUnit 为纯输入单元，输入均由 DPArray IO 直接驱动（星型扇出）。
//
// ── 输入 ────────────────────────────────────────────────────────────
//
//   共享:    in_valid, in_mode_* (全局广播至所有单元)
//   行输入:  in_a, in_u4_scale_a, in_u8_scale_a — Vec(rows, ...) 每行一个，广播至该行所有列
//   列输入:  in_b, in_u4_scale_b, in_u8_scale_b — Vec(cols, ...) 每列一个，广播至该列所有行
//
// ── 输出 ────────────────────────────────────────────────────────────
//
//   out_sum:     Vec(rows, Vec(cols, SInt(sum_width.W)))
//   out_exp:     Vec(rows, Vec(cols, SInt(10.W)))
//   out_frac:    Vec(rows, Vec(cols, SInt(sum_width.W)))
//   out_valid:   Vec(rows, Vec(cols, Bool()))
//   out_clear:   Vec(rows, Vec(cols, Bool()))
//
// ── 参数 ────────────────────────────────────────────────────────────
//
//   rows:       行数（默认 8）
//   cols:       列数（默认 8）
//   fracWidth:  尾数位宽（默认 32）
// ============================================================================

@instantiable
class DPArray(val rows: Int = 8, val cols: Int = 8,
              val fracWidth: Int = 32) extends Module {

  val sum_width = fracWidth + 4

  // =========================================================================
  // IO
  // =========================================================================

  @public val io = IO(new Bundle {
    // ---- 共享输入 (全局广播) ----
    val in_valid      = Input(Bool())
    val in_mode_tf32  = Input(Bool())
    val in_mode_fp14  = Input(Bool())
    val in_mode_4bit = Input(Bool())
    val in_mode_a_is_fp4 = Input(Bool())
    val in_mode_b_is_fp4 = Input(Bool())
    val in_mode_a_is_s4 = Input(Bool())
    val in_mode_b_is_s4 = Input(Bool())

    // ---- 行输入 (每行一个, 广播至该行所有列) ----
    val in_a          = Input(Vec(rows, Vec(8, Vec(2, UInt(32.W)))))
    val in_u4_scale_a = Input(Vec(rows, Vec(8, SInt(9.W))))

    // ---- 列输入 (每列一个, 广播至该列所有行) ----
    val in_b          = Input(Vec(cols, Vec(8, Vec(2, UInt(32.W)))))
    val in_u4_scale_b = Input(Vec(cols, Vec(8, SInt(9.W))))

    // ---- s4 u8 scale (行/列广播, 每 DPUnit 一份) ----
    val in_u8_scale_a = Input(Vec(rows, SInt(9.W)))
    val in_u8_scale_b = Input(Vec(cols, SInt(9.W)))

    // ---- 累加寄存器控制 ----
    val in_acc_idx   = Input(UInt(2.W))
    val in_acc_clear = Input(Bool())

    // ---- 输出 ----
    val out_sum     = Output(Vec(rows, Vec(cols, SInt(sum_width.W))))
    val out_exp     = Output(Vec(rows, Vec(cols, SInt(10.W))))
    val out_frac    = Output(Vec(rows, Vec(cols, SInt(sum_width.W))))
    val out_valid   = Output(Vec(rows, Vec(cols, Bool())))
    val out_clear   = Output(Vec(rows, Vec(cols, Bool())))
  })

  // =========================================================================
  // DPUnit 网格实例化
  // =========================================================================

  private val dpUnitDef = Definition(new DPUnit(fracWidth))

  val units = Seq.tabulate(rows)(r =>
    Seq.tabulate(cols) { c =>
      val unit = Instance(dpUnitDef)
      unit.suggestName(s"unit_${r}_${c}")
      unit
    })

  // =========================================================================
  // Stage 0→1 共享乘法操作数寄存器
  // A 每行只寄存一份，B 每列只寄存一份，再广播到同行/同列的所有 DPUnit。
  // =========================================================================

  val s0_a = VecInit.tabulate(rows)(r =>
    VecInit.tabulate(16)(lane => io.in_a(r)(lane / 2)(lane % 2)))
  val s0_b = VecInit.tabulate(cols)(c =>
    VecInit.tabulate(16)(lane => io.in_b(c)(lane / 2)(lane % 2)))
  val s0_mul_a = VecInit.tabulate(rows)(r =>
    DPUnitOperand.selectMultiplierOperand(
      s0_a(r),
      io.in_mode_tf32,
      io.in_mode_fp14,
      io.in_mode_a_is_fp4,
      io.in_mode_a_is_s4,
      leftOperand = true))
  val s0_mul_b = VecInit.tabulate(cols)(c =>
    DPUnitOperand.selectMultiplierOperand(
      s0_b(c),
      io.in_mode_tf32,
      io.in_mode_fp14,
      io.in_mode_b_is_fp4,
      io.in_mode_b_is_s4,
      leftOperand = false))
  val s1_mul_a = RegEnable(s0_mul_a, io.in_valid)
  val s1_mul_b = RegEnable(s0_mul_b, io.in_valid)

  // =========================================================================
  // 共享输入 (全局广播)
  // =========================================================================

  for (r <- 0 until rows; c <- 0 until cols) {
    units(r)(c).io.s0_valid      := io.in_valid
    units(r)(c).io.s0_mode_tf32  := io.in_mode_tf32
    units(r)(c).io.s0_mode_fp14  := io.in_mode_fp14
    units(r)(c).io.s0_mode_4bit := io.in_mode_4bit
    units(r)(c).io.s0_mode_a_is_fp4 := io.in_mode_a_is_fp4
    units(r)(c).io.s0_mode_b_is_fp4 := io.in_mode_b_is_fp4
    units(r)(c).io.s0_mode_a_is_s4 := io.in_mode_a_is_s4
    units(r)(c).io.s0_mode_b_is_s4 := io.in_mode_b_is_s4
  }

  // =========================================================================
  // 广播连线 — a / scale_a 按行广播至该行所有列
  // =========================================================================

  for (r <- 0 until rows; c <- 0 until cols) {
    units(r)(c).io.s0_a           := s0_a(r)
    units(r)(c).io.s0_u4_scale_a  := io.in_u4_scale_a(r)
    units(r)(c).io.s1_mul_a       := s1_mul_a(r)
    units(r)(c).io.s4_u8_scale_a  := io.in_u8_scale_a(r)
  }

  // =========================================================================
  // 广播连线 — b / scale_b 按列广播至该列所有行
  // =========================================================================

  for (r <- 0 until rows; c <- 0 until cols) {
    units(r)(c).io.s0_b           := s0_b(c)
    units(r)(c).io.s0_u4_scale_b  := io.in_u4_scale_b(c)
    units(r)(c).io.s1_mul_b       := s1_mul_b(c)
    units(r)(c).io.s4_u8_scale_b  := io.in_u8_scale_b(c)
  }

  // =========================================================================
  // 累加寄存器控制 (默认: 寄存器 0, 不清零)
  // =========================================================================

  for (r <- 0 until rows; c <- 0 until cols) {
    units(r)(c).io.s0_acc_idx   := io.in_acc_idx
    units(r)(c).io.s0_acc_clear := io.in_acc_clear
  }

  // =========================================================================
  // 输出连线
  // =========================================================================

  for (r <- 0 until rows; c <- 0 until cols) {
    io.out_sum(r)(c)     := units(r)(c).io.s7_frac
    io.out_exp(r)(c)     := units(r)(c).io.s7_exp
    io.out_frac(r)(c)    := units(r)(c).io.s7_frac
    io.out_valid(r)(c)   := units(r)(c).io.s7_valid
    io.out_clear(r)(c)   := units(r)(c).io.s7_clear
  }
}
