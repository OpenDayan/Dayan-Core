package rvtng.fpmath.DPArray

import chisel3._
import chisel3.util._
import chisel3.experimental.hierarchy.{Definition, Instance}
import rvtng.utils.ClockGate

// ============================================================================
// DPArrayTop — 点积阵列顶层, tileRows×tileCols 的 DPTile 网格 (默认 4×2)
// ============================================================================
// 数据流设计 (链式, 杜绝任何行/列广播; 所有信号在 tile(r,c) 都偏移 r+c, 对角同步):
//
//   r = 纵向链 (out_*_down / out_b 链) 的 RegNext 累积延迟
//   c = 边界入口的 ShiftRegister 延迟 (复制成 tileCols 份, 按列号 0/1/... 递增)
//
//   ┌─ a / a_scale / a_u8_scale: 横向链 (向右).
//   │    入口的 tileRow skew (r 拍) 由**上游**完成, DPArrayTop 直接转发
//   │    io.in_a[r*bM..(r+1)*bM] → tile(r,0) (不做入口 ShiftRegister, 省连线/寄存器).
//   │    经横向 out_a 链 +c → tile(r,c) 得到 a @ r+c (r 来自上游, c 来自横向链)
//   │
//   ├─ b / b_scale / b_u8_scale: 纵向链 (向下).
//   │    入口的 tileCol skew (c 拍) 由**上游**完成, DPArrayTop 直接转发
//   │    io.in_b[c*bN..(c+1)*bN] → tile(0,c).
//   │    经纵向 out_b 链 +r → tile(r,c) 得到 b @ r+c (c 来自上游, r 来自纵向链)
//   │
//   ├─ 控制信号 (valid / mode_tf32/fp14/fp4/int4 / acc_idx / acc_clear /
//   │    writeback / dummy_writeback): 各 1 个 IO 输入 → 复制成 tileCols 份、
//   │    按列号 ShiftRegister (0/1/...) → 各列顶 tile(0,c); 再经纵向 out_*_down 链 +r
//   │    → tile(r,c) 得到控制 @ r+c. (与 a/b 同步; c 偏移由入口注入到各行 tile 的
//   │    状态机启动时刻, 故 DPTile 的 flow_reg_idx=(state+tileRow) 不含 -tileCol 仍正确.)
//   │
//   └─ 输出 (exp/frac/valid/clear): 各 tile 列纵向 drain (out_exp_to_down), 从底行 tile 直收;
//        不做延迟补偿 —— tile 列 tc 的底行输出天然比 tile 列 0 晚 tc 拍 (writeback 是 c-skew), 保留.
//
//   无内部扇出: 每个 tile 的输出只驱动 1 个下游 tile.
//   a/b 的行/列 skew 在上游; 控制信号的列 skew (c-skew) 仍在 DPArrayTop 边界 ShiftRegister 链上.
//
// ── 参数 ──────────────────────────────────────────────────────────────────
//   cM=16, cN=8, cK=32 (K 不分块, 完整在 DPArray 内归约), bM=bN=4
//   → tileRows = cM/bM = 4, tileCols = cN/bN = 2
// ============================================================================

class DPArrayTop(val cM: Int = 16, val cN: Int = 8, val cK: Int = 32,
                 val bM: Int = 4, val bN: Int = 4,
                 val fracWidth: Int = 32,
                 val dpLatency: Int = 7,
                 val numRegs: Int = 4) extends Module {

  val sum_width = fracWidth + 4
  val NUM_REGS  = numRegs   // 缓冲寄存器路数 (与 DPTile 一致)
  val tileRows  = cM / bM   // 默认 4
  val tileCols  = cN / bN   // 默认 2

  // ---- state 状态机常量 (原在 DPTile, 迁此) ----
  // 状态数 = tileRows × 4: Load(S0~S3, wb 门控) + Flow(S4~S(tileRows*4-1), 无条件),
  // 末态回绕 S0。窗口随 tileRows 扩展, 使底行能排空 tileRows 个行块。
  val NUM_STATES = tileRows * 4
  val stateWidth = log2Ceil(NUM_STATES)

  require(cM % bM == 0, s"cM=$cM must be divisible by bM=$bM")
  require(cN % bN == 0, s"cN=$cN must be divisible by bN=$bN")

  // ===========================================================================
  // IO
  // ===========================================================================
  val io = IO(new Bundle {
    // ---- 控制 (各 1 个 IO 输入; 内部复制成 tileCols 份 + 按列号 ShiftRegister) ----
    val in_valid            = Input(Bool())
    val in_mode_tf32        = Input(Bool())
    val in_mode_fp14        = Input(Bool())
    val in_mode_4bit        = Input(Bool())
    val in_mode_a_is_fp4    = Input(Bool())
    val in_mode_b_is_fp4    = Input(Bool())
    val in_mode_a_is_s4     = Input(Bool())
    val in_mode_b_is_s4     = Input(Bool())
    val in_writeback        = Input(Bool())
    val in_dummy_writeback  = Input(Bool())
    val in_acc_idx          = Input(UInt(2.W))   // 单个, 随 writeback 节奏纵向下传
    val in_acc_clear        = Input(Bool())

    // ---- a (cM 行) ----
    val in_a          = Input(Vec(cM, Vec(8, Vec(2, UInt(32.W)))))
    val in_scale_a    = Input(Vec(cM, Vec(8, SInt(9.W))))
    val in_u8_scale_a = Input(Vec(cM, SInt(9.W)))

    // ---- b (cN 列) ----
    val in_b          = Input(Vec(cN, Vec(8, Vec(2, UInt(32.W)))))
    val in_scale_b    = Input(Vec(cN, Vec(8, SInt(9.W))))
    val in_u8_scale_b = Input(Vec(cN, SInt(9.W)))

    // ---- 输出 (tileCols×bM×bN, 底行直收; tile 列 tc 天然晚 tc 拍, 不补偿) ----
    val out_exp   = Output(Vec(tileCols, Vec(bM, Vec(bN, SInt(10.W)))))
    val out_frac  = Output(Vec(tileCols, Vec(bM, Vec(bN, SInt(sum_width.W)))))
    val out_valid = Output(Vec(tileCols, Vec(bM, Vec(bN, Bool()))))
    val out_clear = Output(Vec(tileCols, Vec(bM, Vec(bN, Bool()))))
    val out_transmit_valid = Output(Vec(tileCols, Bool()))   // 各列底行产生: state 本拍相比上拍推进 且 上拍非 reset (见 DPTile)
  })

  // Entry contract before dpLatency/column/row skew.  DPTile repeats the
  // mutually-exclusive and state-window checks at the actual capture point;
  // these assertions make an invalid caller visible at the array boundary.
  when(!reset.asBool) {
    chisel3.assert(!(io.in_writeback && io.in_dummy_writeback),
      "DPArrayTop real and dummy collector tokens must be mutually exclusive.")
    chisel3.assert(!io.in_writeback || io.in_valid,
      "DPArrayTop real writeback must accompany a real compute beat.")
    chisel3.assert(!io.in_dummy_writeback || !io.in_valid,
      "DPArrayTop dummy writeback must not accompany a real compute beat.")
  }

  // ===========================================================================
  // 控制: 复制 tileCols 份 + 按列号 ShiftRegister → 各列顶 → 纵向链 (r+c)
  // ===========================================================================
  // 列 0 不延迟; 列 c 延迟 c 拍. 再经各列 out_*_down 链 +r → tile(r,c) 得 r+c.
  def skewed[T <: Data](sig: T, reset: T): Vec[T] = {
    val v = Wire(Vec(tileCols, chiselTypeOf(sig)))
    v(0) := sig
    for (c <- 1 until tileCols) v(c) := RegNext(v(c - 1), reset)
    v
  }
  val valid_col      = skewed(io.in_valid, false.B)
  val modeTf32_col   = skewed(io.in_mode_tf32, false.B)
  val modeFp14_col   = skewed(io.in_mode_fp14, false.B)
  val mode4Bit_col   = skewed(io.in_mode_4bit, false.B)
  val modeAIsFp4_col = skewed(io.in_mode_a_is_fp4, false.B)
  val modeBIsFp4_col = skewed(io.in_mode_b_is_fp4, false.B)
  val modeAIsS4_col  = skewed(io.in_mode_a_is_s4, false.B)
  val modeBIsS4_col  = skewed(io.in_mode_b_is_s4, false.B)
  // writeback / dummy_writeback 先打 dpLatency 拍再 c-skew: 让 wb 到达 tile(r,c) 的时刻
  // 对齐 DPUnit 的 out —— 数据到 tile 后经 DPUnit 流水 dpLatency 拍出 out, wb 同样延迟
  // dpLatency → wb 与 out 同拍到达 → DPTile Load 取到的 out 正是该数据的结果 (修空泡错位)。
  // valid/mode/acc_idx/acc_clear 不打 dpLatency (和数据同拍到 tile, 进 DPUnit s0)。
  // 用显式 RegNext 链 (带 reset false.B) 实现 dpLatency 拍延迟 (ShiftRegister 的 reset 重载在此处表现不当)。
  val wbDelayed    = (1 to dpLatency).foldLeft[Bool](io.in_writeback)((a, _) => RegNext(a, false.B))
  val dummyDelayed = (1 to dpLatency).foldLeft[Bool](io.in_dummy_writeback)((a, _) => RegNext(a, false.B))
  val writeback_col  = skewed(wbDelayed, false.B)
  val dummyWb_col    = skewed(dummyDelayed, false.B)
  val accIdx_col     = skewed(io.in_acc_idx, 0.U(2.W))
  val accClear_col   = skewed(io.in_acc_clear, false.B)

  // ===========================================================================
  // DPTile 网格 — 每个 DPTile 独立时钟门控
  // ===========================================================================
  val tiles = Array.ofDim[Instance[DPTile]](tileRows, tileCols)

  // ---- DPTile 定义模板: 所有 tile 参数与位置无关, 故仅 elaborate 一次 ----
  // @instantiable 模板只用 Definition 详化一次逻辑结构; 每个 Instance 各放其
  // gatedClock 域下 (外层 withClock), 使各 tile 的寄存器仍独立门控时钟。
  private val dpTileDef = Definition(new DPTile(bM, bN, fracWidth, numRegs = NUM_REGS))

  // ---- 各 tile state 观测 (不改对外 IO) ----
  // 每个 tile 的 state 存入命名数组, 供: (a) 波形查看 (dontTouch + suggestName state_r_c),
  // (b) 测试钻孔 (BoringUtils.tapAndRead(top.tileState(r)(c)))。此为主源 public 成员,
  // 不是 IO 端口, 不影响对外接口。
  val tileState = Array.ofDim[UInt](tileRows, tileCols)

  for (r <- 0 until tileRows; c <- 0 until tileCols) {
    // 本 tile 实际接收的计算 valid 与 collector token (writeback | dummy_writeback):
    // r=0 取本列 c-skew 后的值; r>0 取正上方 tile 的 out_*_down 链式输出。
    val tileValid   = if (r == 0) valid_col(c)     else tiles(r - 1)(c).io.out_valid_down
    val tileWb      = if (r == 0) writeback_col(c) else tiles(r - 1)(c).io.out_writeback_down
    val tileDummyWb = if (r == 0) dummyWb_col(c)   else tiles(r - 1)(c).io.out_dummy_writeback_down

    // 统一排空倒计时: 任一输入有效 (计算 valid 或 dummy_writeback) 即重新倒数
    // 覆盖 DPUnit 计算流水 + 输出排空状态机（保证在末尾S0时再有一拍时钟,这个时钟边沿要完成最后一次输出）
    // 4+tileRows*4 拍是安全覆盖的最小值
    val drainReload = 4 + tileRows * 4
    val drainCnt = RegInit(0.U(log2Ceil(drainReload + 1).W))
    drainCnt := Mux(tileValid || tileDummyWb, drainReload.U,
      Mux(drainCnt =/= 0.U, drainCnt - 1.U, 0.U))

    // 输入活跃或排空未结束才放行时钟; reset 期间无条件放行。
    val gateEna = tileValid || tileDummyWb || drainCnt =/= 0.U || reset.asBool
    // ICG 经伴生对象 apply 例化 (TE=DFT 测试使能 genTeSink, E=时钟使能, CK=主时钟, 返回值即门控时钟)。
    val gatedClock = ClockGate(ClockGate.genTeSink.cgen, gateEna, clock)
    tiles(r)(c) = withClock(gatedClock) {
      val tile_inst = Instance(dpTileDef)
      tile_inst.suggestName(s"tile_${r}_${c}")
      tile_inst
    }

    // DPTile的状态机逻辑，控制计算结果写入缓冲寄存器的时机，以及输出选择的时机。
    //   S0~S3: wb || dummy_wb 门控 (+1), 否则保持; S4~S(NUM_STATES-1): 无条件 +1; 末态回绕 S0.
    withClock(gatedClock) {
      val state = RegInit(0.U(stateWidth.W))
      val state_next = Wire(UInt(stateWidth.W))
      state_next := state
      // S0..S3 always wait for a collector token, including S3 when a
      // single tile row makes it the terminal state. Only Flow runs freely.
      when (state > 3.U || tileWb || tileDummyWb) {
        when (state === (NUM_STATES - 1).U) {
          state_next := 0.U
        }.otherwise {
          state_next := state + 1.U
        }
      }
      state := state_next

      // prev_state: state 的 1 拍延迟 (RegNext 带 reset 初值 0), 用于末态→S0 回环放行
      val prev_state = RegNext(state, 0.U(stateWidth.W))

      // flow_reg_idx: 由 state 派生, 用于选择哪路寄存器承接上方输入并向下方输出
      val flow_reg_idx = (state + r.U - tileRows.U)(1, 0)

      // is_load / is_flow: 控制待输出结果的接收和流动
      //   is_load:  对应序号的reg需要从本Tile内部的DPArray接收计算结果
      //   is_flow:  对应序号的reg需要承接上方输入并向下方输出
      //             state>=tileRows - r 时输出；额外有 末态→S0 回环放行 (prev_state===末态) 排空底行残留
      val is_load = Wire(Vec(NUM_REGS, Bool()))
      val is_flow = Wire(Vec(NUM_REGS, Bool()))
      for (i <- 0 until NUM_REGS) {
        is_load(i) := (state <= 3.U) && tileWb && (state === i.U)
        is_flow(i) := (flow_reg_idx === i.U) &&
          ((state >= (tileRows - r).U) || (prev_state === (NUM_STATES - 1).U))
      }

      // ---- transmit_valid: 仅底行产生，用于表明本拍DPArrayTop正在做输出
      if (r == tileRows - 1) {
        val prev_reset    = RegNext(reset.asBool, true.B)
        val state_changed = state =/= prev_state
        io.out_transmit_valid(c) := state_changed && !prev_reset
      }

      tiles(r)(c).io.flow_reg_idx := flow_reg_idx
      tiles(r)(c).io.is_load      := is_load
      tiles(r)(c).io.is_flow      := is_flow

      // 观测: 保存本 tile 的 state 到命名数组 (波形 + 测试钻孔), 不改对外 IO
      tileState(r)(c) = state
      tileState(r)(c).suggestName(s"state_${r}_${c}")
      chisel3.dontTouch(tileState(r)(c))
    }
  }

  for (r <- 0 until tileRows; c <- 0 until tileCols) {
    val t = tiles(r)(c)
    if (r == 0) {
      // 顶行: 取本列 c-skew 后的值
      t.io.in_valid            := valid_col(c)
      t.io.in_mode_tf32        := modeTf32_col(c)
      t.io.in_mode_fp14        := modeFp14_col(c)
      t.io.in_mode_4bit        := mode4Bit_col(c)
      t.io.in_mode_a_is_fp4    := modeAIsFp4_col(c)
      t.io.in_mode_b_is_fp4    := modeBIsFp4_col(c)
      t.io.in_mode_a_is_s4     := modeAIsS4_col(c)
      t.io.in_mode_b_is_s4     := modeBIsS4_col(c)
      t.io.in_writeback        := writeback_col(c)
      t.io.in_dummy_writeback  := dummyWb_col(c)
      t.io.in_acc_idx          := accIdx_col(c)
      t.io.in_acc_clear        := accClear_col(c)
    } else {
      // 非顶行: 取正上方 tile 的 out_*_down
      val up = tiles(r - 1)(c)
      t.io.in_valid            := up.io.out_valid_down
      t.io.in_mode_tf32        := up.io.out_mode_tf32_down
      t.io.in_mode_fp14        := up.io.out_mode_fp14_down
      t.io.in_mode_4bit        := up.io.out_mode_4bit_down
      t.io.in_mode_a_is_fp4    := up.io.out_mode_a_is_fp4_down
      t.io.in_mode_b_is_fp4    := up.io.out_mode_b_is_fp4_down
      t.io.in_mode_a_is_s4     := up.io.out_mode_a_is_s4_down
      t.io.in_mode_b_is_s4     := up.io.out_mode_b_is_s4_down
      t.io.in_writeback        := up.io.out_writeback_down
      t.io.in_dummy_writeback  := up.io.out_dummy_writeback_down
      t.io.in_acc_idx          := up.io.out_acc_idx_down
      t.io.in_acc_clear        := up.io.out_acc_clear_down
    }
  }

  // ===========================================================================
  // a: 按 tileRow 斜注入到每行 col0 头 → 横向链 (向右, r+c)
  // ===========================================================================
  for (r <- 0 until tileRows) {
    // a 入口: 上游已按 tileRow 做 r 拍 skew, DPArrayTop 直接转发给第一列 tile(r,0) (省连线/寄存器)
    val aRow   = VecInit.tabulate(bM)(i => io.in_a(r * bM + i))
    val scARow = VecInit.tabulate(bM)(i => io.in_scale_a(r * bM + i))
    val u8ARow = VecInit.tabulate(bM)(i => io.in_u8_scale_a(r * bM + i))
    tiles(r)(0).io.in_a          := aRow
    tiles(r)(0).io.in_scale_a    := scARow
    tiles(r)(0).io.in_u8_scale_a := u8ARow
    for (c <- 1 until tileCols) {
      tiles(r)(c).io.in_a          := tiles(r)(c - 1).io.out_a
      tiles(r)(c).io.in_scale_a    := tiles(r)(c - 1).io.out_scale_a
      tiles(r)(c).io.in_u8_scale_a := tiles(r)(c - 1).io.out_u8_scale_a
    }
  }

  // ===========================================================================
  // b: 按 tileCol 斜注入到每列 row0 头 → 纵向链 (向下, r+c)
  // ===========================================================================
  for (c <- 0 until tileCols) {
    // b 入口: 上游已按 tileCol 做 c 拍 skew, DPArrayTop 直接转发给第一行 tile(0,c)
    val bCol   = VecInit.tabulate(bN)(i => io.in_b(c * bN + i))
    val scBCol = VecInit.tabulate(bN)(i => io.in_scale_b(c * bN + i))
    val u8BCol = VecInit.tabulate(bN)(i => io.in_u8_scale_b(c * bN + i))
    tiles(0)(c).io.in_b          := bCol
    tiles(0)(c).io.in_scale_b    := scBCol
    tiles(0)(c).io.in_u8_scale_b := u8BCol
    for (r <- 1 until tileRows) {
      tiles(r)(c).io.in_b          := tiles(r - 1)(c).io.out_b
      tiles(r)(c).io.in_scale_b    := tiles(r - 1)(c).io.out_scale_b
      tiles(r)(c).io.in_u8_scale_b := tiles(r - 1)(c).io.out_u8_scale_b
    }
  }

  // ===========================================================================
  // 输出排空: 各列纵向 drain; 顶行 from_up = 0
  // ===========================================================================
  for (c <- 0 until tileCols) {
    tiles(0)(c).io.in_data_valid_from_up := false.B
    tiles(0)(c).io.in_data_clear_from_up := false.B
    tiles(0)(c).io.in_exp_from_up  := VecInit.fill(bM)(VecInit.fill(bN)(0.S(10.W)))
    tiles(0)(c).io.in_frac_from_up := VecInit.fill(bM)(VecInit.fill(bN)(0.S(sum_width.W)))
    for (r <- 1 until tileRows) {
      val up = tiles(r - 1)(c)
      tiles(r)(c).io.in_data_valid_from_up := up.io.out_data_valid_to_down
      tiles(r)(c).io.in_data_clear_from_up := up.io.out_data_clear_to_down
      tiles(r)(c).io.in_exp_from_up  := up.io.out_exp_to_down
      tiles(r)(c).io.in_frac_from_up := up.io.out_frac_to_down
    }
  }

  // ===========================================================================
  // 输出收集: 底行直收 (不加延迟补偿; tile 列 tc 天然晚 tc 拍)
  // ===========================================================================
  for (tc <- 0 until tileCols; r <- 0 until bM; c <- 0 until bN) {
    val bottom = tiles(tileRows - 1)(tc)
    io.out_exp(tc)(r)(c)   := bottom.io.out_exp_to_down(r)(c)
    io.out_frac(tc)(r)(c)  := bottom.io.out_frac_to_down(r)(c)
    io.out_valid(tc)(r)(c) := bottom.io.out_data_valid_to_down
    io.out_clear(tc)(r)(c) := bottom.io.out_data_clear_to_down
  }

  // 顶层 genTeSrc: 收集上网格内所有 genTeSink 的 TE 钻孔并清空全局 teQueue,
  // 防止同 JVM 多 elaborate 时 teQueue 静态累积导致内存持续增长 (OOM)。
  // cgen 暂接 false.B (本模块无真实 DFT 使能源); 钻孔机制保留, 可由真正顶层接 dft.cgen 驱动各 DPTile TE。
  private val cg = ClockGate.genTeSrc
  dontTouch(cg)
  cg.cgen := false.B
}
