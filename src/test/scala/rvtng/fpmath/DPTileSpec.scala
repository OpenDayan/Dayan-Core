package rvtng.fpmath

import chisel3._
import chisel3.util.log2Ceil
import chisel3.util.ShiftRegister
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.Cli.EmitVcd
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.fpmath.DPArray.DPTile

// ============================================================================
// DPTileSpec — DPTile 脉动数据流 + 4-Tile 纵向列排空波验证
// ============================================================================
// 数据流结构 (脉动阵列, DPArray.scala 不可动, 所有延迟在 DPTile 内部):
//   - a 相关 (in_a/in_scale_a/in_u8_scale_a): DPTile 内部 RegNext 1 拍后 **横向右传**
//     (out_a/...)。harness 中 io.in_a 宽 aWide=NTILES*bM, 按 bM 切成 NTILES 个 slab,
//     从上到下 tile(r) 取 slab r = in_a[r*bM:(r+1)*bM], 入口前置 r 拍延迟
//     (ShiftRegister(_, r)), 以匹配 b 的纵向传递 (tile(r) 处 a、b 都延迟 r 拍, 同步到达)。
//   - b 相关 (in_b/in_scale_b/in_u8_scale_b): DPTile 内部 RegNext 1 拍后 **纵向下传**
//     (out_b/out_scale_b/out_u8_scale_b)。harness 中 b 纵向链式相接:
//       tile(0).in_b <- io.in_b ; tile(r+1).in_b <- tile(r).out_b
//     故 tile(r) 看到的 b 自然延迟 r 拍。
//   - acc_idx: DPTile 内部 RegNext 1 拍纵向下传 (out_acc_idx_down), harness 纵向链式。
//
// 控制信号 (valid/mode/acc_clear) 与 writeback 仍纵向流动; 数据结果 (exp/frac) 纵向
// 流动复现 GIF 排空波 (第一轮 F00~F16)。核心断言 = 每个 tile 的 4 路 reg_valid occupancy。
// ============================================================================

/** 4-Tile 纵向列探针: a 纵向链式 + b 入口斜注入, 复现脉动数据流与排空波 */
class DPTileColumnHarness(val bM: Int = 4, val bN: Int = 4,
                          val fracWidth: Int = 32,
                          val cN: Int = 16) extends Module {
  private val inputGroups = 8
  private val sumWidth = fracWidth + log2Ceil(inputGroups * 2)
  private val NTILES = cN / bN   // = 4 (cN=16, bN=4): 4 个 tile 纵向成列
  require(NTILES == 4, "本探针固定 4 个 tile (cN/bN==4)")
  private val aWide = NTILES * bM   // a 入口总行数: 每 tile 取 bM 行斜注入

  val tiles = Seq.tabulate(NTILES)(r =>
    Module(new DPTile(bM, bN, fracWidth, numRegs = 4)))

  val io = IO(new Bundle {
    // ---- 顶层驱动输入 ----
    val in_valid       = Input(Bool())
    val in_mode_tf32   = Input(Bool())
    val in_mode_fp14   = Input(Bool())
    val in_mode_fp4    = Input(Bool())
    val in_mode_int4   = Input(Bool())
    val in_writeback   = Input(Bool())   // 仅送入 tile(0), 链式下传
    val in_acc_idx     = Input(UInt(2.W))
    val in_acc_clear   = Input(Bool())
    // a: 宽 aWide(=NTILES*bM), 入口按 bM 切片斜注入 (不链式; 每个 tile 取一个 slab)
    val in_a           = Input(Vec(aWide, Vec(inputGroups, Vec(2, UInt(32.W)))))
    val in_scale_a     = Input(Vec(aWide, Vec(inputGroups, SInt(9.W))))
    val in_u8_scale_a  = Input(Vec(aWide, SInt(9.W)))
    // b: 宽 bN, 纵向链式 (送 tile(0), 经各 tile 内部 RegNext 下传)
    val in_b           = Input(Vec(bN, Vec(inputGroups, Vec(2, UInt(32.W)))))
    val in_scale_b     = Input(Vec(bN, Vec(inputGroups, SInt(9.W))))
    val in_u8_scale_b  = Input(Vec(bN, SInt(9.W)))

    // ---- 探测输出 (BoringUtils tap 内部 state/reg_valid; occupancy 测试用) ----
    val tap_state     = Output(Vec(NTILES, UInt(4.W)))
    val tap_regValid  = Output(Vec(NTILES, Vec(4, Bool())))
    val bot_valid     = Output(Bool())   // 底行 out_data_valid_to_down (drain 载荷有效)
    // ---- 底行完整 cout (端到端数值比对用) ----
    val out_coutExp   = Output(Vec(bM, Vec(bN, SInt(10.W))))         // 底行 out_exp_to_down
    val out_coutFrac  = Output(Vec(bM, Vec(bN, SInt(sumWidth.W))))   // 底行 out_frac_to_down
  })

  // ---- 控制信号纵向链连 (tile 内部已 RegNext, 直接 out_down -> 下一 tile in) ----
  tiles(0).io.in_valid      := io.in_valid
  tiles(0).io.in_mode_tf32  := io.in_mode_tf32
  tiles(0).io.in_mode_fp14  := io.in_mode_fp14
  tiles(0).io.in_mode_4bit := io.in_mode_fp4 || io.in_mode_int4
  tiles(0).io.in_mode_a_is_fp4 := io.in_mode_fp4
  tiles(0).io.in_mode_b_is_fp4 := io.in_mode_fp4
  tiles(0).io.in_mode_a_is_s4 := io.in_mode_int4
  tiles(0).io.in_mode_b_is_s4 := io.in_mode_int4
  tiles(0).io.in_acc_clear  := io.in_acc_clear
  for (r <- 1 until NTILES) {
    val above = tiles(r - 1)
    tiles(r).io.in_valid      := above.io.out_valid_down
    tiles(r).io.in_mode_tf32  := above.io.out_mode_tf32_down
    tiles(r).io.in_mode_fp14  := above.io.out_mode_fp14_down
    tiles(r).io.in_mode_4bit := above.io.out_mode_4bit_down
    tiles(r).io.in_mode_a_is_fp4 := above.io.out_mode_a_is_fp4_down
    tiles(r).io.in_mode_b_is_fp4 := above.io.out_mode_b_is_fp4_down
    tiles(r).io.in_mode_a_is_s4 := above.io.out_mode_a_is_s4_down
    tiles(r).io.in_mode_b_is_s4 := above.io.out_mode_b_is_s4_down
    tiles(r).io.in_acc_clear  := above.io.out_acc_clear_down
  }

  // ---- acc_idx 纵向链式 (DPTile 内部 RegNext 1 拍) ----
  tiles(0).io.in_acc_idx := io.in_acc_idx
  for (r <- 1 until NTILES) {
    tiles(r).io.in_acc_idx := tiles(r - 1).io.out_acc_idx_down
  }

  // ---- writeback / dummy_writeback: 纵向链式 (DPTile 内部 RegNext 1 拍, out_*_down -> 下一 tile in) ----
  // ★ writeback 打 7 拍 (模仿 DPArrayTop 的 dpLatency), 与 data 的 DPUnit 7 拍流水对齐:
  //   data@c → DPUnit out@c+7; wb@c → (7 级 RegNext) → tile(0).in_wb@c+7 → Load 捕获 out@c+7 (= data@c 结果)。
  //   故测试侧 data+wb 同拍配对输入, dut 内部自对齐 (不再需 PRIME 预灌)。
  //   注: 勿用 ShiftRegister(x,7,false.B) — 第 3 参 false.B 会被解析成 en=false (禁用)! 用 RegNext 链。
  tiles(0).io.in_writeback       := (1 to 7).foldLeft[Bool](io.in_writeback)((a, _) => RegNext(a, false.B))
  tiles(0).io.in_dummy_writeback := false.B
  for (r <- 1 until NTILES) {
    tiles(r).io.in_writeback       := tiles(r - 1).io.out_writeback_down
    tiles(r).io.in_dummy_writeback := tiles(r - 1).io.out_dummy_writeback_down
  }

  // 由于状态机已移入DPArrayTop,因此对DPTile的测试需要补充状态机
  private val harnessTileRows = NTILES   // 单列, tileRows = NTILES = 4
  private val harnessNUM_STATES = harnessTileRows * 4
  private val harnessStateWidth = log2Ceil(harnessNUM_STATES)
  val tileState = Array.ofDim[UInt](NTILES)
  for (r <- 0 until NTILES) {
    val wb_i   = if (r == 0) tiles(0).io.in_writeback else tiles(r - 1).io.out_writeback_down
    val dum_i  = if (r == 0) tiles(0).io.in_dummy_writeback else tiles(r - 1).io.out_dummy_writeback_down
    val s = RegInit(0.U(harnessStateWidth.W))
    val s_next = Wire(UInt(harnessStateWidth.W))
    s_next := s
    when (s === (harnessNUM_STATES - 1).U) { s_next := 0.U }
      .elsewhen (s > 3.U || wb_i || dum_i) { s_next := s + 1.U }
    s := s_next
    val prev_s = RegNext(s, 0.U(harnessStateWidth.W))
    val flow_idx = (s + r.U - harnessTileRows.U)(1, 0)
    val is_load = Wire(Vec(4, Bool()))
    val is_flow = Wire(Vec(4, Bool()))
    for (i <- 0 until 4) {
      is_load(i) := (s <= 3.U) && wb_i && (s === i.U)
      is_flow(i) := (flow_idx === i.U) &&
        ((s >= (harnessTileRows - r).U) || (prev_s === (harnessNUM_STATES - 1).U))
    }
    tiles(r).io.flow_reg_idx := flow_idx
    tiles(r).io.is_load      := is_load
    tiles(r).io.is_flow      := is_flow
    tileState(r) = s
  }

  // ---- b 数据纵向链式: tile(0) <- io.in_b; tile(r+1) <- tile(r).out_b (每 tile 内部 RegNext 1 拍) ----
  tiles(0).io.in_b          := io.in_b
  tiles(0).io.in_scale_b    := io.in_scale_b
  tiles(0).io.in_u8_scale_b := io.in_u8_scale_b
  for (r <- 1 until NTILES) {
    tiles(r).io.in_b          := tiles(r - 1).io.out_b
    tiles(r).io.in_scale_b    := tiles(r - 1).io.out_scale_b
    tiles(r).io.in_u8_scale_b := tiles(r - 1).io.out_u8_scale_b
  }

  // ---- a 数据入口斜注入: io.in_a(r*bM:(r+1)*bM) -> tile(r), 前置 r 拍延迟 (匹配 b 纵向传递) ----
  // tile(r) 处 a-slab (ShiftRegister r 拍) 与 b (经 r 级 RegNext 链) 均延迟 r 拍, 同步到达。
  for (r <- 0 until NTILES) {
    val aSlab       = VecInit(io.in_a.slice(r * bM, (r + 1) * bM))
    val scaleSlab   = VecInit(io.in_scale_a.slice(r * bM, (r + 1) * bM))
    val u8Slab      = VecInit(io.in_u8_scale_a.slice(r * bM, (r + 1) * bM))
    tiles(r).io.in_a          := ShiftRegister(aSlab, r)
    tiles(r).io.in_scale_a    := ShiftRegister(scaleSlab, r)
    tiles(r).io.in_u8_scale_a := ShiftRegister(u8Slab, r)
  }

  // ---- 数据结果纵向流: tile(0) 上方=0; tile(r+1) 接 tile(r) 输出 ----
  for (r <- 0 until NTILES) {
    if (r == 0) {
      tiles(0).io.in_data_valid_from_up := false.B
      tiles(0).io.in_data_clear_from_up := false.B
      tiles(0).io.in_exp_from_up  := VecInit(Seq.fill(bM)(VecInit(Seq.fill(bN)(0.S(10.W)))))
      tiles(0).io.in_frac_from_up := VecInit(Seq.fill(bM)(VecInit(Seq.fill(bN)(0.S(sumWidth.W)))))
    } else {
      val above = tiles(r - 1)
      tiles(r).io.in_data_valid_from_up := above.io.out_data_valid_to_down
      tiles(r).io.in_data_clear_from_up := above.io.out_data_clear_to_down
      tiles(r).io.in_exp_from_up  := above.io.out_exp_to_down
      tiles(r).io.in_frac_from_up := above.io.out_frac_to_down
    }
  }

  // ---- BoringUtils tap: tile state / 内部 reg_valid 引出供 peek (occupancy 测试用) ----
  for (r <- 0 until NTILES) {
    io.tap_state(r) := BoringUtils.tapAndRead(tileState(r))
    for (i <- 0 until 4) {
      io.tap_regValid(r)(i) := BoringUtils.tapAndRead(tiles(r).reg_valid(i))
    }
  }
  io.bot_valid := tiles(NTILES - 1).io.out_data_valid_to_down
  // 底行完整 cout (端到端数值比对用)
  io.out_coutExp  := tiles(NTILES - 1).io.out_exp_to_down
  io.out_coutFrac := tiles(NTILES - 1).io.out_frac_to_down
}

class DPTileSpec extends AnyFlatSpec with rvtng.ParallelChiselSim with EmitVcd {
  behavior of "DPTile systolic dataflow + 4-tile column drain wave"

  // ── 预期 occupancy 帧表 (DPTile_Systolic_Flow_时序行为.md §3.1) ──
  private val frames: Seq[Seq[String]] = Seq(
    Seq("....","....","....","...."), // F00
    Seq("C...","....","....","...."), // F01
    Seq("CC..","C...","....","...."), // F02
    Seq("CCC.","CC..","C...","...."), // F03
    Seq("CCCC","CCC.","CC..","C..."), // F04
    Seq(".CCC","CCCC","CCC.","CC.."), // F05
    Seq("..CC","CCCC","CCCC","CCC."), // F06
    Seq("...C","CCCC","CCCC","CCCC"), // F07
    Seq("....","CCCC","CCCC","CCCC"), // F08
    Seq("....",".CCC","CCCC","CCCC"), // F09
    Seq("....","..CC","CCCC","CCCC"), // F10
    Seq("....","...C","CCCC","CCCC"), // F11
    Seq("....","....","CCCC","CCCC"), // F12
    Seq("....","....",".CCC","CCCC"), // F13
    Seq("....","....","..CC","CCCC"), // F14
    Seq("....","....","...C","CCCC"), // F15
    Seq("....","....","....","CCCC")  // F16
  )

  private val bM = 4
  private val bN = 4
  private val cN = 16
  private val inputGroups = 8
  private val fracWidth = 32   // 尾数位宽 (与 DPArrayTopSpec 一致; SUM_W = fracWidth + log2Ceil(inputGroups*2) = 36)
  private val PRIME = 16
  private val aWide = (cN / bN) * bM   // a 入口总行数 (每 tile bM 行斜注入), 与 harness aWide 一致
  private lazy val compiled = compileCached(
    cacheKey = "fpmath-dptile-column",
    module = new DPTileColumnHarness)

  /** WbDriver — 按硬件设计节奏生成顶行 acc_idx / acc_clear (与 DPTile state 对齐)。
   *  - accClear: 顶行 state<=3 (Load 阶段 S0~S3) =1 (清空 acc, 从零开始累加); state>3 (Flow S4~S15) =0 (不清空, 继续累加)。
   *    即每轮 16 周期 = 前4拍 clear=1 + 后12拍 clear=0。
   *  - accIdx: 每拍 +1 模4 (DPUnit 循环累加 4 路 acc); 空泡 (state<=3 且 wb=0) 保持不自增。
   *    故 Load 阶段 accIdx 与 state 同步 (Load reg(state) ← acc[state]); Flow 阶段 accIdx 循环累加 4 路。 */
  private class WbDriver {
    private var accIdx = 0
    def next(wb: Boolean, topState: Int): (Int, Boolean) = {
      val accClear = topState <= 3
      val bubble   = topState <= 3 && !wb
      val cur = accIdx
      if (!bubble) accIdx = (accIdx + 1) % 4
      (cur, accClear)
    }
    def reset(): Unit = accIdx = 0
  }

  /** 广播 poke 所有静态输入 + writeback (b 宽 cN)。
   *  data+wb+acc 同拍配对 (harness 给 wb 打 7 拍, 与 data 的 DPUnit 7 拍内部对齐)。
   *  bubble=true: atomic 空泡 — 整条 calc 指令缺席 (valid/wb/clear=false, acc_idx=0, 数据=0)。
   *  aCycle < 0: a 填常值; aCycle >= 0: a 随周期变化。 */
  private def driveInputs(dut: DPTileColumnHarness, writeback: Boolean,
                          accIdx: Int = 0, accClear: Boolean = true,
                          aCycle: Int = -1, bubble: Boolean = false): Unit = {
    dut.io.in_mode_tf32.poke(true.B)
    dut.io.in_mode_fp14.poke(false.B)
    dut.io.in_mode_fp4.poke(false.B)
    dut.io.in_mode_int4.poke(false.B)
    if (bubble) {
      // atomic 空泡: 整条 calc 指令缺席 (data+wb+acc+valid 全无效/零)
      dut.io.in_valid.poke(false.B)
      dut.io.in_writeback.poke(false.B)
      dut.io.in_acc_idx.poke(0.U)
      dut.io.in_acc_clear.poke(false.B)
      for (r <- 0 until aWide) {
        dut.io.in_u8_scale_a(r).poke(0.S(9.W))
        for (p <- 0 until inputGroups) {
          dut.io.in_scale_a(r)(p).poke(0.S(9.W))
          dut.io.in_a(r)(p)(0).poke(0.U); dut.io.in_a(r)(p)(1).poke(0.U)
        }
      }
      for (c <- 0 until bN) {
        dut.io.in_u8_scale_b(c).poke(0.S(9.W))
        for (p <- 0 until inputGroups) {
          dut.io.in_scale_b(c)(p).poke(0.S(9.W))
          dut.io.in_b(c)(p)(0).poke(0.U); dut.io.in_b(c)(p)(1).poke(0.U)
        }
      }
    } else {
      dut.io.in_valid.poke(true.B)
      dut.io.in_writeback.poke(writeback.B)
      dut.io.in_acc_idx.poke(accIdx.U)
      dut.io.in_acc_clear.poke(accClear.B)
      val aWord = if (aCycle >= 0) (0x00800100 + aCycle).U else 0x00800100.U
      for (r <- 0 until aWide) {
        for (p <- 0 until inputGroups) {
          dut.io.in_a(r)(p)(0).poke(aWord)
          dut.io.in_a(r)(p)(1).poke(aWord)
          dut.io.in_scale_a(r)(p).poke(0.S(9.W))
        }
        dut.io.in_u8_scale_a(r).poke(0.S(9.W))
      }
      for (c <- 0 until bN) {
        for (p <- 0 until inputGroups) {
          dut.io.in_b(c)(p)(0).poke(0x00800100.U)
          dut.io.in_b(c)(p)(1).poke(0x00800100.U)
          dut.io.in_scale_b(c)(p).poke(0.S(9.W))
        }
        dut.io.in_u8_scale_b(c).poke(0.S(9.W))
      }
    }
  }

  /** 逐帧严格比对 4×4 reg_valid occupancy。litChar 表示"点亮"字符 (frames 用 'C', bubbleFrames 用 'X')。
   *  任意一处 observed≠expected 即 fail (无放宽)。is_flow 版本 A (DPTile.scala:272, 末态→S0 回环放行)
   *  下底行 reg3 会被排空, 故严格比对可通过; 若切回版本 B 则底行 reg3 残留会致此 fail (需恢复放宽,
   *  见 §24.3/§23)。 */
  private def checkOccupancy(dut: DPTileColumnHarness, f: Int,
                             frameTbl: Seq[Seq[String]], litChar: Char = 'C'): Unit = {
    val exp = frameTbl(f)
    val violations = scala.collection.mutable.ArrayBuffer.empty[String]
    for (r <- 0 until 4) {
      val st = dut.io.tap_state(r).peek().litValue.toInt
      for (i <- 0 until 4) {
        val observed = dut.io.tap_regValid(r)(i).peek().litToBoolean  //这里是用有效性来测试的
        val expected = exp(r)(i) == litChar
        if (observed != expected) {
          violations += s"tile($r) reg$i: observed=$observed expected=$expected (state=S$st, pattern=${exp(r)})"
        }
      }
    }
    assert(violations.isEmpty,
      s"\n[Frame F$f] occupancy 失配:\n  - " + violations.mkString("\n  - "))
  }

  private def testDrainWave(dut: DPTileColumnHarness): Unit = {
      // data+wb 同拍配对; harness 给 wb 打 7 拍 (RegNext 链) → occupancy 帧 F(k) 出现在 cycle k+7。
      // OFFSET=6 (标定: check F(fi)@cycle fi+OFFSET+1 = fi+7; 实测 T0 reg0 首现 cycle 8 = F1)。
      val OFFSET = 6
      val TOTAL = frames.length + OFFSET + 4
      for (c <- 0 until TOTAL) {
        val wb = c < 4   // 4 拍 Load (data+wb 配对; 经 harness 7 拍到 tile, 无需 PRIME 预灌)
        driveInputs(dut, writeback = wb, accIdx = 0, accClear = true)
        dut.clock.step()
        val fi = c - OFFSET   // F(fi) 在 cycle c+1 (= fi+7) 可观测
        if (fi >= 0 && fi < frames.length) checkOccupancy(dut, fi, frames)
      }
  }

  // ── 空泡版 gif (animation_有空泡新版.gif, 39帧) 预期 occupancy ──
  // 与 frames (无空泡) 同构, 但第一轮 c=2 (F03)、第二轮 c=18 (F19) 插入空泡:
  //   顶行 wb=1 的 step 索引 = {0,1,3,4,17,19,20,21}; c=2/18 为空泡 (wb=0, 状态保持)。
  // 'X' = 点亮 (不区分青/绿/紫; 第一轮 C+G, 第二轮 C+P, 均算点亮)。
  private val bubbleFrames: Seq[Seq[String]] = Seq(
    Seq("....","....","....","...."), // F00
    Seq("X...","....","....","...."), // F01
    Seq("XX..","X...","....","...."), // F02
    Seq("XX..","XX..","X...","...."), // F03 ◄空泡① (T0 本该 XXX)
    Seq("XXX.","XX..","XX..","X..."), // F04
    Seq("XXXX","XXX.",".X..","XX.."), // F05
    Seq(".XXX","XXXX","XXX.","X..."), // F06 ◄T3 reg1 被空泡期 refill 排空: T3 S2保持(wb=0), flow_idx=(2+3)%4=1, 上方T2 reg0 此时无效(c=4被排空) → reg1 排空
    Seq("..XX","XXXX","XXXX","XXX."), // F07
    Seq("...X","XXXX","XXXX","XXXX"), // F08
    Seq("....","XXXX","XXXX","XXXX"), // F09
    Seq("....",".XXX","XXXX","XXXX"), // F10
    Seq("....","..XX","XXXX","XXXX"), // F11
    Seq("....","...X","XXXX","XXXX"), // F12
    Seq("....","....","XXXX","XXXX"), // F13
    Seq("....","....",".XXX","XXXX"), // F14
    Seq("....","....","..XX","XXXX"), // F15
    Seq("....","....","...X","XXXX"), // F16
    Seq("....","....","....","XXXX"), // F17
    Seq("X...","....","....",".XXX"), // F18 第二轮开始
    Seq("X...","X...","....","..XX"), // F19 ◄空泡② (T0 本该 XX)
    Seq("XX..","X...","X...","...X"), // F20
    Seq("XXX.","XX..","X...","X..."), // F21
    Seq("XXXX","XXX.","XX..","...."), // F22
    Seq(".XXX","XXXX","XXX.","XX.."), // F23
    Seq("..XX","XXXX","XXXX","XXX."), // F24
    Seq("...X","XXXX","XXXX","XXXX"), // F25
    Seq("....","XXXX","XXXX","XXXX"), // F26
    Seq("....",".XXX","XXXX","XXXX"), // F27
    Seq("....","..XX","XXXX","XXXX"), // F28
    Seq("....","...X","XXXX","XXXX"), // F29
    Seq("....","....","XXXX","XXXX"), // F30
    Seq("....","....",".XXX","XXXX"), // F31
    Seq("....","....","..XX","XXXX"), // F32
    Seq("....","....","...X","XXXX"), // F33
    Seq("....","....","....","XXXX"), // F34
    Seq("....","....","....",".XXX"), // F35
    Seq("....","....","....","..XX"), // F36
    Seq("....","....","....","...X"), // F37
    Seq("....","....","....","....")  // F38
  )

  // 顶行 wb=1 的 step 索引 (F(k+1) 由 c=k 步产生); c=2/18 为空泡
  private val bubbleWbSet = Set(0, 1, 3, 4, 17, 19, 20, 21)

  private def testBubbleWave(dut: DPTileColumnHarness): Unit = {
      // data+wb 配对 + atomic 空泡 (c=2/18 整条指令缺席: data+wb+acc+valid 全无效);
      // harness wb 7 拍 → 帧 F(k) @ cycle k+7 (OFFSET=6, 同测试① 标定)。空泡位 c=2/18 经 7 拍延迟到 tile, 状态停滞。
      val OFFSET = 6
      val TOTAL = bubbleFrames.length + OFFSET + 4
      for (c <- 0 until TOTAL) {
        val isBubble = c == 2 || c == 18   // 空泡位 (atomic)
        val wb = bubbleWbSet.contains(c)
        if (isBubble) driveInputs(dut, writeback = false, bubble = true)
        else driveInputs(dut, writeback = wb, accIdx = 0, accClear = true)
        dut.clock.step()
        val fi = c - OFFSET
        if (fi >= 0 && fi < bubbleFrames.length) checkOccupancy(dut, fi, bubbleFrames, 'X')
      }
  }

  // ════════════════════════════════════════════════════════════════════
  //  参考模型对比 (随机空泡测试) — occupancy + 数据值 + cout
  // ════════════════════════════════════════════════════════════════════

  /** SInt peek 的无符号 litValue → 有符号 BigInt (按 width 位解释) */
  private def toSigned(value: BigInt, width: Int): BigInt = {
    val signBit = BigInt(1) << (width - 1)
    if ((value & signBit) != 0) value - (BigInt(1) << width) else value
  }

  // ════════════════════════════════════════════════════════════════════
  //  端到端 tf32 matmul 数值比对 (软件算真值 → 比对 dut drain, 非模拟硬件)
  // ════════════════════════════════════════════════════════════════════
  //  DPTileColumnHarness = 4-tile 纵向单列 (aWide=16 行 / bN=4 列 / K=16 lanes)。
  //  软件算 NROUND 轮 × 4 对 tf32 矩阵乘法真值 C[k][r][c]; 驱动 dut; 用 bot_valid
  //  (out_data_valid_to_down) 收集底行 drain (多轮, 收满即停, 无单轮停滞伪影),
  //  按 drain 顺序 (块 j → round=j/16, m=j%16, ki=m%4, tileRow=3-m/4) 映射, 与软件 C 比对。
  //  软件只算真结果, 不模拟 DPTile/DPUnit 流水线 (取代旧 DPTileRefModel 软件模拟)。
  //
  //  ── tf32 真值 (与 DPUnitSpec/DPArrayTopSpec 同) ──
  //    value = (-1)^sign × (frac/1024) × 2^exp ; {sign@31, exp[24:16] 补码 9-bit, frac[10:0]}
  //  ── dut 输出还原 ── value = frac × 2^(exp - (SUM_W-2)), SUM_W = 36
  //  ── 驱动时序 ── DPUnit 延迟 7 拍; harness 内 a (ShiftRegister r) 与 b (链 r) 各 skew r 拍,
  //    故 tile(r).dpArray.out@T = dot(io.in_@(T-7)) (两个 r 抵消, 与 r 无关)。
  //    wb 第 i 拍到达 tile(r) @ W+i+r, load reg_i ← dot(io.in_@(W+i-7)) ⇒ io.in 喂 (Ak,Bk) @ W-7+k。
  //    多轮: 每轮 NUM_STATES=16 拍 (ROUND=16), 矩阵喂入提前 7 拍, wb 在轮首 4 拍。
  //  ── drain (tileRows=4: 4 行块 × 4 矩阵 = 16 块/轮) ──
  //    块 j (bot_valid=1 第 j 拍): round=j/16, m=j%16, ki=m%4, tileRow=3-m/4, 全局矩阵=round*4+ki。
  //    块内 (br,bc) ↔ C[全局矩阵][tileRow*4+br][bc]。
  // ════════════════════════════════════════════════════════════════════

  private val SUM_W = fracWidth + log2Ceil(inputGroups * 2)   // 36

  /** TF32 编码: {sign[31], exp[24:16] 补码, frac[10:0]} (与 DPUnitSpec/DPArrayTopSpec 同) */
  private def tf32Pack(sign: Int, exp: Int, frac: Int): BigInt =
    (BigInt(sign & 1) << 31) | (BigInt(exp & 0x1FF) << 16) | BigInt(frac & 0x7FF)

  /** TF32 (sign, exp, frac) → Double: value = (-1)^s × (frac/1024) × 2^exp */
  private def tf32Double(sign: Int, exp: Int, frac: Int): Double = {
    val s = if (sign != 0) -1.0 else 1.0
    s * (frac.toDouble / 1024.0) * Math.pow(2.0, exp.toDouble)
  }

  /** 硬件输出 (exp, frac) → Double: value = frac × 2^(exp - (SUM_W-2)) */
  private def hwToDouble(expBits: BigInt, fracBits: BigInt): Double =
    fracBits.toDouble * Math.pow(2.0, expBits.toDouble - (SUM_W - 2).toDouble)

  private def testTf32EndToEnd(dut: DPTileColumnHarness): Unit = {
    val rng = new scala.util.Random(2026)
    val NP = inputGroups
    val NROUND = 3
    val MAT_PER_ROUND = 4
    val NMAT = NROUND * MAT_PER_ROUND   // 12

    // 1. 12 对 tf32 矩阵 (正值小范围, 规避 DPUnit 负 dot 归一化精度边界, 同 DPArrayTopSpec)
    def randTf32(): (Int, Int, Int) = {
      val sign = 0
      val exp  = rng.nextInt(5) - 2          // [-2,2]
      val frac = rng.nextInt(1024) + 1024    // [1024,2047] 规格化
      (sign, exp, frac)
    }
    val A = Array.tabulate(NMAT, aWide, NP, 2)((_, _, _, _) => randTf32())  // aWide=16 行
    val B = Array.tabulate(NMAT, bN, NP, 2)((_, _, _, _) => randTf32())     // bN=4 列

    // 2. 软件 C[k][r][c] = Σ tf32Double(A[k][r][p][ctrl]) × tf32Double(B[k][c][p][ctrl])
    val Csw = Array.tabulate(NMAT, aWide, bN) { (k, r, c) =>
      var s = 0.0
      for (p <- 0 until NP; ctrl <- 0 until 2) {
        val (sa, ea, fa) = A(k)(r)(p)(ctrl)
        val (sb, eb, fb) = B(k)(c)(p)(ctrl)
        s += tf32Double(sa, ea, fa) * tf32Double(sb, eb, fb)
      }
      s
    }

    // 3. 驱动时序
    val LATENCY = 7
    val ROUND = 16                      // NUM_STATES, 每轮 wb 间隔
    val W = PRIME                       // 第1轮 wb 起 (=16)
    val feedStart = W                  // data+wb 配对 (harness 给 wb 打 7 拍内部对齐, 不再 -LATENCY 提前喂 data)
    def kAt3(tt: Int): Int = {          // 喂入逻辑周期 tt → 矩阵索引; -1 = 无矩阵(喂0)
      val off = tt - feedStart
      if (off >= 0) {
        val rd = off / ROUND
        val m  = off % ROUND
        if (rd >= 0 && rd < NROUND && m < MAT_PER_ROUND) rd * MAT_PER_ROUND + m else -1
      } else -1
    }
    def isWb(t: Int): Boolean = {
      val off = t - W
      off >= 0 && (off % ROUND) < MAT_PER_ROUND && (off / ROUND) < NROUND   // 每轮首 4 拍 wb
    }

    val BLK_PER_ROUND = 4 * MAT_PER_ROUND  // tileRows(4) × 4 = 16
    val EXPECT = NROUND * BLK_PER_ROUND    // 48
    val Chw = Array.ofDim[Double](NMAT, aWide, bN)
    var cnt = 0
    var maxRel = 0.0

      def driveCycle(t: Int, wb: Boolean): Unit = {
        dut.io.in_valid.poke(true.B)
        dut.io.in_mode_tf32.poke(true.B)
        dut.io.in_mode_fp14.poke(false.B); dut.io.in_mode_fp4.poke(false.B); dut.io.in_mode_int4.poke(false.B)
        dut.io.in_writeback.poke(wb.B)
        dut.io.in_acc_idx.poke(0.U)
        dut.io.in_acc_clear.poke(true.B)   // 恒 clear: 每拍独立点积, 不累加
        val k = kAt3(t)
        for (r <- 0 until aWide) {
          dut.io.in_u8_scale_a(r).poke(0.S(9.W))
          for (p <- 0 until NP) dut.io.in_scale_a(r)(p).poke(0.S(9.W))
          for (p <- 0 until NP; ctrl <- 0 until 2) {
            val (s, e, f) = if (k >= 0) A(k)(r)(p)(ctrl) else (0, 0, 0)
            dut.io.in_a(r)(p)(ctrl).poke(tf32Pack(s, e, f).U)
          }
        }
        for (c <- 0 until bN) {
          dut.io.in_u8_scale_b(c).poke(0.S(9.W))
          for (p <- 0 until NP) dut.io.in_scale_b(c)(p).poke(0.S(9.W))
          for (p <- 0 until NP; ctrl <- 0 until 2) {
            val (s, e, f) = if (k >= 0) B(k)(c)(p)(ctrl) else (0, 0, 0)
            dut.io.in_b(c)(p)(ctrl).poke(tf32Pack(s, e, f).U)
          }
        }
      }

      val TOTAL = W + NROUND * ROUND + 4 + 4 * MAT_PER_ROUND + 12 + LATENCY   // +LATENCY: harness wb 7拍延迟使 drain 后移
      for (t <- 0 until TOTAL) {
        driveCycle(t, isWb(t))
        dut.clock.step()
        if (dut.io.bot_valid.peek().litToBoolean && cnt < EXPECT) {
          val j = cnt
          val m = j % BLK_PER_ROUND
          val rd = j / BLK_PER_ROUND
          val ki = m % MAT_PER_ROUND
          val tileRow = 3 - m / MAT_PER_ROUND
          val kmat = rd * MAT_PER_ROUND + ki
          for (br <- 0 until bM; bc <- 0 until bN) {
            val he = toSigned(dut.io.out_coutExp(br)(bc).peek().litValue, 10)
            val hf = toSigned(dut.io.out_coutFrac(br)(bc).peek().litValue, SUM_W)
            Chw(kmat)(tileRow * bM + br)(bc) = hwToDouble(he, hf)
          }
          cnt += 1
        }
      }
      // 比对软件真值 (软件算 4 对矩阵乘法结果, 不模拟硬件流水线)
      for (k <- 0 until NMAT; r <- 0 until aWide; c <- 0 until bN) {
        val denom = math.max(math.abs(Csw(k)(r)(c)), 1e-12)
        val rel = math.abs(Chw(k)(r)(c) - Csw(k)(r)(c)) / denom
        if (rel > maxRel) maxRel = rel
      }
      println(s"  DPTile 端到端 (3轮×4对, 软件真值): 回收 $cnt 块 (期望 $EXPECT), max 相对误差 = ${maxRel * 100}%")
      assert(cnt == EXPECT, s"drain 回收 $cnt 块 ≠ 期望 $EXPECT (drain 不完整)")
      assert(maxRel < 0.02, s"端到端数值比对失败, max 相对误差 = ${maxRel * 100}% > 2%")
  }

  it should "run occupancy, bubble and numeric scenarios from one compile in parallel" in {
    compiled.runParallel(
      "drain-wave" -> testDrainWave,
      "bubble-wave" -> testBubbleWave,
      "tf32-end-to-end" -> testTf32EndToEnd)
  }
}
