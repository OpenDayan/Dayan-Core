package rvtng.fpmath

import chisel3._
import chisel3.util.log2Ceil
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.Cli.EmitVcd
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.fpmath.DPArray.DPArrayTop

// ============================================================================
// DPArrayTopSpec — DPArrayTop (tile 阵列) 的 ChiselSim 仿真测试
// ============================================================================
// DPArrayTop 是参数化模块 (cM/cN/...)，项目 `gen`/Main 用反射调无参构造器无法实例化它
// (NoSuchMethodException)，故用 ParallelChiselSim 显式编译带参实例，并在同一编译结果上并行运行各场景。
//
// 测试组成 (7 个):
//  (1) 机制 — writeback 驱动 tile 状态机 S0→S4。
//  (2) 机制 — transmit_valid 时序, 含末态→S0 回环边界。
//  (3) ★ 端到端 — 2×2, 3 轮真实累加 (CL→AC→WB, K=4) + VCD。
//  (4) ★ 端到端 — MXFP8 非零、逐 slot/行/列变化 scale 的最终数值验证。
//  (5) ★ 端到端 — MXFP4 非零、逐 slot/行/列/pair-group 变化 scale 的最终数值验证。
//  (6) ★ 端到端 — 2×2, 3 轮真实累加 + 50% calc 指令空泡 + VCD。
//  (7) ★ 端到端 — 2×2, 3 轮真实累加 + 50% calc 指令空泡 + 每轮 WB 段逐拍 50% 替换为 dummy_writeback + VCD。
//      验证 DPTile dummy_writeback: 状态机仍推进但 dummy 拍不 Load; drain 用 transmit_valid && out_valid
//      双条件区分 dummy 拍 (dummy 那路 Flow 期 out_valid=false 被剔除), 有效矩阵数 < 12。
//  (3)(6)(7) 共用 runAccTest: 每 16 有效 slot 一周期, acc_idx 轮询 0/1/2/3, CL(4)清零→AC(8)累加→
//  WB(4)输出; 每路输出=4 次 dot 之和。软件参考模型独立算 tf32 点积 + 镜像累加语义。
//  tf32 真值 value=(-1)^s × frac/1024 × 2^e; dut 输出还原 value=frac × 2^(exp-(SUM_W-2))。
//
// state 状态机已迁至 DPArrayTop, DPTile 不再持有 state。
// DPArrayTop 用命名数组 tileState 持有各 tile state (suggestName state_r_c + dontTouch,
// 供波形), harness 经 BoringUtils.tapAndRead(top.tileState(r)(c)) 钻孔读断言值 (不占真实端口)。
// ============================================================================

/** 包装 DPArrayTop: passthrough 所有输入 + 引出 cout + BoringUtils 钻孔各 tile.state */
class DPArrayTopHarness(val cM: Int = 16, val cN: Int = 8, val cK: Int = 32,
                        val bM: Int = 4, val bN: Int = 4,
                        val fracWidth: Int = 32) extends Module {
  private val inputGroups = 8
  // chiselsim 用模块 desiredName 作波形 harness 目录名; override 成"tile 规模"而非固定名,
  // 使不同 cM/cN 实例各落各目录 (5×1→DPArrayTop_5x1, 3×2→DPArrayTop_3x2), 方便按规模找波形.
  override def desiredName: String = s"DPArrayTop_${cM / bM}x${cN / bN}"
  val top = Module(new DPArrayTop(cM, cN, cK, bM, bN, fracWidth))
  private val tileRows = cM / bM
  private val tileCols = cN / bN
  private val sumWidth = fracWidth + log2Ceil(inputGroups * 2)
  private val stateWidth = log2Ceil(tileRows * 4)   // 与 DPTile.state 位宽一致 (状态数=tileRows*4)

  val io = IO(new Bundle {
    // ---- 控制输入 (passthrough 到 top) ----
    val in_valid           = Input(Bool())
    val in_mode_tf32       = Input(Bool())
    val in_mode_fp14       = Input(Bool())
    val in_mode_fp4        = Input(Bool())
    val in_mode_int4       = Input(Bool())
    val in_writeback       = Input(Bool())
    val in_dummy_writeback = Input(Bool())
    val in_acc_idx         = Input(UInt(2.W))
    val in_acc_clear       = Input(Bool())
    // ---- a (cM 行) / b (cN 列) ----
    val in_a          = Input(Vec(cM, Vec(inputGroups, Vec(2, UInt(32.W)))))
    val in_scale_a    = Input(Vec(cM, Vec(inputGroups, SInt(9.W))))
    val in_u8_scale_a = Input(Vec(cM, SInt(9.W)))
    val in_b          = Input(Vec(cN, Vec(inputGroups, Vec(2, UInt(32.W)))))
    val in_scale_b    = Input(Vec(cN, Vec(inputGroups, SInt(9.W))))
    val in_u8_scale_b = Input(Vec(cN, SInt(9.W)))
    // ---- cout 观察 (passthrough 自 top; tileCols×bM×bN, 与 DPArrayTop 输出一致) ----
    val out_exp   = Output(Vec(tileCols, Vec(bM, Vec(bN, SInt(10.W)))))
    val out_frac  = Output(Vec(tileCols, Vec(bM, Vec(bN, SInt(sumWidth.W)))))
    val out_valid = Output(Vec(tileCols, Vec(bM, Vec(bN, Bool()))))
    val out_clear = Output(Vec(tileCols, Vec(bM, Vec(bN, Bool()))))
    val out_transmit_valid = Output(Vec(tileCols, Bool()))
    // ---- tap: 各 tile 的 state (自 top.tileState via BoringUtils, 不占真实端口) ----
    val tap_state = Output(Vec(tileRows, Vec(tileCols, UInt(stateWidth.W))))
  })

  // passthrough 控制输入
  top.io.in_valid           := io.in_valid
  top.io.in_mode_tf32       := io.in_mode_tf32
  top.io.in_mode_fp14       := io.in_mode_fp14
  top.io.in_mode_4bit       := io.in_mode_fp4 || io.in_mode_int4
  top.io.in_mode_a_is_fp4   := io.in_mode_fp4
  top.io.in_mode_b_is_fp4   := io.in_mode_fp4
  top.io.in_mode_a_is_s4    := io.in_mode_int4
  top.io.in_mode_b_is_s4    := io.in_mode_int4
  top.io.in_writeback       := io.in_writeback
  top.io.in_dummy_writeback := io.in_dummy_writeback
  top.io.in_acc_idx         := io.in_acc_idx
  top.io.in_acc_clear       := io.in_acc_clear
  // passthrough a/b
  top.io.in_a          := io.in_a
  top.io.in_scale_a    := io.in_scale_a
  top.io.in_u8_scale_a := io.in_u8_scale_a
  top.io.in_b          := io.in_b
  top.io.in_scale_b    := io.in_scale_b
  top.io.in_u8_scale_b := io.in_u8_scale_b
  // 观察输出
  io.out_exp             := top.io.out_exp
  io.out_frac            := top.io.out_frac
  io.out_valid           := top.io.out_valid
  io.out_clear           := top.io.out_clear
  io.out_transmit_valid  := top.io.out_transmit_valid

  // tap 各 tile 的 state: 经 BoringUtils 钻孔 top.tileState (命名数组, 不占真实端口),
  // 供测试断言。波形侧由 DPArrayTop 内 dontTouch 暴露 (名 state_r_c)。
  for (r <- 0 until tileRows; c <- 0 until tileCols) {
    io.tap_state(r)(c) := BoringUtils.tapAndRead(top.tileState(r)(c))
  }
}

class DPArrayTopSpec extends AnyFlatSpec with rvtng.ParallelChiselSim with EmitVcd {
  behavior of "DPArrayTop"

  // 统一规模 2×2 (cM=8/cN=8 = 4 tile = 16 DPUnits); 7 个测试全部用此规模,
  // 使波形/数据目录统一。每个用例名带 "2x2:" 规模前缀以便按规模区分波形。
  private val cM = 8
  private val cN = 8
  private val bM = 4
  private val bN = 4
  private val inputGroups = 8
  private val fracWidth = 32
  private val tileRows = cM / bM   // 2
  private val tileCols = cN / bN   // 2
  private val NUM_STATES = tileRows * 4   // DPTile 状态数; 2×2 → 8
  private val SUM_W = fracWidth + log2Ceil(inputGroups * 2)   // 36
  private lazy val compiled = compileCached(
    cacheKey = s"fpmath-dparray-top-${cM}x${cN}",
    module = new DPArrayTopHarness(cM = cM, cN = cN))

  /** 广播 poke 所有静态输入 + a/b (常值)。accClear=true (Load 阶段清零累加)。 */
  private def drive(dut: DPArrayTopHarness, writeback: Boolean,
                    accIdx: Int = 0, accClear: Boolean = true): Unit = {
    dut.io.in_valid.poke(true.B)
    dut.io.in_mode_tf32.poke(true.B)
    dut.io.in_mode_fp14.poke(false.B)
    dut.io.in_mode_fp4.poke(false.B)
    dut.io.in_mode_int4.poke(false.B)
    dut.io.in_writeback.poke(writeback.B)
    dut.io.in_dummy_writeback.poke(false.B)
    dut.io.in_acc_idx.poke(accIdx.U)
    dut.io.in_acc_clear.poke(accClear.B)
    val w = 0x00800100.U
    for (r <- 0 until cM) {
      for (p <- 0 until inputGroups) {
        dut.io.in_a(r)(p)(0).poke(w); dut.io.in_a(r)(p)(1).poke(w)
        dut.io.in_scale_a(r)(p).poke(0.S(9.W))
      }
      dut.io.in_u8_scale_a(r).poke(0.S(9.W))
    }
    for (c <- 0 until cN) {
      for (p <- 0 until inputGroups) {
        dut.io.in_b(c)(p)(0).poke(w); dut.io.in_b(c)(p)(1).poke(w)
        dut.io.in_scale_b(c)(p).poke(0.S(9.W))
      }
      dut.io.in_u8_scale_b(c).poke(0.S(9.W))
    }
  }

  // ── 测试 1: writeback 驱动 tile 状态机推进 ──────────────────────
  // col 0 (c-skew=0) 的 tile(0,0) 在 writeback 脉冲到达后应 S0→S1→S2→S3→S4 (Load 完成)。
  private def testWritebackState(dut: DPArrayTopHarness): Unit = {
      // 预灌 in_valid (≥7 拍让 DPArray out_valid=1), writeback=0
      for (_ <- 0 until 20) { drive(dut, writeback = false); dut.clock.step() }
      assert(dut.io.tap_state(0)(0).peek().litValue.toInt == 0,
        s"预灌后 tile(0,0) 应在 S0, 实际=${dut.io.tap_state(0)(0).peek().litValue}")
      // writeback 脉冲 4 拍: DPArrayTop 内 wb 打 dpLatency=7 才到 tile(0,0) (对齐 DPUnit out),
      // 故 4 拍 wb 后需再走 ~8 拍 (wb=false) 让脉冲穿过 dpLatency 流水线, state 才 S0→S4 进 Flow.
      for (_ <- 0 until 4) { drive(dut, writeback = true); dut.clock.step() }
      for (_ <- 0 until 8) { drive(dut, writeback = false); dut.clock.step() }
      val stAfterWb = dut.io.tap_state(0)(0).peek().litValue.toInt
      assert(stAfterWb >= 4 && stAfterWb < NUM_STATES,
        s"4 拍 writeback (+dpLatency=7) 后 tile(0,0) 应进 Flow (4<=state<NUM_STATES=$NUM_STATES), 实际=$stAfterWb")
      // 继续排空若干拍, 不应崩溃
      for (_ <- 0 until 20) { drive(dut, writeback = false); dut.clock.step() }
  }

  // ── 测试 2: out_transmit_valid 由底行产生 (= state 本拍相比上拍推进 且 上拍非 reset) ──
  //   本测试验证: (a) 无 wb 且 state=S0 时 transmit_valid=0;
  //               (b) 底行进 Flow 后 transmit_valid 持续=1 (每拍 state 推进);
  //               (c) 底行 state 末态→S0 回环那拍 transmit_valid=1.
  private def testTransmitValid(dut: DPArrayTopHarness): Unit = {
      // 预灌: 无 wb, 底行停在 S0
      for (_ <- 0 until 20) { drive(dut, writeback = false); dut.clock.step() }
      assert(dut.io.tap_state(tileRows - 1)(0).peek().litValue.toInt == 0,
        "预灌后底行应在 S0")
      assert(!dut.io.out_transmit_valid(0).peek().litToBoolean,
        "无 wb 且 state=S0 时 out_transmit_valid 应为 0")
      // writeback 4 拍驱动底行 Load → Flow (底行收到 wb 比顶层晚 tileRows-1 拍, 经纵向链)
      for (_ <- 0 until 4) { drive(dut, writeback = true); dut.clock.step() }
      // 继续无 wb 运行: 底行进入 Flow (state>=4) 后 transmit_valid 应持续为 1
      var flowHigh  = 0
      var flowSeen  = false
      var wrapSeen  = false                                     // 是否捕获末态→S0 回环
      var prevSt    = dut.io.tap_state(tileRows - 1)(0).peek().litValue.toInt   // 循环前底行 state
      for (_ <- 0 until tileRows * 4 + 8) {   // 跑满一个 NUM_STATES 窗口 + 余量
        drive(dut, writeback = false); dut.clock.step()
        val st = dut.io.tap_state(tileRows - 1)(0).peek().litValue.toInt
        val tv = dut.io.out_transmit_valid(0).peek().litToBoolean
        // 回环边界: 底行 state 末态(NUM_STATES-1)→S0, transmit_valid 必须为 1
        if (prevSt == NUM_STATES - 1 && st == 0) {
          wrapSeen = true
          assert(tv, s"回环边界 state ${NUM_STATES - 1}→0 transmit_valid 应为 true, 实际 false")
        }
        if (st >= 4) {
          flowSeen = true
          assert(tv, s"底行 state=$st (>=4, Flow 期) transmit_valid 应为 1, 实际 false")
          flowHigh += 1
        }
        prevSt = st
      }
      assert(flowSeen, "底行应进入过 Flow (state>=4)")
      // Flow 窗口 = NUM_STATES - 4 (总状态数减 Load 段 4 拍), 随 tileRows 自适应。
      assert(flowHigh >= NUM_STATES - 4,
        s"transmit_valid 在 Flow 期持续 $flowHigh 拍 (应 = NUM_STATES-4 = ${NUM_STATES - 4}, 证明窗口随 state 自适应)")
      assert(wrapSeen,
        s"未捕获末态→S0 回环 (底行 state 应经历 ${NUM_STATES - 1}→0), 无法验证回环边界修复")
  }

  // ── tf32 工具函数 (端到端测试 3/4 用: 编码 / 真值 / 输出还原 / 有符号还原) ──
  /** TF32 编码: {sign[31], exp[24:16] 补码, frac[10:0]} (与 DPUnitSpec 同) */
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

  /** SInt peek 的无符号 litValue → 有符号 BigInt (按 width 位解释) */
  private def toSigned(value: BigInt, width: Int): BigInt = {
    val signBit = BigInt(1) << (width - 1)
    if ((value & signBit) != 0) value - (BigInt(1) << width) else value
  }

  /** FP14 编码: 两个 FP8 元素打包在一个 32-bit word 内。 */
  private def fp14Pack(sign0: Int, exp0: Int, frac0: Int,
                       sign1: Int, exp1: Int, frac1: Int): BigInt = {
    (BigInt(sign1 & 1) << 31) | (BigInt(sign0 & 1) << 30) |
    (BigInt(exp1 & 0x3F) << 22) | (BigInt(exp0 & 0x3F) << 16) |
    (BigInt((frac1 | 0x80) & 0xFF) << 8) | BigInt((frac0 | 0x80) & 0xFF)
  }

  /**
   * 最小 scaled 端到端回归。两种模式都使用精确表示的 1.0 operand，
   * 逐 logical slot/行/列改变非零 scale，最后从 DPTile drain 的 exp/frac
   * 还原数值与独立软件真值比对，而不是只看 scale tap。
   *
   * 输入 scale 是硬件内部的无 bias 二进制指数：真值乘 2^scale。
   * - MXFP8: u8 scale 是 DPUnit stage-4 输入，因此测试模拟 MatExec，
   *   在 row/column 空间 skew 之上再额外延迟 4 拍。
   * - MXFP4: u4 scale 与 operand 同处 stage 0；每两个 pair 共用一个 scale，
   *   对应 2 pair × 2 word/pair × 8 FP4/word = 32 个 FP4 元素。
   */
  private def runNonzeroScaledTest(
    dut: DPArrayTopHarness,
    useMXFP8: Boolean,
    cM: Int,
    cN: Int
  ): Unit = {
    val testCM = cM
    val testCN = cN
    val testTileRows = testCM / bM
    val testTileCols = testCN / bN
    val logicalSlots = 16                 // CL(4) + AC(8) + WB(4)
    val lead = 16
    val trail = 80
    val fp8OneWord = fp14Pack(0, 0, 128, 0, 0, 128)
    val fp4OneWord = BigInt("22222222", 16) // 8 个 FP4(E2M1) 1.0

    def ternaryExp(x: Int): Int = Math.floorMod(x, 3) - 1 // {-1, 0, +1}

    def u8ScaleA(slot: Int, row: Int): Int = ternaryExp(slot + row)
    def u8ScaleB(slot: Int, col: Int): Int = ternaryExp(2 * slot + col + 1)

    // group=p/2 确保 pair(0,1), (2,3), ... 复用同一个 32-element scale。
    def u4ScaleA(slot: Int, row: Int, pair: Int): Int =
      ternaryExp(slot + row + pair / 2)
    def u4ScaleB(slot: Int, col: Int, pair: Int): Int =
      ternaryExp(2 * slot + col + 2 * (pair / 2) + 1)

    // 全 1.0 operand 的单拍 dot：
    // MXFP8 = 8 pair × 2 word × 2 FP8/word = 32 个积；
    // MXFP4 = 每 pair 2 word × 8 FP4/word = 16 个积，各 pair 可独立定标。
    def dot(slot: Int, row: Int, col: Int): Double = {
      if (useMXFP8) {
        32.0 * math.pow(2.0, u8ScaleA(slot, row) + u8ScaleB(slot, col))
      } else {
        (0 until inputGroups).map { p =>
          16.0 * math.pow(2.0, u4ScaleA(slot, row, p) + u4ScaleB(slot, col, p))
        }.sum
      }
    }

    // acc_idx=slot%4，所以每个最终 C lane 累加 slot=lane,lane+4,lane+8,lane+12。
    val expected = Array.tabulate(4, testCM, testCN) { (lane, row, col) =>
      (0 until 4).map(k => dot(lane + 4 * k, row, col)).sum
    }

    val cntCol = Array.fill(testTileCols)(0)
    var maxRel = 0.0
    val modeName = if (useMXFP8) "MXFP8" else "MXFP4"

      def logicalAt(t: Int): Int = {
        val s = t - lead
        if (s >= 0 && s < logicalSlots) s else -1
      }

      def driveCycle(t: Int): Unit = {
        val ctrlSlot = logicalAt(t)
        val valid = ctrlSlot >= 0
        dut.io.in_valid.poke(valid.B)
        dut.io.in_mode_tf32.poke(false.B)
        dut.io.in_mode_fp14.poke(useMXFP8.B)
        dut.io.in_mode_fp4.poke((!useMXFP8).B)
        dut.io.in_mode_int4.poke(false.B)
        dut.io.in_writeback.poke((valid && ctrlSlot >= 12).B)
        dut.io.in_dummy_writeback.poke(false.B)
        dut.io.in_acc_idx.poke((if (valid) ctrlSlot % 4 else 0).U)
        dut.io.in_acc_clear.poke((valid && ctrlSlot < 4).B)

        for (tr <- 0 until testTileRows; br <- 0 until bM) {
          val row = tr * bM + br
          val operandSlot = logicalAt(t - tr)
          val u8Slot = logicalAt(t - tr - 4) // stage-4 scale 比 s0 operand 晚 4 拍
          for (p <- 0 until inputGroups) {
            val word = if (operandSlot >= 0) {
              if (useMXFP8) fp8OneWord else fp4OneWord
            } else BigInt(0)
            dut.io.in_a(row)(p)(0).poke(word.U)
            dut.io.in_a(row)(p)(1).poke(word.U)
            val scale = if (!useMXFP8 && operandSlot >= 0)
              u4ScaleA(operandSlot, row, p) else 0
            dut.io.in_scale_a(row)(p).poke(scale.S(9.W))
          }
          val u8 = if (useMXFP8 && u8Slot >= 0) u8ScaleA(u8Slot, row) else 0
          dut.io.in_u8_scale_a(row).poke(u8.S(9.W))
        }

        for (tc <- 0 until testTileCols; bc <- 0 until bN) {
          val col = tc * bN + bc
          val operandSlot = logicalAt(t - tc)
          val u8Slot = logicalAt(t - tc - 4) // stage-4 scale 比 s0 operand 晚 4 拍
          for (p <- 0 until inputGroups) {
            val word = if (operandSlot >= 0) {
              if (useMXFP8) fp8OneWord else fp4OneWord
            } else BigInt(0)
            dut.io.in_b(col)(p)(0).poke(word.U)
            dut.io.in_b(col)(p)(1).poke(word.U)
            val scale = if (!useMXFP8 && operandSlot >= 0)
              u4ScaleB(operandSlot, col, p) else 0
            dut.io.in_scale_b(col)(p).poke(scale.S(9.W))
          }
          val u8 = if (useMXFP8 && u8Slot >= 0) u8ScaleB(u8Slot, col) else 0
          dut.io.in_u8_scale_b(col).poke(u8.S(9.W))
        }
      }

      for (t <- 0 until lead + logicalSlots + trail) {
        driveCycle(t)
        dut.clock.step()
        for (tc <- 0 until testTileCols) {
          val transmit = dut.io.out_transmit_valid(tc).peek().litToBoolean
          val dataValid = dut.io.out_valid(tc)(0)(0).peek().litToBoolean
          if (transmit && dataValid && cntCol(tc) < testTileRows * 4) {
            val block = cntCol(tc)
            val tileRow = testTileRows - 1 - block / 4
            val lane = block % 4
            for (br <- 0 until bM; bc <- 0 until bN) {
              val row = tileRow * bM + br
              val col = tc * bN + bc
              val hwExp = toSigned(dut.io.out_exp(tc)(br)(bc).peek().litValue, 10)
              val hwFrac = toSigned(dut.io.out_frac(tc)(br)(bc).peek().litValue, SUM_W)
              val hw = hwToDouble(hwExp, hwFrac)
              val sw = expected(lane)(row)(col)
              val rel = math.abs(hw - sw) / math.max(math.abs(sw), 1e-12)
              if (rel > maxRel) maxRel = rel
            }
            cntCol(tc) += 1
          }
        }
      }
    for (tc <- 0 until testTileCols) {
      assert(cntCol(tc) == testTileRows * 4,
        s"$modeName 列 $tc 回收 ${cntCol(tc)} 块，期望 ${testTileRows * 4}")
    }
    assert(maxRel < 0.02, s"$modeName 非零 scale 端到端 max 相对误差 ${maxRel * 100}% >= 2%")
  }

  // ══════════════════════════════════════════════════════════════════════════
  //  runAccTest — CL→AC→WB 真实累加 (K=4) 端到端测试 (测试3 无空泡 / 测试4 50% 空泡 / 测试5 +dummy_writeback 共用)
  // ══════════════════════════════════════════════════════════════════════════
  //  每 16 有效 slot 一周期, acc_idx 每有效拍轮询 0/1/2/3, 相位 CL(4)→AC(8)→WB(4):
  //    acc_clear=1 仅前 4 拍 (清零起算), writeback=1 仅末 4 拍 (输出累加结果).
  //    每路输出 = 4 次 dot 之和 (CL 起 + 2 AC + WB 拍本身).
  //  空泡 (bubRng=Some): 每 calc 槽独立 50% 变空泡, 整条指令延后 (状态机不推进).
  //    bubRng=None: 无空泡 (slotAtPhys 恒等). 空泡拍所有信号缺席 (valid/wb/clear=false,
  //    acc_idx 保持, 数据=0); 只拉长物理时间不改逻辑累加.
  //  skew 全在 seq 上游 (对角自洽): 控制@t=seq[t]; a 行组 tr@t=seq[t-tr]; b 列组 tc@t=seq[t-tc];
  //    tile(r,c)@T 处理 seq[T-r-c], DPArrayTop 内 wb 打 dpLatency=7 对齐 DPUnit s7 out.
  //  软件参考模型 (per-cell, 独立 tf32 点积 + 镜像累加语义):
  //    acc 初值 0 (= DPUnit RegInit), 顺序处理 slot; CL→acc=dot, 否则 +=dot; WB 拍记录 C[round*4+lane].
  //  drain 用 transmit_valid 收集 (acc 模型 WB 间隔>drain, 轮间空窗 out_valid 残留陈旧).
  // ══════════════════════════════════════════════════════════════════════════
  private def runAccTest(
    dut: DPArrayTopHarness,
    runName: String,
    cM: Int,
    cN: Int,
    bubRng: Option[scala.util.Random],
    mdFile: String,
    desc: String,
    dummyRng: Option[scala.util.Random] = None
  ): Unit = {
    val tileRows = cM / bM
    val tileCols = cN / bN
    val NUM_STATES = tileRows * 4
    val NP = inputGroups
    val NROUND = 3
    val SLOTS_PER_ROUND = 16
    val MAT_PER_ROUND = 4
    val totalSlots = NROUND * SLOTS_PER_ROUND   // 48 (3 个 acc 周期)
    val NMAT = NROUND * MAT_PER_ROUND   // 12 (每周期 4 路结果; dummy 启用时有效矩阵数 < NMAT, 见 validMatIdx)

    val matRng = new scala.util.Random(31415)   // 矩阵种子 (固定, 测试3/4 可对比)

    // 1. 每个逻辑 slot 的 tf32 数据 (正值小范围, 规避 DPUnit 负 dot 归一化精度边界)
    def randTf32(): (Int, Int, Int) = {
      val exp  = matRng.nextInt(5) - 2          // [-2,2]
      val frac = matRng.nextInt(1024) + 1024    // [1024,2047] 规格化
      (0, exp, frac)
    }
    val A = Array.tabulate(totalSlots, cM, NP, 2)((_, _, _, _) => randTf32())
    val B = Array.tabulate(totalSlots, cN, NP, 2)((_, _, _, _) => randTf32())

    // 2. 每 slot 的 dot 矩阵 D[s][i][j] = Σ tf32Double(A[s][i][·])·tf32Double(B[s][j][·]) (独立 tf32 数学)
    val D = Array.tabulate(totalSlots, cM, cN) { (s, i, j) =>
      var sum = 0.0
      for (p <- 0 until NP; ctrl <- 0 until 2) {
        val (sa, ea, fa) = A(s)(i)(p)(ctrl)
        val (sb, eb, fb) = B(s)(j)(p)(ctrl)
        sum += tf32Double(sa, ea, fa) * tf32Double(sb, eb, fb)
      }
      sum
    }

    // 3. 软件参考模型: CL(phase<4)→clear 初始化, AC→accumulate, WB(phase>=12)→记录。
    //
    //    【dummy_writeback (测试5)】每轮 WB 段 (slot 12-15 → lane 0,1,2,3) 逐 lane 50% 概率替换为 dummy:
    //      被选中的 lane 该拍 in_valid=false、writeback=false 且 dummy_writeback=true —— DPTile 状态机
    //      仍推进 (dummy_wb 门控), 但 DPArray 不计算且寄存器不被 Load → Flow 期该路 out_valid=false.
    //      软件侧同样跳过该 lane 的矩阵结果, 二者在 drain 用 transmit_valid && out_valid 双条件下对齐.
    //      dummyLane 用独立随机源 dummyRng (与 calc 空泡 bubRng 解耦); dummyRng=None → 无 dummy (测试3/4 不变).
    val dummyLane = Array.tabulate(NROUND, MAT_PER_ROUND)((_, _) =>
      dummyRng.exists(_.nextDouble() < 0.5))   // 每轮每 lane 是否被 dummy (确定性, 仿真前一次性消费完 dummyRng)
    // 有效 (round,lane) → 矩阵索引 (按产出顺序: round 外层, lane 内层, 跳过 dummy)
    val matOf = Array.fill(NROUND, MAT_PER_ROUND)(-1)   // matOf(rd)(ki)=该 lane 对应的有效矩阵下标; dummy lane=-1
    val validMatIdx = scala.collection.mutable.ArrayBuffer.empty[(Int, Int)]   // (rd, ki) 按产出顺序
    for (rd <- 0 until NROUND; ki <- 0 until MAT_PER_ROUND if !dummyLane(rd)(ki)) {
      matOf(rd)(ki) = validMatIdx.length; validMatIdx += ((rd, ki))
    }
    val NMAT_VALID = validMatIdx.length   // 有效矩阵数 (无 dummy 时 = NMAT=12; 有 dummy 时更少)
    val dummyCnt  = NMAT - NMAT_VALID     // 被 dummy 跳过的矩阵数

    val Csw = Array.ofDim[Double](NMAT_VALID, cM, cN)
    val acc = Array.ofDim[Double](cM, cN, 4)   // per-cell × 4 路
    for (s <- 0 until totalSlots) {
      val lane    = s % 4
      val phase   = s % SLOTS_PER_ROUND
      val isClear = phase < 4
      val isWb    = phase >= 12
      for (i <- 0 until cM; j <- 0 until cN) {
        acc(i)(j)(lane) = if (isClear) D(s)(i)(j) else acc(i)(j)(lane) + D(s)(i)(j)
        // WB 记录: dummy lane 跳过 (软件与硬件 dummy_writeback 对齐, 该路不产出有效矩阵)
        if (isWb && !dummyLane(s / SLOTS_PER_ROUND)(lane))
          Csw(matOf(s / SLOTS_PER_ROUND)(lane))(i)(j) = acc(i)(j)(lane)
      }
    }

    // 4. 物理 slot 序列: lead-in 空泡 + (bubRng 决定是否插空泡) + trailing 排空
    val slotAtPhys = scala.collection.mutable.ArrayBuffer.empty[Int]
    var leadN = 0
    while (leadN < 16) { slotAtPhys += (-1); leadN += 1 }   // lead-in 空泡 (reset 收敛 + 流水预热)
    var logicalI = 0
    while (logicalI < totalSlots) {
      if (bubRng.exists(_.nextDouble() < 0.5)) slotAtPhys += (-1)   // 空泡: 整条 calc 指令延后
      else { slotAtPhys += logicalI; logicalI += 1 }
    }
    var trailN = 0
    while (trailN < NUM_STATES + tileRows * 4 + tileCols + 40) { slotAtPhys += (-1); trailN += 1 }   // trailing 排空
    def slotOf(t: Int): Int = if (t >= 0 && t < slotAtPhys.length) slotAtPhys(t) else -1

    val BLK_PER_ROUND  = tileRows * MAT_PER_ROUND     // 每轮【每列】块数 (无 dummy 时)
    // 每列期望块序列: 按 (rd 外, tr 反序 中, ki 内) 排列, 跳过 dummy lane.
    //   drain 在 transmit_valid && out_valid 双条件下递增收集, dummy lane 那路 Flow 期输出拍
    //   out_valid=false 被自然剔除, 故剩余有效块顺序与无 dummy 时一致.
    //   每列序列相同 (dummyLane 全局一致; 控制信号在列内经 c-skew+纵向链广播, 同 lane 整列同被跳过).
    val expectedSeq = {
      val seq = scala.collection.mutable.ArrayBuffer.empty[(Int, Int, Int)]   // (rd, tr, ki)
      for (rd <- 0 until NROUND; tr <- (0 until tileRows).reverse; ki <- 0 until MAT_PER_ROUND if !dummyLane(rd)(ki))
        seq += ((rd, tr, ki))
      seq.toArray
    }
    val EXPECT_PER_COL = expectedSeq.length            // 每列期望块数 (dummy 启用时 < NROUND*BLK_PER_ROUND)
    val EXPECT         = EXPECT_PER_COL * tileCols     // 总期望
    val Chw = Array.ofDim[Double](NMAT_VALID, cM, cN)
    val cntCol = Array.fill(tileCols)(0)
    var maxRel = 0.0
    var logBubbles = 0

      // drivePhys(t): 按 seq[t] 驱动 calc 指令 (含空泡); a/b 按 skew 取 seq[t-tr]/seq[t-tc]
      def drivePhys(t: Int): Unit = {
        val s      = slotOf(t)
        val valid  = s >= 0
        val phase  = if (valid) s % SLOTS_PER_ROUND else 0
        val isWbSlot = valid && phase >= 12    // WB: 末 4 拍 (slots 12-15 → lane 0,1,2,3)
        // dummy_writeback (测试5): WB 拍逐 lane 50% 替换为 atomic dummy ——
        //   in_valid=false, writeback=false, dummy_writeback=true. 状态机推进, 但 DPArray 不计算且 DPTile 不 Load.
        val isDummy = isWbSlot && dummyLane(s / SLOTS_PER_ROUND)(s % 4)
        val wb      = isWbSlot && !isDummy
        val dummyWb = isDummy
        val clear  = valid && phase < 4        // CL: 首 4 拍 (slots 0-3)
        val accIdx = if (valid) (s % 4) else 0
        dut.io.in_valid.poke((valid && !isDummy).B)
        dut.io.in_mode_tf32.poke(true.B)
        dut.io.in_mode_fp14.poke(false.B); dut.io.in_mode_fp4.poke(false.B); dut.io.in_mode_int4.poke(false.B)
        dut.io.in_writeback.poke(wb.B)
        dut.io.in_dummy_writeback.poke(dummyWb.B)
        dut.io.in_acc_idx.poke(accIdx.U)
        dut.io.in_acc_clear.poke(clear.B)
        for (r <- 0 until cM) { dut.io.in_u8_scale_a(r).poke(0.S(9.W)); for (p <- 0 until NP) dut.io.in_scale_a(r)(p).poke(0.S(9.W)) }
        for (c <- 0 until cN) { dut.io.in_u8_scale_b(c).poke(0.S(9.W)); for (p <- 0 until NP) dut.io.in_scale_b(c)(p).poke(0.S(9.W)) }
        for (tr <- 0 until tileRows; br <- 0 until bM) {   // a: 行组 tr = seq[t-tr] 的数据 (bubble/越界→0)
          val row = tr * bM + br
          val sa = slotOf(t - tr)
          for (p <- 0 until NP; ctrl <- 0 until 2) {
            val (sg, e, f) = if (sa >= 0) A(sa)(row)(p)(ctrl) else (0, 0, 0)
            dut.io.in_a(row)(p)(ctrl).poke(tf32Pack(sg, e, f).U)
          }
        }
        for (tc <- 0 until tileCols; bc <- 0 until bN) {   // b: 列组 tc = seq[t-tc] 的数据
          val col = tc * bN + bc
          val sb = slotOf(t - tc)
          for (p <- 0 until NP; ctrl <- 0 until 2) {
            val (sg, e, f) = if (sb >= 0) B(sb)(col)(p)(ctrl) else (0, 0, 0)
            dut.io.in_b(col)(p)(ctrl).poke(tf32Pack(sg, e, f).U)
          }
        }
      }

      for (t <- 0 until slotAtPhys.length) {
        if (slotOf(t) < 0) logBubbles += 1
        drivePhys(t)
        dut.clock.step()
        for (tc <- 0 until tileCols) {   // 每列独立计数; transmit_valid=本拍 state 推进 (含 dummy 拍),
          //   out_valid=本拍 flow_reg_idx 指向路 reg_valid (dummy 那路 Flow 期输出时为 false). 二者与:
          //   既推进又数据有效 → 一块有效输出 (dummy 拍因 out_valid=false 被剔除). 块序按 expectedSeq 对齐软件.
          val tv = dut.io.out_transmit_valid(tc).peek().litToBoolean
          val dv = dut.io.out_valid(tc)(0)(0).peek().litToBoolean
          if (tv && dv && cntCol(tc) < EXPECT_PER_COL) {
            val (rd, tr, ki) = expectedSeq(cntCol(tc))   // (round, tileRow, lane) 按产出顺序
            val kmat = matOf(rd)(ki)                      // 该有效矩阵在 Csw/Chw 的下标
            for (br <- 0 until bM; bc <- 0 until bN) {
              val he = toSigned(dut.io.out_exp(tc)(br)(bc).peek().litValue, 10)
              val hf = toSigned(dut.io.out_frac(tc)(br)(bc).peek().litValue, SUM_W)
              Chw(kmat)(tr * bM + br)(tc * bN + bc) = hwToDouble(he, hf)   // 列偏移 tc*bN
            }
            cntCol(tc) += 1
          }
        }
      }
      for (k <- 0 until NMAT_VALID; r <- 0 until cM; c <- 0 until cN) {
        val denom = math.max(math.abs(Csw(k)(r)(c)), 1e-12)
        val rel = math.abs(Chw(k)(r)(c) - Csw(k)(r)(c)) / denom
        if (rel > maxRel) maxRel = rel
      }
      println(s"  [$desc] (${cM}×${cN}, ${tileRows}×${tileCols} tile): 物理 ${slotAtPhys.length} 拍 = 逻辑 $totalSlots + 空泡 $logBubbles; dummy 跳过 $dummyCnt 矩阵 (有效 $NMAT_VALID/$NMAT); 回收 ${cntCol.mkString("+")}=${cntCol.sum}/$EXPECT, max 相对误差 = ${maxRel * 100}%")
    // dump C (HW vs SW) → md (trace.vcd 同目录; 从 cwd 向上逐级查找最新 trace.vcd)
    import java.nio.file.{Files, Paths, Path}
    var latestVcd: Path = null
    var latestM: Long = 0L
    var searchDir: Path = Paths.get(".").toAbsolutePath
    var depth = 0
    while (searchDir != null && depth < 12) {
      val cand = searchDir.resolve("build/chiselsim/DPArrayTopSpec")
      if (Files.exists(cand)) {
        val ws = Files.walk(cand); val it = ws.iterator()
        while (it.hasNext) {
          val p = it.next()
          if (p.getFileName != null && p.getFileName.toString == "trace.vcd" &&
              p.toString.contains(runName)) {
            val m = Files.getLastModifiedTime(p).toMillis
            if (m > latestM) { latestM = m; latestVcd = p }
          }
        }
        ws.close()
      }
      searchDir = searchDir.getParent; depth += 1
    }
    val outDir = if (latestVcd != null) latestVcd.getParent
                 else { val fb = Paths.get("build/chiselsim/DPArrayTopSpec"); Files.createDirectories(fb); fb }
    val mdPath = outDir.resolve(mdFile)
    val sb = new StringBuilder
    sb.append(s"# DPArrayTop ${cM}×${cN} (${tileRows}×${tileCols} tile) $desc\n\n")
    sb.append(s"- calc 指令空泡 $logBubbles 拍; dummy 跳过 $dummyCnt 矩阵 (有效 $NMAT_VALID/$NMAT); drain 回收 ${cntCol.mkString("+")}=${cntCol.sum} / 期望 $EXPECT\n- max 相对误差: ${maxRel * 100}%\n")
    sb.append(s"- 每路输出 = 4 次 dot 之和 (K=4 累加: CL→AC→WB, acc_idx 轮询 0/1/2/3); dummy lane 的 WB 拍被替换为 dummy_writeback (不写回, 不产出有效矩阵)\n")
    if (dummyRng.isDefined) {
      val rows = (0 until NROUND).map(rd =>
        s"  轮${rd + 1}: " + (0 until MAT_PER_ROUND).map(ki => if (dummyLane(rd)(ki)) s"lane$ki=DUMMY" else s"lane$ki=ok").mkString(" "))
      sb.append(s"- dummy_writeback 替换表 (50% 逐 lane):\n${rows.mkString("\n")}\n")
    }
    sb.append(s"- 波形 trace.vcd: ${outDir.resolve("trace.vcd").toAbsolutePath}\n\n")
    for (rd <- 0 until NROUND) {
      sb.append(s"## 第 ${rd + 1} 轮 (slot ${rd * SLOTS_PER_ROUND}..${rd * SLOTS_PER_ROUND + 15})\n\n")
      for (ki <- 0 until MAT_PER_ROUND) {
        if (dummyLane(rd)(ki)) {
          sb.append(s"### 结果 lane=$ki: ★ DUMMY (WB 拍替换为 dummy_writeback, 该路不写回)\n\n")
        } else {
          val k = matOf(rd)(ki)
          sb.append(s"### 结果 C$k (lane=$ki, = 4 次 dot 之和)  (每行: HW[c...] | SW[c...])\n```\n")
          for (r <- 0 until cM) {
            val hw = (0 until cN).map(c => f"${Chw(k)(r)(c)}%.4e")
            val sw = (0 until cN).map(c => f"${Csw(k)(r)(c)}%.4e")
            sb.append(s"r$r: ").append(hw.mkString(" ")).append("  |  ").append(sw.mkString(" ")).append("\n")
          }
          sb.append("```\n\n")
        }
      }
    }
    Files.write(mdPath, sb.toString.getBytes("UTF-8"))
    println(s"  数据 md 已写入: ${mdPath.toAbsolutePath}")

    for (tc <- 0 until tileCols)
      assert(cntCol(tc) == EXPECT_PER_COL,
        s"列 $tc 回收 ${cntCol(tc)} 块, 期望 $EXPECT_PER_COL (drain 不完整 / dummy 拍未被 out_valid 正确剔除 / 有效块多收或少收)")
    assert(maxRel < 0.02, s"max 相对误差 ${maxRel * 100}% >= 2%")
  }

  it should "run all 2x2 control and numeric scenarios from one compile in parallel" in {
    compiled.runParallel(
      "state-writeback" -> testWritebackState,
      "state-transmit" -> testTransmitValid,
      "mxfp8" -> { dut =>
        runNonzeroScaledTest(dut = dut, useMXFP8 = true, cM = cM, cN = cN)
      },
      "mxfp4" -> { dut =>
        runNonzeroScaledTest(dut = dut, useMXFP8 = false, cM = cM, cN = cN)
      },
      "acc-basic" -> { dut =>
        runAccTest(
          dut = dut,
          runName = "acc-basic",
          cM = cM,
          cN = cN,
          bubRng = None,
          mdFile = s"dp_${cM}x${cN}_3round_data.md",
          desc = "3 轮真实累加 (无空泡)")
      },
      "acc-bubble" -> { dut =>
        runAccTest(
          dut = dut,
          runName = "acc-bubble",
          cM = cM,
          cN = cN,
          bubRng = Some(new scala.util.Random(2718)),
          mdFile = s"dp_${cM}x${cN}_bubble_data.md",
          desc = "3 轮真实累加 + 50% calc 空泡")
      },
      "acc-dummy" -> { dut =>
        runAccTest(
          dut = dut,
          runName = "acc-dummy",
          cM = cM,
          cN = cN,
          bubRng = Some(new scala.util.Random(2718)),
          mdFile = s"dp_${cM}x${cN}_dummy_data.md",
          desc = "3 轮真实累加 + 50% calc 空泡 + 50% WB dummy_writeback",
          dummyRng = Some(new scala.util.Random(16180)))
      })
  }
}
