package rvtng.fpmath

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util.log2Ceil
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.fpmath.DPArray.DPUnit

import java.util.concurrent.atomic.AtomicInteger
import scala.util.Random

// ============================================================================
// DPUnit ChiselSim 测试 — 固定 16 路输入，按 8 对组织
// ============================================================================
// 流式 SB 模式: SB(cycle+LATENCY-1) = expected, cycle>=LATENCY-1 时检查
// 确定性测试: poke → step(LATENCY) → expect
// ============================================================================

class DPUnitSpec extends AnyFlatSpec with rvtng.ParallelChiselSim {
  behavior of "DPUnit"

  val N_GROUPS  = 8                                    // 固定 16 路的 8 个输入组
  val N_LANES  = N_GROUPS * 2                          // 16
  val FRAC_W   = 32
  val SUM_W    = FRAC_W + log2Ceil(N_LANES)                                    // 36

  // 流水线寄存器枚举 (s0→s7):
  //   s0→s1: 输入解码、乘法操作数门控寄存                            ← 1
  //   s1→s2: 4×4 乘法与部分积归约                                   ← 2
  //   s2→s3: 指数最大值、差值与乘积寄存                              ← 3
  //   s3→s4: 尾数对齐与组指数寄存                                    ← 4
  //   s4→s5: DPUnit s4_reg_* (exp 对齐参数)                         ← 5
  //   s5→s6: DPUnit s5_reg_* (未归一化和 + acc控制)                 ← 6
  //   s6→s7: DPUnit s6_reg_* (归一化输出)                            ← 7
  val LATENCY  = 7

  private lazy val compiled = compileCached(
    cacheKey = "fpmath-dpunit-fixed16",
    module = new DPUnit(FRAC_W))
  private val runIndex = new AtomicInteger(0)

  private def runDPUnit(stimulus: DPUnit => Unit): Unit =
    compiled.run(s"dpunit-${runIndex.getAndIncrement()}")(stimulus)

  private val U12_MAP = Seq(
    (2, 2), (2, 1), (1, 2), (2, 0), (1, 1),
    (0, 2), (1, 0), (0, 1), (0, 0))

  private def fp4Magnitude(value: Int): Int = ((value >> 1) & 3) match {
    case 0 => value & 1
    case 1 => 2 + (value & 1)
    case 2 => 4 + ((value & 1) << 1)
    case 3 => 8 + ((value & 1) << 2)
  }

  private def multiplierOperand(
    value: BigInt,
    modeTf32: Boolean,
    modeFp14: Boolean,
    isFp4: Boolean,
    isS4: Boolean,
    leftOperand: Boolean
  ): Seq[Int] = {
    val blocks12 = Seq.tabulate(3)(i => ((value >> (4 * i)) & 0xf).toInt)
    val blocks8 = Seq.tabulate(2)(group =>
      Seq.tabulate(2)(i => ((value >> (group * 8 + 4 * i)) & 0xf).toInt))
    val magnitudes = Seq.tabulate(8) { i =>
      val nibble = ((value >> (4 * i)) & 0xf).toInt
      if (isFp4) fp4Magnitude(nibble)
      else if (isS4 && (nibble & 8) != 0) ((nibble ^ 0xf) + 1) & 0xf
      else nibble
    }

    Seq.tabulate(9) { k =>
      if (modeTf32) {
        val (aIdx, bIdx) = U12_MAP(k)
        blocks12(if (leftOperand) aIdx else bIdx)
      } else if (modeFp14) {
        if (k == 4) 0
        else {
          val group = if (k < 4) 0 else 1
          val local = if (k < 4) k else k - 5
          val block = 1 - (if (leftOperand) local / 2 else local % 2)
          blocks8(group)(block)
        }
      } else if (k < 8) magnitudes(k)
      else 0
    }
  }

  private def clearS1Operands(dut: DPUnit): Unit = {
    for (lane <- 0 until N_LANES; k <- 0 until 9) {
      dut.io.s1_mul_a(lane)(k).poke(0.U)
      dut.io.s1_mul_b(lane)(k).poke(0.U)
    }
  }

  /** 模拟 DPArray 的 s0→s1 RegEnable：时钟沿后更新下一拍的乘法操作数。 */
  private def driveS1Operands(dut: DPUnit): Unit = {
    val modeTf32 = dut.io.s0_mode_tf32.peek().litToBoolean
    val modeFp14 = dut.io.s0_mode_fp14.peek().litToBoolean
    val aIsFp4 = dut.io.s0_mode_a_is_fp4.peek().litToBoolean
    val bIsFp4 = dut.io.s0_mode_b_is_fp4.peek().litToBoolean
    val aIsS4 = dut.io.s0_mode_a_is_s4.peek().litToBoolean
    val bIsS4 = dut.io.s0_mode_b_is_s4.peek().litToBoolean

    for (lane <- 0 until N_LANES) {
      val a = multiplierOperand(
        dut.io.s0_a(lane).peek().litValue, modeTf32, modeFp14, aIsFp4, aIsS4, leftOperand = true)
      val b = multiplierOperand(
        dut.io.s0_b(lane).peek().litValue, modeTf32, modeFp14, bIsFp4, bIsS4, leftOperand = false)
      for (k <- 0 until 9) {
        dut.io.s1_mul_a(lane)(k).poke(a(k).U)
        dut.io.s1_mul_b(lane)(k).poke(b(k).U)
      }
    }
  }

  private def step(dut: DPUnit, cycles: Int = 1): Unit = {
    for (_ <- 0 until cycles) {
      dut.clock.step()
      driveS1Operands(dut)
    }
  }

  // ═══════════════════════════════════════════════════════════════════
  // 辅助函数
  // ═══════════════════════════════════════════════════════════════════

  /** 有符号 BigInt → 正补码位模式 (用于 SInt expect 比较) */
  private def twosC(value: BigInt, width: Int): BigInt = {
    val mask = (BigInt(1) << width) - 1
    if (value < 0) (value + (BigInt(1) << width)) & mask else value & mask
  }

  /** 补码位模式 → 有符号 BigInt (width 位范围内) */
  private def fromTwosC(bits: BigInt, width: Int): BigInt = {
    val signBit = BigInt(1) << (width - 1)
    if ((bits & signBit) != 0) bits - (BigInt(1) << width) else bits
  }

  /** TF32 编码: {sign[31], exp[24:16], frac[10:0]} — 对齐硬件 E9M11 格式 */
  private def tf32Pack(sign: Int, exp: Int, frac: Int): BigInt =
    (BigInt(sign & 1) << 31) | (BigInt(exp & 0x1FF) << 16) | BigInt(frac & 0x7FF)

  /** 归一化: 左移消前导符号位, exp 同步调减 */
  private def normalize(frac: BigInt, exp: BigInt, width: Int): (BigInt, BigInt) = {
    if (frac == 0) return (BigInt(0), BigInt(0))
    val bits    = twosC(frac, width)
    val sign    = if ((bits >> (width - 1)) != 0) 1 else 0
    val signBit = width - 1
    for (i <- signBit - 1 to 0 by -1) {
      if (((bits >> i) & 1) != sign) {
        val shift = signBit - 1 - i
        return (twosC(frac << shift, width), exp - shift)
      }
    }
    (twosC(frac, width), exp)
  }

  // ═══════════════════════════════════════════════════════════════════
  // TF32 decimal 参考模型 (匹配 calc/tf32_to_dec.py)
  // ═══════════════════════════════════════════════════════════════════

  /** TF32 (sign, exp, frac) → Double: value = (-1)^s × (frac/1024) × 2^exp */
  private def tf32Double(sign: Int, exp: Int, frac: Int): Double = {
    val s = if (sign != 0) -1.0 else 1.0
    s * (frac.toDouble / 1024.0) * Math.pow(2.0, exp.toDouble)
  }

  /** 硬件输出 (exp, frac) → Double
    *   frac 格式: 1符号+1整数+(SUM_W-2)小数, 即真实值 = (frac / 2^(SUM_W-2)) × 2^exp
    *   注: peekValue 对 SInt 直接返回有符号 BigInt, 无需 fromTwosC */
  private def hwToDouble(expBits: BigInt, fracBits: BigInt): Double = {
    fracBits.toDouble * Math.pow(2.0, expBits.toDouble - (SUM_W - 2).toDouble)
  }

  /** 相对误差比较, 小值设绝对门限 */
  private def approxEq(a: Double, b: Double, relTol: Double = 1e-9, absFloor: Double = 1e-30): Boolean = {
    val denom = Math.max(Math.abs(b), absFloor)
    Math.abs(a - b) / denom < relTol
  }

  // ═══════════════════════════════════════════════════════════════════
  // 通用定点累加参考模型 (FP14/FP4/INT4 共用)
  // ═══════════════════════════════════════════════════════════════════

  /** 单步定点参考模型: (16 lane mant/exp) + 累加器状态 → 归一化输出 */
  private def dpUnitStep(
    laneMant: Seq[BigInt],
    laneExp:  Seq[BigInt],
    accFrac:  BigInt,
    accExp:   BigInt,
    clear:    Boolean
  ): (BigInt, BigInt) = {
    val globalMax = laneExp.max
    val aligned = laneMant.zip(laneExp).map { case (frac, exp) =>
      val shift = globalMax - exp
      if (shift >= 0) frac >> shift.toInt else frac << (-shift).toInt
    }
    val treeSum = aligned.sum
    val rawSum = if (clear) treeSum else {
      val combinedMax = if (globalMax > accExp) globalMax else accExp
      val cinA  = if (accExp < combinedMax) accFrac >> (combinedMax - accExp).toInt else accFrac
      val treeA = if (globalMax < combinedMax) treeSum >> (combinedMax - globalMax).toInt else treeSum
      cinA + treeA
    }
    val combinedMax = if (clear) globalMax else {
      if (globalMax > accExp) globalMax else accExp
    }
    val (normFull, shift) = {
      if (rawSum == 0) (BigInt(0), 0)
      else {
        val width = SUM_W + 1
        val bits = twosC(rawSum, width)
        val sign = if ((bits >> (width - 1)) != 0) 1 else 0
        var s = 0
        var found = false
        for (i <- width - 2 to 0 by -1 if !found) {
          if (((bits >> i) & 1) != sign) { s = width - 2 - i; found = true }
        }
        if (found) (rawSum << s, s) else (rawSum, 0)
      }
    }
    val fracOut = if (rawSum == 0) BigInt(0)
                  else fromTwosC(twosC(normFull, SUM_W + 1) >> 1, SUM_W)
    val expOut  = combinedMax - shift + (if (rawSum == 0) 0 else 1)
    (fracOut, expOut)
  }

  // ═══════════════════════════════════════════════════════════════════
  // initDUT — 初始化输入与四路累加寄存器
  // ═══════════════════════════════════════════════════════════════════

  private def initDUT(dut: DPUnit): Unit = {
    // valid 先关
    dut.io.s0_valid.poke(false.B)
    dut.io.s0_mode_tf32.poke(false.B)
    dut.io.s0_mode_fp14.poke(false.B)
    dut.io.s0_mode_4bit.poke(false.B)
    dut.io.s0_mode_a_is_fp4.poke(false.B)
    dut.io.s0_mode_b_is_fp4.poke(false.B)
    dut.io.s0_mode_a_is_s4.poke(false.B)
    dut.io.s0_mode_b_is_s4.poke(false.B)
    dut.io.s0_acc_clear.poke(false.B)
    dut.io.s0_acc_idx.poke(0.U)
    for (p <- 0 until N_GROUPS; c <- 0 until 2) {
      dut.io.s0_a(p * 2 + c).poke(0.U)
      dut.io.s0_b(p * 2 + c).poke(0.U)
    }
    for (p <- 0 until N_GROUPS) {
      dut.io.s0_u4_scale_a(p).poke(0.S(9.W))
      dut.io.s0_u4_scale_b(p).poke(0.S(9.W))
    }
    dut.io.s4_u8_scale_a.poke(0.S(9.W))
    dut.io.s4_u8_scale_b.poke(0.S(9.W))
    clearS1Operands(dut)
    // valid 开: TF32 模式下灌零填 pipeline, 逐 bank 清零 acc_reg
    dut.io.s0_mode_tf32.poke(true.B)
    dut.io.s0_valid.poke(true.B)
    dut.io.s0_acc_clear.poke(true.B)
    for (bank <- 0 until 4) {
      dut.io.s0_acc_idx.poke(bank.U)
      step(dut, 1)
    }
    step(dut, LATENCY + 2 - 4)
    // valid 关: 排空 pipeline
    dut.io.s0_valid.poke(false.B)
    step(dut, LATENCY)
  }

  /** 向硬件喂入 TF32 lane 数据: Seq[(signA, expA, expB, fracA, fracB, signB)] */
  private def feedTF32(dut: DPUnit, lanes: Seq[(Int,Int,Int,Int,Int,Int)]): Unit = {
    for (p <- 0 until N_GROUPS; c <- 0 until 2) {
      val (signA, expA, expB, fracA, fracB, signB) = lanes(p * 2 + c)
      dut.io.s0_a(p * 2 + c).poke(tf32Pack(signA, expA, fracA).U)
      dut.io.s0_b(p * 2 + c).poke(tf32Pack(signB, expB, fracB).U)
    }
  }

  private def issueTF32Once(
    dut: DPUnit,
    accIdx: Int,
    clear: Boolean,
    lanes: Seq[(Int,Int,Int,Int,Int,Int)]
  ): Unit = {
    dut.io.s0_mode_tf32.poke(true.B)
    dut.io.s0_mode_fp14.poke(false.B)
    dut.io.s0_mode_4bit.poke(false.B)
    dut.io.s0_acc_idx.poke(accIdx.U)
    dut.io.s0_acc_clear.poke(clear.B)
    feedTF32(dut, lanes)
    dut.io.s0_valid.poke(true.B)
    step(dut, 1)
    dut.io.s0_valid.poke(false.B)
    step(dut, LATENCY - 1)
  }

  private case class FourBitKind(
    name: String,
    isFp4: Boolean,
    isS4: Boolean,
    code: Int,
    decode: Int => Double)

  private val fourBitKinds = Seq(
    FourBitKind("fp4", isFp4 = true,  isS4 = false, 0x3, fp4ToDouble),
    FourBitKind("u4",  isFp4 = false, isS4 = false, 0x6, _.toDouble),
    FourBitKind("s4",  isFp4 = false, isS4 = true,  0xe, int4ToDouble))

  private def prepareSingleLane(dut: DPUnit): Unit = {
    for (lane <- 0 until N_LANES) {
      dut.io.s0_a(lane).poke(0.U)
      dut.io.s0_b(lane).poke(0.U)
    }
    for (group <- 0 until N_GROUPS) {
      dut.io.s0_u4_scale_a(group).poke(0.S(9.W))
      dut.io.s0_u4_scale_b(group).poke(0.S(9.W))
    }
    dut.io.s4_u8_scale_a.poke(0.S(9.W))
    dut.io.s4_u8_scale_b.poke(0.S(9.W))
    dut.io.s0_acc_idx.poke(0.U)
    dut.io.s0_acc_clear.poke(true.B)
  }

  private def finishSingleLane(dut: DPUnit, expected: Double, clue: String): Unit = {
    dut.io.s0_valid.poke(true.B)
    step(dut)
    dut.io.s0_valid.poke(false.B)
    step(dut, LATENCY - 1)
    val actual = hwToDouble(
      dut.io.s7_exp.peekValue().asBigInt,
      dut.io.s7_frac.peekValue().asBigInt)
    assert(Math.abs(actual - expected) < 1e-6,
      s"$clue result was $actual, expected $expected")
  }

  private def runTf32Mode(dut: DPUnit): Unit = {
    initDUT(dut)
    prepareSingleLane(dut)
    dut.io.s0_mode_tf32.poke(true.B)
    dut.io.s0_mode_fp14.poke(false.B)
    dut.io.s0_mode_4bit.poke(false.B)
    dut.io.s0_mode_a_is_fp4.poke(false.B)
    dut.io.s0_mode_b_is_fp4.poke(false.B)
    dut.io.s0_mode_a_is_s4.poke(false.B)
    dut.io.s0_mode_b_is_s4.poke(false.B)
    dut.io.s0_a(0).poke(tf32Pack(0, 0, 1024).U)
    dut.io.s0_b(0).poke(tf32Pack(1, 0, 1536).U)
    finishSingleLane(dut, expected = -1.5, clue = "TF32")
  }

  private def runFp14Mode(dut: DPUnit): Unit = {
    initDUT(dut)
    prepareSingleLane(dut)
    dut.io.s0_mode_tf32.poke(false.B)
    dut.io.s0_mode_fp14.poke(true.B)
    dut.io.s0_mode_4bit.poke(false.B)
    dut.io.s0_mode_a_is_fp4.poke(false.B)
    dut.io.s0_mode_b_is_fp4.poke(false.B)
    dut.io.s0_mode_a_is_s4.poke(false.B)
    dut.io.s0_mode_b_is_s4.poke(false.B)
    dut.io.s0_a(0).poke(fp14Pack(0, 0, 128, 0, 0, 128).U)
    dut.io.s0_b(0).poke(fp14Pack(0, 0, 192, 1, 0, 128).U)
    finishSingleLane(dut, expected = 0.5, clue = "FP14")
  }

  private def runFourBitMode(dut: DPUnit, a: FourBitKind, b: FourBitKind): Unit = {
    initDUT(dut)
    prepareSingleLane(dut)
    dut.io.s0_mode_tf32.poke(false.B)
    dut.io.s0_mode_fp14.poke(false.B)
    dut.io.s0_mode_4bit.poke(true.B)
    dut.io.s0_mode_a_is_fp4.poke(a.isFp4.B)
    dut.io.s0_mode_b_is_fp4.poke(b.isFp4.B)
    dut.io.s0_mode_a_is_s4.poke(a.isS4.B)
    dut.io.s0_mode_b_is_s4.poke(b.isS4.B)
    dut.io.s0_a(0).poke(a.code.U)
    dut.io.s0_b(0).poke(b.code.U)
    finishSingleLane(
      dut,
      expected = a.decode(a.code) * b.decode(b.code),
      clue = s"${a.name}×${b.name}")
  }

  it should "cover TF32, FP14 and the full FP4/U4/S4 operand matrix in parallel" in {
    val scalarModes: Seq[(String, DPUnit => Unit)] = Seq(
      "tf32" -> runTf32Mode,
      "fp14" -> runFp14Mode)
    val fourBitModes = for {
      a <- fourBitKinds
      b <- fourBitKinds
    } yield s"${a.name}-${b.name}" -> ((dut: DPUnit) => runFourBitMode(dut, a, b))

    compiled.runParallel((scalarModes ++ fourBitModes): _*)
  }

  // ═══════════════════════════════════════════════════════════════════
  // 测试 1: flush 后输出零
  // ═══════════════════════════════════════════════════════════════════

  it should "output zero after pipeline flush" in {
    runDPUnit { dut =>
      initDUT(dut)
      dut.io.s7_exp.expect(0.S(10.W))
      dut.io.s7_frac.expect(0.S(SUM_W.W))
    }
  }

  it should "multiply mixed E2M1 and S4 operands with the correct binary point" in {
    runDPUnit { dut =>
      initDUT(dut)

      dut.io.s0_mode_tf32.poke(false.B)
      dut.io.s0_mode_fp14.poke(false.B)
      dut.io.s0_mode_4bit.poke(true.B)
      dut.io.s0_mode_a_is_fp4.poke(true.B)
      dut.io.s0_mode_b_is_fp4.poke(false.B)
      dut.io.s0_mode_a_is_s4.poke(false.B)
      dut.io.s0_mode_b_is_s4.poke(true.B)
      dut.io.s0_acc_idx.poke(0.U)
      dut.io.s0_acc_clear.poke(true.B)
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        dut.io.s0_a(p * 2 + c).poke(0.U)
        dut.io.s0_b(p * 2 + c).poke(0.U)
      }
      // E2M1 0x3 = +1.5, S4 0xe = -2.  One active nibble gives -3.
      dut.io.s0_a(0 * 2 + 0).poke(0x3.U)
      dut.io.s0_b(0 * 2 + 0).poke(0xe.U)
      dut.io.s0_valid.poke(true.B)
      step(dut)
      dut.io.s0_valid.poke(false.B)
      step(dut, LATENCY - 1)

      val value = hwToDouble(
        dut.io.s7_exp.peekValue().asBigInt,
        dut.io.s7_frac.peekValue().asBigInt)
      assert(Math.abs(value + 3.0) < 1e-6, s"mixed E2M1/S4 result was $value")
    }
  }

  it should "preserve U4 values above the S4 positive range" in {
    runDPUnit { dut =>
      initDUT(dut)

      dut.io.s0_mode_tf32.poke(false.B)
      dut.io.s0_mode_4bit.poke(true.B)
      dut.io.s0_mode_a_is_fp4.poke(false.B)
      dut.io.s0_mode_b_is_fp4.poke(false.B)
      dut.io.s0_mode_a_is_s4.poke(false.B)
      dut.io.s0_mode_b_is_s4.poke(false.B)
      dut.io.s0_acc_idx.poke(0.U)
      dut.io.s0_acc_clear.poke(true.B)
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        dut.io.s0_a(p * 2 + c).poke(0.U)
        dut.io.s0_b(p * 2 + c).poke(0.U)
      }
      // U4 0xf is +15, so one active product is 225.  Treating the same
      // nibble as S4 would produce (+1), which catches lost signedness mode.
      dut.io.s0_a(0 * 2 + 0).poke(0xf.U)
      dut.io.s0_b(0 * 2 + 0).poke(0xf.U)
      dut.io.s0_valid.poke(true.B)
      step(dut)
      dut.io.s0_valid.poke(false.B)
      step(dut, LATENCY - 1)

      val value = hwToDouble(
        dut.io.s7_exp.peekValue().asBigInt,
        dut.io.s7_frac.peekValue().asBigInt)
      assert(Math.abs(value - 225.0) < 1e-6, s"U4 15x15 result was $value")
    }
  }

  it should "sustain one result per cycle while mixed 4-bit operand formats change" in {
    runDPUnit { dut =>
      initDUT(dut)

      case class Mixed4BitCase(
        aIsFP4: Boolean,
        aIsS4: Boolean,
        bIsFP4: Boolean,
        bIsS4: Boolean,
        a: Int,
        b: Int,
        expected: Double
      )
      val cases = Seq(
        Mixed4BitCase(aIsFP4 = true,  aIsS4 = false,
          bIsFP4 = false, bIsS4 = true,  0x3, 0xe, -3.0),
        Mixed4BitCase(aIsFP4 = false, aIsS4 = false,
          bIsFP4 = true,  bIsS4 = false, 0xf, 0x3, 22.5),
        Mixed4BitCase(aIsFP4 = false, aIsS4 = true,
          bIsFP4 = false, bIsS4 = false, 0xe, 0xf, -30.0),
        Mixed4BitCase(aIsFP4 = true,  aIsS4 = false,
          bIsFP4 = false, bIsS4 = false, 0xb, 0x4, -6.0)
      )

      dut.io.s0_mode_tf32.poke(false.B)
      dut.io.s0_mode_fp14.poke(false.B)
      dut.io.s0_mode_4bit.poke(true.B)
      dut.io.s0_acc_clear.poke(true.B)
      for (lane <- 0 until N_LANES) {
        dut.io.s0_a(lane).poke(0.U)
        dut.io.s0_b(lane).poke(0.U)
      }

      dut.io.s0_valid.poke(true.B)
      cases.zipWithIndex.foreach { case (testCase, bank) =>
        dut.io.s0_mode_a_is_fp4.poke(testCase.aIsFP4.B)
        dut.io.s0_mode_a_is_s4.poke(testCase.aIsS4.B)
        dut.io.s0_mode_b_is_fp4.poke(testCase.bIsFP4.B)
        dut.io.s0_mode_b_is_s4.poke(testCase.bIsS4.B)
        dut.io.s0_acc_idx.poke(bank.U)
        dut.io.s0_a(0).poke(testCase.a.U)
        dut.io.s0_b(0).poke(testCase.b.U)
        step(dut)
      }
      dut.io.s0_valid.poke(false.B)
      step(dut, LATENCY - cases.size)

      cases.foreach { testCase =>
        dut.io.s7_valid.expect(true.B)
        val value = hwToDouble(
          dut.io.s7_exp.peekValue().asBigInt,
          dut.io.s7_frac.peekValue().asBigInt)
        assert(Math.abs(value - testCase.expected) < 1e-6,
          s"mixed 4-bit burst expected ${testCase.expected}, got $value")
        step(dut)
      }
      dut.io.s7_valid.expect(false.B)
    }
  }

  // ═══════════════════════════════════════════════════════════════════
  // 测试 2: clear=1 归一化 (16 lanes)
  // ═══════════════════════════════════════════════════════════════════

  it should "produce normalized tree_sum when clear=1" in {
    runDPUnit { dut =>
      initDUT(dut)

      dut.io.s0_mode_tf32.poke(true.B)
      dut.io.s0_acc_clear.poke(true.B)
      dut.io.s0_acc_idx.poke(0.U)
      dut.io.s0_valid.poke(true.B)

      // 16 路 tf32(0,0,1) → 每路 mant=1×1<<7=128, treeSum=2048
      // array_exp=0, adjusted_exp = 0 - 27(fracBits) = -27
      val lanes = Seq.fill(N_LANES)((0, 0, 0, 1, 1, 0))  // signB=0 保持原有行为
      feedTF32(dut, lanes)
      step(dut, LATENCY)
      // 归一化: treeSum=2048, adjusted_exp=0-27+34=7,
      //   HW: shift=24, exp=7-24+1=-16; normalize: shift=23, exp=7-23=-16
      //   frac=17179869184  (2^34, 即 bit[34]=1: 1符号+1整数+34小数)
      val treeSum = BigInt(N_LANES) * 128  // 2048
      val adjustedExp = 0 - 27 + (SUM_W - 2)  // = 7: u12 fracBits + EXP_OFFSET
      val (eFrac, eExp) = normalize(treeSum, adjustedExp, SUM_W)
      dut.io.s7_exp.expect(eExp.S(10.W))
      dut.io.s7_frac.expect(eFrac.S(SUM_W.W))
    }
  }

  // ═══════════════════════════════════════════════════════════════════
  // 测试 3: 有符号累加 (8 正 + 8 负 → zero)
  // ═══════════════════════════════════════════════════════════════════

  it should "handle signed accumulation (8+ 8- mixed signs → zero)" in {
    runDPUnit { dut =>
      initDUT(dut)

      dut.io.s0_mode_tf32.poke(true.B)
      dut.io.s0_acc_clear.poke(true.B)
      dut.io.s0_acc_idx.poke(0.U)
      dut.io.s0_valid.poke(true.B)

      // 8 路正 (+128) + 8 路负 (-128) → treeSum=0
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        val neg = (p * 2 + c) >= N_LANES / 2
        val s = if (neg) 1 else 0
        dut.io.s0_a(p * 2 + c).poke(tf32Pack(s, 0, 1).U)
        dut.io.s0_b(p * 2 + c).poke(tf32Pack(0, 0, 1).U)
      }

      step(dut, LATENCY)

      dut.io.s7_exp.expect(0.S(10.W))
      dut.io.s7_frac.expect(0.S(SUM_W.W))
    }
  }

  it should "preserve the accumulator across a zero dot-product" in {
    runDPUnit { dut =>
      initDUT(dut)

      dut.io.s0_mode_tf32.poke(true.B)
      dut.io.s0_acc_idx.poke(0.U)
      dut.io.s0_valid.poke(true.B)

      dut.io.s0_acc_clear.poke(true.B)
      val zeroLowExp = tf32Pack(0, -256, 0)
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        dut.io.s0_a(p * 2 + c).poke(zeroLowExp.U)
        dut.io.s0_b(p * 2 + c).poke(zeroLowExp.U)
      }
      dut.io.s0_a(0 * 2 + 0).poke(tf32Pack(0, -20, 1024).U)
      dut.io.s0_b(0 * 2 + 0).poke(tf32Pack(0,   0, 1024).U)
      step(dut, LATENCY)
      val firstExp = dut.io.s7_exp.peekValue().asBigInt
      val firstFrac = dut.io.s7_frac.peekValue().asBigInt
      assert(firstFrac != 0, "first dot-product should produce a non-zero accumulator value")

      dut.io.s0_acc_clear.poke(false.B)
      val zeroHighExp = tf32Pack(0, 0, 0)
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        dut.io.s0_a(p * 2 + c).poke(zeroHighExp.U)
        dut.io.s0_b(p * 2 + c).poke(zeroHighExp.U)
      }
      step(dut, LATENCY)
      dut.io.s7_exp.expect(firstExp.S(10.W))
      dut.io.s7_frac.expect(firstFrac.S(SUM_W.W))
    }
  }

  it should "accumulate a small value after a cleared zero partial" in {
    runDPUnit { dut =>
      initDUT(dut)

      val zeroLanes = Seq.fill(N_LANES)((0, -256, -256, 0, 0, 0))
      val smallLanes = Seq.tabulate(N_LANES) { i =>
        if (i == 0) (0, 0, -129, 1024, 1024, 0) else (0, -256, -256, 0, 0, 0)
      }

      issueTF32Once(dut, accIdx = 0, clear = true, zeroLanes)
      dut.io.s7_frac.expect(0.S(SUM_W.W))
      dut.io.s7_exp.expect(0.S(10.W))

      issueTF32Once(dut, accIdx = 1, clear = true, smallLanes)
      val expectedExp = dut.io.s7_exp.peekValue().asBigInt
      val expectedFrac = dut.io.s7_frac.peekValue().asBigInt
      assert(expectedFrac != 0, "small clear dot-product should be non-zero")

      issueTF32Once(dut, accIdx = 0, clear = false, smallLanes)
      dut.io.s7_exp.expect(expectedExp.S(10.W))
      dut.io.s7_frac.expect(expectedFrac.S(SUM_W.W))
    }
  }

  // ═══════════════════════════════════════════════════════════════════
  // 测试 4: 流式随机 scoreboard (TF32) — decimal 参考模型
  // ═══════════════════════════════════════════════════════════════════
  // 参考 calc/tf32_to_dec.py: 将 32-bit 输入转为十进制 double,
  // 计算 16 路点积 (Σ a_i×b_i), 累加器独立维护,
  // 硬件输出 (exp, frac) 解码回 double 后比较。
  // ═══════════════════════════════════════════════════════════════════

  it should "match scoreboard across random multi-cycle accumulation (TF32)" in {
    runDPUnit(dut => runTf32Scoreboard(dut, new Random(42), NUM = 1000))
  }

  /** TF32 流式随机 scoreboard 主体 */
  private def runTf32Scoreboard(dut: DPUnit, rng: Random, NUM: Int): Unit = {
    initDUT(dut)

    dut.io.s0_mode_tf32.poke(true.B)
    for (p <- 0 until N_GROUPS) {
      dut.io.s0_u4_scale_a(p).poke(0.S(9.W))
      dut.io.s0_u4_scale_b(p).poke(0.S(9.W))
    }

    // 4-bank 累加器 (double)
    val accRef = Array.fill(4)(0.0)
    // 流式 scoreboard: 保存输入时累加器状态的期望 double 值
    val SB_VAL = Array.fill(NUM + LATENCY)(0.0)
    val IN_CLEAR = Array.fill(NUM)(false)
    var maxRelErr = 0.0
    var maxRelHwVal = 0.0
    var maxRelRefVal = 0.0

    for (cycle <- 0 until NUM) {
      val doClear = rng.nextInt(10) == 0
      val idx     = cycle % 4
      IN_CLEAR(cycle) = doClear
      dut.io.s0_acc_clear.poke(doClear.B)
      dut.io.s0_acc_idx.poke(idx.U)
      dut.io.s0_valid.poke(true.B)

      // 16 路 TF32 点积 (全范围, 规格化 frac bit10=1)
      var dotSum = 0.0
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        val i     = p * 2 + c
        val expA  = rng.nextInt(31) - 15       // [-15, 15]  限制范围保证多数 lane 参与累加
        val expB  = rng.nextInt(31) - 15       // [-15, 15]
        val fracA = rng.nextInt(1024) + 1024     // [1024, 2047]  规格化, bit10=1
        val fracB = rng.nextInt(1024) + 1024
        val signA = rng.nextInt(2)
        val signB = rng.nextInt(2)

        dut.io.s0_a(p * 2 + c).poke(tf32Pack(signA, expA, fracA).U)
        dut.io.s0_b(p * 2 + c).poke(tf32Pack(signB, expB, fracB).U)

        val aVal = tf32Double(signA, expA, fracA)
        val bVal = tf32Double(signB, expB, fracB)
        dotSum += aVal * bVal
      }

      // 参考累加器更新 + 流式 SB 记录
      accRef(idx) = if (doClear) dotSum else accRef(idx) + dotSum
      SB_VAL(cycle + LATENCY - 1) = accRef(idx)

      step(dut)

      // 流式检查 (流水线延迟 LATENCY=8 拍后输出有效)
      if (cycle >= LATENCY - 1) {
        val hwExp  = dut.io.s7_exp.peekValue().asBigInt
        val hwFrac = dut.io.s7_frac.peekValue().asBigInt

        val hwVal = hwToDouble(hwExp, hwFrac)
        val refVal = SB_VAL(cycle)
        val denom = Math.max(Math.abs(refVal), 1e-10)
        val relErr = Math.abs(hwVal - refVal) / denom
        if (relErr > maxRelErr) {
          maxRelErr = relErr
          maxRelHwVal = hwVal
          maxRelRefVal = refVal
        }

        // if (!approxEq(hwVal, refVal)) {
        //   val inCycle = cycle - LATENCY + 1
        //   println(s"\n=== MISMATCH output_cycle=$cycle input_cycle=$inCycle ===")
        //   println(s"  HW:  exp=$hwExp  frac=$hwFrac  → value=$hwVal")
        //   println(s"  REF: value=$refVal")
        //   println(s"  clear=${IN_CLEAR(inCycle)}")
        // }
      }
    }

    // 排空 pipeline
    dut.io.s0_valid.poke(false.B)
    step(dut, LATENCY)
    println(s"  max relative error: ${maxRelErr * 100}%")
    println(s"    HW:  $maxRelHwVal")
    println(s"    REF: $maxRelRefVal")
    assert(maxRelErr < 0.05, s"max relative error ${maxRelErr * 100}% exceeds 5%")
  }

  // ═══════════════════════════════════════════════════════════════════
  // 辅助函数 — FP14 decimal (匹配 calc/fp14_to_dec.py)
  // ═══════════════════════════════════════════════════════════════════

  /** FP14 编码: 位交错 sign1@31 sign0@30 exp1@27:22 exp0@21:16 frac1@15:8 frac0@7:0 */
  private def fp14Pack(sign0: Int, exp0: Int, frac0: Int, sign1: Int, exp1: Int, frac1: Int): BigInt = {
    (BigInt(sign1 & 1) << 31) | (BigInt(sign0 & 1) << 30) |
    (BigInt(exp1  & 0x3F) << 22) | (BigInt(exp0  & 0x3F) << 16) |
    (BigInt((frac1 | 0x80) & 0xFF) << 8)  |  BigInt((frac0 | 0x80) & 0xFF)
  }

  /** FP14 单 sub-lane → Double: value = (-1)^s × (frac/128) × 2^exp */
  private def fp14ToDouble(sign: Int, exp: Int, frac: Int): Double = {
    val s = if (sign != 0) -1.0 else 1.0
    s * (frac.toDouble / 128.0) * Math.pow(2.0, exp.toDouble)
  }

  // ═══════════════════════════════════════════════════════════════════
  // 辅助函数 — FP4 / INT4 decimal (匹配 calc/fp4_to_dec.py, calc/int4_to_dec.py)
  // ═══════════════════════════════════════════════════════════════════

  /** FP4 (E2M1) → Double: NVFP4 LUT 解码 */
  private def fp4ToDouble(v: Int): Double = {
    val sign = if ((v & 8) != 0) -1.0 else 1.0
    val e = (v >> 1) & 3
    val m = v & 1
    val mantissa = if (e == 0) m * 0.5 else (1.0 + m * 0.5) * (1 << (e - 1))
    sign * mantissa
  }

  /** FP4 LUT 解包 → Q3.1 magnitude (匹配硬件 fp4Unpack) */
  private def fp4Mag(v: Int): Int = {
    val e = (v >> 1) & 3
    val m = v & 1
    e match {
      case 0 => m              // 0 或 1
      case 1 => 2 + m          // 2 或 3
      case 2 => 4 + m * 2      // 4 或 6
      case _ => 8 + m * 4      // 8 或 12
    }
  }

  /** INT4 (4-bit 2's comp) → Double (用于 calc 参考) */
  private def int4ToDouble(v: Int): Double = {
    if ((v & 8) != 0) (v - 16).toDouble else v.toDouble
  }

  // ═══════════════════════════════════════════════════════════════════
  // 测试 5: 流式随机 scoreboard (FP14) — decimal 参考模型
  // ═══════════════════════════════════════════════════════════════════

  it should "match scoreboard across random multi-cycle accumulation (FP14)" in {
    val rng = new Random(123)
    val NUM = 1000

    runDPUnit { dut =>
      initDUT(dut)

      dut.io.s0_mode_fp14.poke(true.B)
      dut.io.s0_mode_tf32.poke(false.B)
      for (p <- 0 until N_GROUPS) {
        dut.io.s0_u4_scale_a(p).poke(0.S(9.W))
        dut.io.s0_u4_scale_b(p).poke(0.S(9.W))
      }

      val accRef = Array.fill(4)(0.0)
      val SB_VAL = Array.fill(NUM + LATENCY)(0.0)
      val IN_CLEAR = Array.fill(NUM)(false)
      // u8 scale is consumed at the s4 exponent stage: scale must be driven 4 cycles
      // after its s0 data (same contract as MatExec's ShiftRegister(scale, 4)).
      val scaleAHistory = Array.fill(NUM)(0)
      val scaleBHistory = Array.fill(NUM)(0)
      var maxRelErr = 0.0
      var maxRelHwVal = 0.0
      var maxRelRefVal = 0.0

      for (cycle <- 0 until NUM) {
        val doClear = rng.nextInt(10) == 0
        val idx     = cycle % 4
        IN_CLEAR(cycle) = doClear
        dut.io.s0_acc_clear.poke(doClear.B)
        dut.io.s0_acc_idx.poke(idx.U)
        dut.io.s0_valid.poke(true.B)

        // u8 scale: random per-cycle scale, consumed 4 cycles later at s4.
        val scaleA = rng.nextInt(32) - 16
        val scaleB = rng.nextInt(32) - 16
        scaleAHistory(cycle) = scaleA
        scaleBHistory(cycle) = scaleB
        val scaleSum = scaleA + scaleB
        if (cycle >= 4) {
          dut.io.s4_u8_scale_a.poke(scaleAHistory(cycle - 4).S(9.W))
          dut.io.s4_u8_scale_b.poke(scaleBHistory(cycle - 4).S(9.W))
        } else {
          dut.io.s4_u8_scale_a.poke(0.S(9.W))
          dut.io.s4_u8_scale_b.poke(0.S(9.W))
        }

        var dotSum = 0.0
        for (p <- 0 until N_GROUPS) {
          for (c <- 0 until 2) {
            val expA0  = rng.nextInt(21) - 10     // [-10, 10]  限制范围保证多数 lane 参与累加
            val expB0  = rng.nextInt(21) - 10
            val fracA0 = rng.nextInt(128) + 128    // [128, 255] 规格化 bit7=1
            val fracB0 = rng.nextInt(128) + 128
            val signA0 = rng.nextInt(2)
            val signB0 = rng.nextInt(2)
            val expA1  = rng.nextInt(21) - 10
            val expB1  = rng.nextInt(21) - 10
            val fracA1 = rng.nextInt(128) + 128
            val fracB1 = rng.nextInt(128) + 128
            val signA1 = rng.nextInt(2)
            val signB1 = rng.nextInt(2)

            dut.io.s0_a(p * 2 + c).poke(fp14Pack(signA0, expA0, fracA0, signA1, expA1, fracA1).U)
            dut.io.s0_b(p * 2 + c).poke(fp14Pack(signB0, expB0, fracB0, signB1, expB1, fracB1).U)

            // FP14 decimal: each Control = (a0×b0) + (a1×b1)
            val a0 = fp14ToDouble(signA0, expA0, fracA0)
            val a1 = fp14ToDouble(signA1, expA1, fracA1)
            val b0 = fp14ToDouble(signB0, expB0, fracB0)
            val b1 = fp14ToDouble(signB1, expB1, fracB1)
            dotSum += a0 * b0 + a1 * b1
          }
        }

        // s6 u8 scale: dotSum × 2^(scaleSum)
        dotSum *= Math.pow(2.0, scaleSum.toDouble)

        accRef(idx) = if (doClear) dotSum else accRef(idx) + dotSum
        SB_VAL(cycle + LATENCY - 1) = accRef(idx)

        step(dut)

        if (cycle >= LATENCY - 1) {
          val hwExp  = dut.io.s7_exp.peekValue().asBigInt
          val hwFrac = dut.io.s7_frac.peekValue().asBigInt
          val hwVal = hwToDouble(hwExp, hwFrac)
          val refVal = SB_VAL(cycle)
          val denom = Math.max(Math.abs(refVal), 1e-10)
          val relErr = Math.abs(hwVal - refVal) / denom
          if (relErr > maxRelErr) {
            maxRelErr = relErr
            maxRelHwVal = hwVal
            maxRelRefVal = refVal
          }

          // if (!approxEq(hwVal, refVal)) {
          //   val inCycle = cycle - LATENCY + 1
          //   println(s"\n=== MISMATCH output_cycle=$cycle input_cycle=$inCycle ===")
          //   println(s"  HW:  exp=$hwExp  frac=$hwFrac  → value=$hwVal")
          //   println(s"  REF: value=$refVal")
          //   println(s"  clear=${IN_CLEAR(inCycle)}")
          // }
        }
      }

      dut.io.s0_valid.poke(false.B)
      step(dut, LATENCY)
      println(s"  max relative error: ${maxRelErr * 100}%")
      println(s"    HW:  $maxRelHwVal")
      println(s"    REF: $maxRelRefVal")
      assert(maxRelErr < 0.05, s"max relative error ${maxRelErr * 100}% exceeds 5%")
    }
  }

  // ═══════════════════════════════════════════════════════════════════
  // 测试 6: 流式随机 scoreboard (FP4) — decimal 参考模型
  // ═══════════════════════════════════════════════════════════════════

  it should "match scoreboard across random multi-cycle accumulation (FP4)" in {
    runDPUnit(dut => runFp4Scoreboard(dut, new Random(456), NUM = 1000))
  }

  /** FP4 流式随机 scoreboard 主体 */
  private def runFp4Scoreboard(dut: DPUnit, rng: Random, NUM: Int): Unit = {
    initDUT(dut)

    dut.io.s0_mode_4bit.poke(true.B)
    dut.io.s0_mode_a_is_fp4.poke(true.B)
    dut.io.s0_mode_b_is_fp4.poke(true.B)
    dut.io.s0_mode_tf32.poke(false.B)

    val accRef = Array.fill(4)(0.0)
    val SB_VAL = Array.fill(NUM + LATENCY)(0.0)
    val IN_CLEAR = Array.fill(NUM)(false)
    var maxRelErr = 0.0
    var maxRelHwVal = 0.0
    var maxRelRefVal = 0.0

    for (cycle <- 0 until NUM) {
      val doClear = rng.nextInt(10) == 0
      val idx     = cycle % 4
      IN_CLEAR(cycle) = doClear
      dut.io.s0_acc_clear.poke(doClear.B)
      dut.io.s0_acc_idx.poke(idx.U)
      dut.io.s0_valid.poke(true.B)

      var dotSum = 0.0
      for (p <- 0 until N_GROUPS) {
        val aLanes = Array.fill(8)(rng.nextInt(16))
        val bLanes = Array.fill(8)(rng.nextInt(16))

        var aPacked = BigInt(0)
        var bPacked = BigInt(0)
        for (i <- 0 until 8) {
          aPacked |= (BigInt(aLanes(i) & 0xF) << (i * 4))
          bPacked |= (BigInt(bLanes(i) & 0xF) << (i * 4))
        }
        dut.io.s0_a(p * 2 + 0).poke(aPacked.U)
        dut.io.s0_b(p * 2 + 0).poke(bPacked.U)
        dut.io.s0_a(p * 2 + 1).poke(0.U)
        dut.io.s0_b(p * 2 + 1).poke(0.U)

        val scaleExp   = rng.nextInt(17) - 8      // [-8, 8]  限制范围保证跨周期累加
        dut.io.s0_u4_scale_a(p).poke(scaleExp.S(9.W))
        dut.io.s0_u4_scale_b(p).poke(0.S(9.W))

        // FP4: true decimal dot product = Σ fp4_dec×fp4_dec × 2^scaleExp
        var pairDot = 0.0
        for (i <- 0 until 8) {
          pairDot += fp4ToDouble(aLanes(i)) * fp4ToDouble(bLanes(i))
        }
        dotSum += pairDot * Math.pow(2.0, scaleExp.toDouble)
      }

      accRef(idx) = if (doClear) dotSum else accRef(idx) + dotSum
      SB_VAL(cycle + LATENCY - 1) = accRef(idx)

      step(dut)

      if (cycle >= LATENCY - 1) {
        val hwExp  = dut.io.s7_exp.peekValue().asBigInt
        val hwFrac = dut.io.s7_frac.peekValue().asBigInt
        val hwVal = hwToDouble(hwExp, hwFrac)
        val refVal = SB_VAL(cycle)
        val denom = Math.max(Math.abs(refVal), 1e-10)
        val relErr = Math.abs(hwVal - refVal) / denom
        if (relErr > maxRelErr) {
          maxRelErr = relErr
          maxRelHwVal = hwVal
          maxRelRefVal = refVal
        }

        // if (!approxEq(hwVal, refVal)) {
        //   val inCycle = cycle - LATENCY + 1
        //   println(s"\n=== MISMATCH output_cycle=$cycle input_cycle=$inCycle ===")
        //   println(s"  HW:  exp=$hwExp  frac=$hwFrac  → value=$hwVal")
        //   println(s"  REF: value=$refVal")
        //   println(s"  clear=${IN_CLEAR(inCycle)}")
        // }
      }
    }

    dut.io.s0_valid.poke(false.B)
    step(dut, LATENCY)
    println(s"  max relative error: ${maxRelErr * 100}%")
    println(s"    HW:  $maxRelHwVal")
    println(s"    REF: $maxRelRefVal")
    assert(maxRelErr < 0.05, s"max relative error ${maxRelErr * 100}% exceeds 5%")
  }

  // ═══════════════════════════════════════════════════════════════════
  // 测试 7: 流式随机 scoreboard (INT4) — decimal 参考模型
  // ═══════════════════════════════════════════════════════════════════

  it should "match scoreboard across random multi-cycle accumulation (INT4)" in {
    val rng = new Random(789)
    val NUM = 1000

    runDPUnit { dut =>
      initDUT(dut)

      dut.io.s0_mode_4bit.poke(true.B)
      dut.io.s0_mode_a_is_s4.poke(true.B)
      dut.io.s0_mode_b_is_s4.poke(true.B)
      dut.io.s0_mode_tf32.poke(false.B)

      val accRef = Array.fill(4)(0.0)
      val SB_VAL = Array.fill(NUM + LATENCY)(0.0)
      val IN_CLEAR = Array.fill(NUM)(false)
      var maxRelErr = 0.0
      var maxRelHwVal = 0.0
      var maxRelRefVal = 0.0

      for (cycle <- 0 until NUM) {
        val doClear = rng.nextInt(10) == 0
        val idx     = cycle % 4
        IN_CLEAR(cycle) = doClear
        dut.io.s0_acc_clear.poke(doClear.B)
        dut.io.s0_acc_idx.poke(idx.U)
        dut.io.s0_valid.poke(true.B)

        var dotSum = 0.0
        for (p <- 0 until N_GROUPS) {
          val aLanes = Array.fill(8)(rng.nextInt(16))
          val bLanes = Array.fill(8)(rng.nextInt(16))

          var aPacked = BigInt(0)
          var bPacked = BigInt(0)
          for (i <- 0 until 8) {
            aPacked |= (BigInt(aLanes(i) & 0xF) << (i * 4))
            bPacked |= (BigInt(bLanes(i) & 0xF) << (i * 4))
          }
          dut.io.s0_a(p * 2 + 0).poke(aPacked.U)
          dut.io.s0_b(p * 2 + 0).poke(bPacked.U)
          dut.io.s0_a(p * 2 + 1).poke(0.U)
          dut.io.s0_b(p * 2 + 1).poke(0.U)

          val scaleExp   = rng.nextInt(17) - 8      // [-8, 8]  限制范围保证跨周期累加
          dut.io.s0_u4_scale_a(p).poke(scaleExp.S(9.W))
          dut.io.s0_u4_scale_b(p).poke(0.S(9.W))

          // INT4: 有符号整数乘积 × 2^scaleExp
          var pairDot = 0.0
          for (i <- 0 until 8) {
            pairDot += int4ToDouble(aLanes(i)) * int4ToDouble(bLanes(i))
          }
          dotSum += pairDot * Math.pow(2.0, scaleExp.toDouble)
        }

        accRef(idx) = if (doClear) dotSum else accRef(idx) + dotSum
        SB_VAL(cycle + LATENCY - 1) = accRef(idx)

        step(dut)

        if (cycle >= LATENCY - 1) {
          val hwExp  = dut.io.s7_exp.peekValue().asBigInt
          val hwFrac = dut.io.s7_frac.peekValue().asBigInt
          val hwVal = hwToDouble(hwExp, hwFrac)
          val refVal = SB_VAL(cycle)
          val denom = Math.max(Math.abs(refVal), 1e-10)
          val relErr = Math.abs(hwVal - refVal) / denom
          if (relErr > maxRelErr) {
            maxRelErr = relErr
            maxRelHwVal = hwVal
            maxRelRefVal = refVal
          }

          // if (!approxEq(hwVal, refVal)) {
          //   val inCycle = cycle - LATENCY + 1
          //   println(s"\n=== MISMATCH output_cycle=$cycle input_cycle=$inCycle ===")
          //   println(s"  HW:  exp=$hwExp  frac=$hwFrac  → value=$hwVal")
          //   println(s"  REF: value=$refVal")
          //   println(s"  clear=${IN_CLEAR(inCycle)}")
          // }
        }
      }

      dut.io.s0_valid.poke(false.B)
      step(dut, LATENCY)
      println(s"  max relative error: ${maxRelErr * 100}%")
      println(s"    HW:  $maxRelHwVal")
      println(s"    REF: $maxRelRefVal")
      assert(maxRelErr < 0.05, s"max relative error ${maxRelErr * 100}% exceeds 5%")
    }
  }

  // ═══════════════════════════════════════════════════════════════════
  // 边缘值测试 — TF32
  // ═══════════════════════════════════════════════════════════════════

  it should "handle TF32 edge cases (max lane, mixed signs)" in {
    runDPUnit { dut =>
      initDUT(dut)
      dut.io.s0_mode_tf32.poke(true.B); dut.io.s0_valid.poke(true.B)

      // Case 1: 单 lane 最大值 frac=2047, 其余零 → clear=1
      dut.io.s0_acc_clear.poke(true.B); dut.io.s0_acc_idx.poke(0.U)
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        val i = p * 2 + c
        if (i == 0) {
          dut.io.s0_a(p * 2 + c).poke(tf32Pack(0, 0, 2047).U)
          dut.io.s0_b(p * 2 + c).poke(tf32Pack(0, 0, 1).U)
        } else { dut.io.s0_a(p * 2 + c).poke(0.U); dut.io.s0_b(p * 2 + c).poke(0.U) }
      }
      step(dut, LATENCY)
      val hw1 = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      val ref1 = tf32Double(0, 0, 2047) * tf32Double(0, 0, 1)
      val err1 = Math.abs(hw1 - ref1) / Math.max(Math.abs(ref1), 1e-10)
      assert(err1 < 1e-3, s"TF32 single-lane max: HW=$hw1 REF=$ref1 err=${err1*100}%")

      // Case 2: 16 lane 各 (1,1,1) → 16*(1/1024)^2 ≈ 1.5259e-5
      dut.io.s0_acc_clear.poke(true.B); dut.io.s0_acc_idx.poke(1.U)
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        dut.io.s0_a(p * 2 + c).poke(tf32Pack(0, 0, 1).U); dut.io.s0_b(p * 2 + c).poke(tf32Pack(0, 0, 1).U)
      }
      step(dut, LATENCY)
      val hw2 = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      val ref2 = 16.0 * tf32Double(0, 0, 1) * tf32Double(0, 0, 1)
      val err2 = Math.abs(hw2 - ref2) / Math.max(Math.abs(ref2), 1e-10)
      assert(err2 < 1e-3, s"TF32 16-lane unity: HW=$hw2 REF=$ref2 err=${err2*100}%")

      // Case 3: 16 lane 正负交替 → treeSum=0
      dut.io.s0_acc_clear.poke(true.B); dut.io.s0_acc_idx.poke(2.U)
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        val neg = (p * 2 + c) >= N_LANES / 2
        dut.io.s0_a(p * 2 + c).poke(tf32Pack(if (neg) 1 else 0, 0, 1).U)
        dut.io.s0_b(p * 2 + c).poke(tf32Pack(0, 0, 1).U)
      }
      step(dut, LATENCY)
      val hw3 = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      assert(Math.abs(hw3) < 1e-10, s"TF32 alt-signs should be 0, got $hw3")

      dut.io.s0_valid.poke(false.B); step(dut, LATENCY)
    }
  }

  // ═══════════════════════════════════════════════════════════════════
  // 边缘值测试 — FP14
  // ═══════════════════════════════════════════════════════════════════

  it should "handle FP14 edge cases (extreme exp/frac, sign mix)" in {
    runDPUnit { dut =>
      initDUT(dut)
      dut.io.s0_mode_fp14.poke(true.B); dut.io.s0_mode_tf32.poke(false.B)
      dut.io.s0_valid.poke(true.B)

      // Case 1: 全部 lane max frac=255 exp=15, b=1.0, u8 scale=3+5=8
      dut.io.s0_acc_clear.poke(true.B); dut.io.s0_acc_idx.poke(0.U)
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        dut.io.s0_a(p * 2 + c).poke(fp14Pack(0, 15, 255, 0, 15, 255).U)
        dut.io.s0_b(p * 2 + c).poke(fp14Pack(0, 0, 128, 0, 0, 128).U)
      }
      for (p <- 0 until N_GROUPS) { dut.io.s0_u4_scale_a(p).poke(0.S(9.W)); dut.io.s0_u4_scale_b(p).poke(0.S(9.W)) }
      dut.io.s4_u8_scale_a.poke(3.S(9.W)); dut.io.s4_u8_scale_b.poke(5.S(9.W))
      step(dut, LATENCY)
      val hw1 = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      val perLane = 2.0 * fp14ToDouble(0, 15, 255) * fp14ToDouble(0, 0, 128)
      val ref1Raw = 16.0 * perLane
      val ref1 = ref1Raw * 256.0   // 2^8
      val err1 = Math.abs(hw1 - ref1) / Math.max(Math.abs(ref1), 1e-10)
      assert(err1 < 0.01, s"FP14 all-max: HW=$hw1 REF=$ref1 err=${err1*100}%")

      // Case 2: 正负各半 exp=0 frac=128, 和=0, u8 scale 非零不影响
      dut.io.s0_acc_clear.poke(true.B); dut.io.s0_acc_idx.poke(1.U)
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        val neg = (p * 2 + c) >= N_LANES / 2
        val s = if (neg) 1 else 0
        dut.io.s0_a(p * 2 + c).poke(fp14Pack(s, 0, 128, s, 0, 128).U)
        dut.io.s0_b(p * 2 + c).poke(fp14Pack(0, 0, 128, 0, 0, 128).U)
      }
      dut.io.s4_u8_scale_a.poke(10.S(9.W)); dut.io.s4_u8_scale_b.poke((-3).S(9.W))
      step(dut, LATENCY)
      val hw2 = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      assert(Math.abs(hw2) < 1e-6, s"FP14 half-half: expected 0, got $hw2")

      dut.io.s0_valid.poke(false.B); step(dut, LATENCY)
    }
  }

  // ═══════════════════════════════════════════════════════════════════
  // 边缘值测试 — FP4
  // ═══════════════════════════════════════════════════════════════════

  it should "handle FP4 edge cases (max normal, zero, sign mix)" in {
    runDPUnit { dut =>
      initDUT(dut)
      dut.io.s0_mode_4bit.poke(true.B)
      dut.io.s0_mode_a_is_fp4.poke(true.B); dut.io.s0_mode_b_is_fp4.poke(true.B)
      dut.io.s0_mode_tf32.poke(false.B)
      dut.io.s0_valid.poke(true.B)
      val max4 = 0x7  // 6.0 (sign=0,E=3,M=1)
      val neg4 = 0xF  // -6.0 (sign=1,E=3,M=1)

      // Case 1: 全部=6.0, scale=1.0
      dut.io.s0_acc_clear.poke(true.B); dut.io.s0_acc_idx.poke(0.U)
      for (p <- 0 until N_GROUPS) {
        var ap = BigInt(0); var bp = BigInt(0)
        for (i <- 0 until 8) { ap |= (BigInt(max4) << (i*4)); bp |= (BigInt(max4) << (i*4)) }
        dut.io.s0_a(p * 2 + 0).poke(ap.U); dut.io.s0_b(p * 2 + 0).poke(bp.U)
        dut.io.s0_a(p * 2 + 1).poke(0.U); dut.io.s0_b(p * 2 + 1).poke(0.U)
        dut.io.s0_u4_scale_a(p).poke(0.S(9.W)); dut.io.s0_u4_scale_b(p).poke(0.S(9.W))
      }
      step(dut, LATENCY)
      val hw1 = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      val ref1 = 64.0 * 6.0 * 6.0
      assert(Math.abs(hw1 - ref1) / Math.max(ref1, 1e-10) < 0.01, s"FP4 all-6: HW=$hw1 REF=$ref1")

      // Case 2: 全部=0
      dut.io.s0_acc_clear.poke(true.B); dut.io.s0_acc_idx.poke(1.U)
      for (p <- 0 until N_GROUPS) {
        dut.io.s0_a(p * 2 + 0).poke(0.U); dut.io.s0_b(p * 2 + 0).poke(0.U)
        dut.io.s0_a(p * 2 + 1).poke(0.U); dut.io.s0_b(p * 2 + 1).poke(0.U)
        dut.io.s0_u4_scale_a(p).poke(0.S(9.W)); dut.io.s0_u4_scale_b(p).poke(0.S(9.W))
      }
      step(dut, LATENCY)
      val hw2 = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      assert(Math.abs(hw2) < 1e-10, s"FP4 all-zero: expected 0, got $hw2")

      // Case 3: 正负各半, 和=0
      dut.io.s0_acc_clear.poke(true.B); dut.io.s0_acc_idx.poke(2.U)
      for (p <- 0 until N_GROUPS) {
        var ap = BigInt(0); var bp = BigInt(0)
        for (i <- 0 until 8) { ap |= (BigInt(if (i < 4) max4 else neg4) << (i*4)); bp |= (BigInt(max4) << (i*4)) }
        dut.io.s0_a(p * 2 + 0).poke(ap.U); dut.io.s0_b(p * 2 + 0).poke(bp.U)
        dut.io.s0_a(p * 2 + 1).poke(0.U); dut.io.s0_b(p * 2 + 1).poke(0.U)
        dut.io.s0_u4_scale_a(p).poke(0.S(9.W)); dut.io.s0_u4_scale_b(p).poke(0.S(9.W))
      }
      step(dut, LATENCY)
      val hw3 = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      assert(Math.abs(hw3) < 1e-4, s"FP4 half-half: expected 0, got $hw3")

      dut.io.s0_valid.poke(false.B); step(dut, LATENCY)
    }
  }

  // ═══════════════════════════════════════════════════════════════════
  // 边缘值测试 — INT4
  // ═══════════════════════════════════════════════════════════════════

  it should "handle INT4 edge cases (max/min, sign mix)" in {
    runDPUnit { dut =>
      initDUT(dut)
      dut.io.s0_mode_4bit.poke(true.B)
      dut.io.s0_mode_a_is_s4.poke(true.B); dut.io.s0_mode_b_is_s4.poke(true.B)
      dut.io.s0_mode_tf32.poke(false.B)
      dut.io.s0_valid.poke(true.B)

      // Case 1: 全部=7, scale=1.0
      dut.io.s0_acc_clear.poke(true.B); dut.io.s0_acc_idx.poke(0.U)
      for (p <- 0 until N_GROUPS) {
        var ap = BigInt(0); var bp = BigInt(0)
        for (i <- 0 until 8) { ap |= (BigInt(7) << (i*4)); bp |= (BigInt(7) << (i*4)) }
        dut.io.s0_a(p * 2 + 0).poke(ap.U); dut.io.s0_b(p * 2 + 0).poke(bp.U)
        dut.io.s0_a(p * 2 + 1).poke(0.U); dut.io.s0_b(p * 2 + 1).poke(0.U)
        dut.io.s0_u4_scale_a(p).poke(0.S(9.W)); dut.io.s0_u4_scale_b(p).poke(0.S(9.W))
      }
      step(dut, LATENCY)
      val hw1 = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      val ref1 = 64.0 * 7.0 * 7.0
      assert(Math.abs(hw1 - ref1) / Math.max(ref1, 1e-10) < 0.01, s"INT4 all-7: HW=$hw1 REF=$ref1")

      // Case 2: 全部=-8
      dut.io.s0_acc_clear.poke(true.B); dut.io.s0_acc_idx.poke(1.U)
      for (p <- 0 until N_GROUPS) {
        var ap = BigInt(0); var bp = BigInt(0)
        for (i <- 0 until 8) { ap |= (BigInt(8) << (i*4)); bp |= (BigInt(8) << (i*4)) }
        dut.io.s0_a(p * 2 + 0).poke(ap.U); dut.io.s0_b(p * 2 + 0).poke(bp.U)
        dut.io.s0_a(p * 2 + 1).poke(0.U); dut.io.s0_b(p * 2 + 1).poke(0.U)
        dut.io.s0_u4_scale_a(p).poke(0.S(9.W)); dut.io.s0_u4_scale_b(p).poke(0.S(9.W))
      }
      step(dut, LATENCY)
      val hw2 = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      val ref2 = 64.0 * (-8.0) * (-8.0)
      assert(Math.abs(hw2 - ref2) / Math.max(ref2, 1e-10) < 0.01, s"INT4 all-minus-8: HW=$hw2 REF=$ref2")

      // Case 3: 4×7 + 4×(-8) × b=7 → -28 per pair ×8 = -224
      dut.io.s0_acc_clear.poke(true.B); dut.io.s0_acc_idx.poke(2.U)
      for (p <- 0 until N_GROUPS) {
        var ap = BigInt(0)
        for (i <- 0 until 8) { ap |= (BigInt(if (i < 4) 7 else 8) << (i*4)) }
        var bp = BigInt(0)
        for (i <- 0 until 8) { bp |= (BigInt(7) << (i*4)) }
        dut.io.s0_a(p * 2 + 0).poke(ap.U); dut.io.s0_b(p * 2 + 0).poke(bp.U)
        dut.io.s0_a(p * 2 + 1).poke(0.U); dut.io.s0_b(p * 2 + 1).poke(0.U)
        dut.io.s0_u4_scale_a(p).poke(0.S(9.W)); dut.io.s0_u4_scale_b(p).poke(0.S(9.W))
      }
      step(dut, LATENCY)
      val hw3 = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      val ref3 = 8.0 * (4.0 * 49.0 + 4.0 * (-56.0))
      assert(Math.abs(hw3 - ref3) / Math.max(Math.abs(ref3), 1e-10) < 0.01, s"INT4 half-half: HW=$hw3 REF=$ref3")

      dut.io.s0_valid.poke(false.B); step(dut, LATENCY)
    }
  }

  // ═══════════════════════════════════════════════════════════════════
  // 零尾数指数压制测试 — frac=0 时 exp 应被强制为最小值, 不影响全局 max
  // ═══════════════════════════════════════════════════════════════════

  it should "TF32: zero-frac lane with high exp does not shift non-zero lane" in {
    runDPUnit { dut =>
      initDUT(dut)
      dut.io.s0_mode_tf32.poke(true.B); dut.io.s0_valid.poke(true.B)
      dut.io.s0_acc_clear.poke(true.B); dut.io.s0_acc_idx.poke(0.U)

      // Lane 0: 正常数据 exp=0 frac=128 (≈0.125), b 同
      // Lane 1-15: a frac=128 exp=0, b frac=0 exp=+10 → 乘积=0 但 b 指数高
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        val i = p * 2 + c
        if (i == 0) {
          dut.io.s0_a(p * 2 + c).poke(tf32Pack(0, 0, 128).U)
          dut.io.s0_b(p * 2 + c).poke(tf32Pack(0, 0, 128).U)
        } else {
          dut.io.s0_a(p * 2 + c).poke(tf32Pack(0, 0, 128).U)
          dut.io.s0_b(p * 2 + c).poke(tf32Pack(0, 10, 0).U)  // b frac=0 → exp 应被压制到 -512
        }
      }

      step(dut, LATENCY)
      val hwVal = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      // ref: 仅 lane 0 有贡献 = (128/1024)^2 = 0.015625
      val refVal = tf32Double(0, 0, 128) * tf32Double(0, 0, 128)
      val denom = Math.max(Math.abs(refVal), 1e-10)
      val err = Math.abs(hwVal - refVal) / denom
      assert(err < 0.01, s"TF32 zero-frac: HW=$hwVal REF=$refVal err=${err*100}%")

      // 若未修复: 15 条零 lane 的 exp=10 拉高全局 max, lane 0 被 >>10, hwVal≈1.5e-5
      //   相对误差 ~99%
      dut.io.s0_valid.poke(false.B); step(dut, LATENCY)
    }
  }

  /** FP14 raw pack — 不含隐含位 (frac=0 可编码真零) */
  private def fp14PackRaw(s0: Int, e0: Int, f0: Int, s1: Int, e1: Int, f1: Int): BigInt =
    (BigInt(s1 & 1) << 31) | (BigInt(s0 & 1) << 30) |
    (BigInt(e1 & 0x3F) << 22) | (BigInt(e0 & 0x3F) << 16) |
    (BigInt(f1 & 0xFF) << 8)  |  BigInt(f0 & 0xFF)

  it should "FP14: zero-frac sub-lane with high exp does not shift normal sub-lane" in {
    runDPUnit { dut =>
      initDUT(dut)
      dut.io.s0_mode_fp14.poke(true.B); dut.io.s0_mode_tf32.poke(false.B)
      dut.io.s0_valid.poke(true.B); dut.io.s0_acc_clear.poke(true.B); dut.io.s0_acc_idx.poke(0.U)

      // 16 个 Control:
      //   sub-lane 0: a frac=0 exp=+10, b frac=128 exp=0 → 乘积=0 但 exp_sum=10 (应压制)
      //   sub-lane 1: a frac=128 exp=0, b frac=128 exp=0 → 乘积=1.0 exp=0
      // 若未修复: 每 Control 的 per-lane max = 10, lane1 被 >>10
      // 修复后: per-lane max = 0, lane1 不受影响 → 总计≈16.0
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        dut.io.s0_a(p * 2 + c).poke(fp14PackRaw(0, 10, 0,  0, 0, 128).U)
        dut.io.s0_b(p * 2 + c).poke(fp14PackRaw(0,  0, 128, 0, 0, 128).U)
      }
      for (p <- 0 until N_GROUPS) { dut.io.s0_u4_scale_a(p).poke(0.S(9.W)); dut.io.s0_u4_scale_b(p).poke(0.S(9.W)) }

      // u8 scale: 4 + (-1) = 3, ref 需 × 2^(-3)
      dut.io.s4_u8_scale_a.poke(4.S(9.W)); dut.io.s4_u8_scale_b.poke((-1).S(9.W))

      step(dut, LATENCY)
      val hwVal = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      // ref: 16 Controls × 1 有效 sub-lane = 16 × 1.0 × 2^3 = 128.0
      val refVal = 16.0 * fp14ToDouble(0, 0, 128) * fp14ToDouble(0, 0, 128) * 8.0

      val denom = Math.max(Math.abs(refVal), 1e-10)
      val err = Math.abs(hwVal - refVal) / denom
      assert(err < 0.02, s"FP14 zero-frac: HW=$hwVal REF=$refVal err=${err*100}%")
      dut.io.s0_valid.poke(false.B); step(dut, LATENCY)
    }
  }

  // ═══════════════════════════════════════════════════════════════════
  // FP14 u8 scale 测试
  // ═══════════════════════════════════════════════════════════════════

  it should "FP14 u8 scale: multi-cycle accumulation with varying scale, no clear" in {
    runDPUnit { dut =>
      initDUT(dut)
      dut.io.s0_mode_fp14.poke(true.B); dut.io.s0_mode_tf32.poke(false.B)
      dut.io.s0_valid.poke(true.B); dut.io.s0_acc_clear.poke(false.B)
      dut.io.s0_acc_idx.poke(0.U)
      for (p <- 0 until N_GROUPS) {
        dut.io.s0_u4_scale_a(p).poke(0.S(9.W)); dut.io.s0_u4_scale_b(p).poke(0.S(9.W))
      }

      // 3 拍不同 scale: 2, -3, 5。s4 scale 在对应 s0 数据进入流水线 4 拍后输入。
      val scales = Array(2, -3, 5)
      var accRef = 0.0

      for (cycle <- 0 until 7) {
        if (cycle < 3) {
          // poke s0 数据
          var dotSum = 0.0
          for (p <- 0 until N_GROUPS; c <- 0 until 2) {
            dut.io.s0_a(p * 2 + c).poke(fp14Pack(0, 0, 128, 0, 0, 128).U)
            dut.io.s0_b(p * 2 + c).poke(fp14Pack(0, 0, 128, 0, 0, 128).U)
            dotSum += 2.0
          }
          dotSum *= Math.pow(2.0, scales(cycle).toDouble)
          accRef += dotSum
        } else {
          dut.io.s0_valid.poke(false.B)
        }
        if (cycle >= 4) {
          dut.io.s4_u8_scale_a.poke(scales(cycle - 4).S(9.W))
          dut.io.s4_u8_scale_b.poke(0.S(9.W))
        } else {
          dut.io.s4_u8_scale_a.poke(0.S(9.W)); dut.io.s4_u8_scale_b.poke(0.S(9.W))
        }
        step(dut)
      }

      // 排空
      for (i <- 0 until LATENCY) {
        dut.io.s4_u8_scale_a.poke(0.S(9.W)); dut.io.s4_u8_scale_b.poke(0.S(9.W))
        step(dut)
      }

      val hw = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      val err = Math.abs(hw - accRef) / Math.max(Math.abs(accRef), 1e-10)
      assert(err < 0.10, s"FP14 varying scale: HW=$hw REF=$accRef err=${err*100}%")
    }
  }

  it should "FP14 u8 scale: extreme scale_sum ±30" in {
    runDPUnit { dut =>
      initDUT(dut)
      dut.io.s0_mode_fp14.poke(true.B); dut.io.s0_mode_tf32.poke(false.B)
      dut.io.s0_valid.poke(true.B); dut.io.s0_acc_clear.poke(true.B)
      dut.io.s0_acc_idx.poke(0.U)
      for (p <- 0 until N_GROUPS) {
        dut.io.s0_u4_scale_a(p).poke(0.S(9.W)); dut.io.s0_u4_scale_b(p).poke(0.S(9.W))
      }
      // u8 scale input 初始化为 0, step 时值保持直到被覆盖 (单次 poke 适用于 step(LATENCY))
      dut.io.s4_u8_scale_a.poke(0.S(9.W)); dut.io.s4_u8_scale_b.poke(0.S(9.W))

      // scale_sum = +30: ref = 32.0 × 2^30
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        dut.io.s0_a(p * 2 + c).poke(fp14Pack(0, 0, 128, 0, 0, 128).U)
        dut.io.s0_b(p * 2 + c).poke(fp14Pack(0, 0, 128, 0, 0, 128).U)
      }
      dut.io.s4_u8_scale_a.poke(15.S(9.W)); dut.io.s4_u8_scale_b.poke(15.S(9.W))
      step(dut, LATENCY)
      val hwHi = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      val refHi = 32.0 * Math.pow(2.0, 30)
      val errHi = Math.abs(hwHi - refHi) / Math.max(Math.abs(refHi), 1e-10)
      assert(errHi < 0.02, s"FP14 scale=+30: HW=$hwHi REF=$refHi err=${errHi*100}%")

      // scale_sum = -30: ref = 32.0 × 2^(-30)
      dut.io.s0_acc_clear.poke(true.B)
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        dut.io.s0_a(p * 2 + c).poke(fp14Pack(0, 0, 128, 0, 0, 128).U)
        dut.io.s0_b(p * 2 + c).poke(fp14Pack(0, 0, 128, 0, 0, 128).U)
      }
      dut.io.s4_u8_scale_a.poke((-15).S(9.W)); dut.io.s4_u8_scale_b.poke((-15).S(9.W))
      step(dut, LATENCY)
      val hwLo = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      val refLo = 32.0 * Math.pow(2.0, -30)
      val errLo = Math.abs(hwLo - refLo) / Math.max(Math.abs(refLo), 1e-10)
      assert(errLo < 0.02, s"FP14 scale=-30: HW=$hwLo REF=$refLo err=${errLo*100}%")

      dut.io.s0_valid.poke(false.B); step(dut, LATENCY)
    }
  }

  it should "FP14 u8 scale: zero accumulator with non-zero scale" in {
    runDPUnit { dut =>
      initDUT(dut)
      dut.io.s0_mode_fp14.poke(true.B); dut.io.s0_mode_tf32.poke(false.B)
      dut.io.s0_valid.poke(true.B); dut.io.s0_acc_clear.poke(true.B)
      dut.io.s0_acc_idx.poke(0.U)
      for (p <- 0 until N_GROUPS) {
        dut.io.s0_u4_scale_a(p).poke(0.S(9.W)); dut.io.s0_u4_scale_b(p).poke(0.S(9.W))
      }

      // Cycle 0 (clear=1): 正负各半 → 累加器 = 0, scale=0
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        val neg = (p * 2 + c) >= N_LANES / 2
        val s = if (neg) 1 else 0
        dut.io.s0_a(p * 2 + c).poke(fp14Pack(s, 0, 128, s, 0, 128).U)
        dut.io.s0_b(p * 2 + c).poke(fp14Pack(0, 0, 128, 0, 0, 128).U)
      }
      dut.io.s4_u8_scale_a.poke(0.S(9.W)); dut.io.s4_u8_scale_b.poke(0.S(9.W))
      step(dut, LATENCY)
      val hwZero = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      assert(Math.abs(hwZero) < 1e-6, s"FP14 zero-acc: expected 0, got $hwZero")

      // Cycle 1 (clear=0): 小数据 a=b=1.0, u8 scale=+10
      //   累加器内为 0, cin_exp=-512 (zero压制), tree_exp=0+10
      //   cin=0 → tree 主导 → 结果 = 32.0 × 2^10
      dut.io.s0_acc_clear.poke(false.B)
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        dut.io.s0_a(p * 2 + c).poke(fp14Pack(0, 0, 128, 0, 0, 128).U)
        dut.io.s0_b(p * 2 + c).poke(fp14Pack(0, 0, 128, 0, 0, 128).U)
      }
      dut.io.s4_u8_scale_a.poke(10.S(9.W)); dut.io.s4_u8_scale_b.poke(0.S(9.W))
      step(dut, LATENCY)
      val hw = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      val ref = 32.0 * Math.pow(2.0, 10)
      val err = Math.abs(hw - ref) / Math.max(Math.abs(ref), 1e-10)
      assert(err < 0.02, s"FP14 zero-acc+scale: HW=$hw REF=$ref err=${err*100}%")

      dut.io.s0_valid.poke(false.B); step(dut, LATENCY)
    }
  }

  // ═══════════════════════════════════════════════════════════════════
  // 累加器零值对齐保护测试
  // ═══════════════════════════════════════════════════════════════════

  it should "acc cin=0: zero accumulator does not shift small tree with negative exp" in {
    runDPUnit { dut =>
      initDUT(dut)
      dut.io.s0_mode_tf32.poke(true.B); dut.io.s0_valid.poke(true.B)

      // Cycle 0 (clear=1): 8正+8负抵消 → acc_reg[0]=(0,0)
      dut.io.s0_acc_clear.poke(true.B); dut.io.s0_acc_idx.poke(0.U)
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        val neg = (p * 2 + c) >= N_LANES / 2
        val s = if (neg) 1 else 0
        dut.io.s0_a(p * 2 + c).poke(tf32Pack(s, 0, 1).U)
        dut.io.s0_b(p * 2 + c).poke(tf32Pack(0, 0, 1).U)
      }
      step(dut, LATENCY)

      // Cycle 1 (clear=0): 1 路小值 (exp=-10), 15 路零 → tree 很小, tree_exp_adjusted≈-13
      // 若未修复: cin_exp=0 > tree_exp → tree >> 13 → ≈0
      // 修复后: acc_frac=0 → cin_exp 强制=tree_exp → diff=0 → tree 保留
      dut.io.s0_acc_clear.poke(false.B)
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        val i = p * 2 + c
        if (i == 0) {
          dut.io.s0_a(p * 2 + c).poke(tf32Pack(0, -10, 1).U)
          dut.io.s0_b(p * 2 + c).poke(tf32Pack(0, -10, 1).U)
        } else {
          dut.io.s0_a(p * 2 + c).poke(tf32Pack(0, 0, 0).U)
          dut.io.s0_b(p * 2 + c).poke(tf32Pack(0, 0, 0).U)
        }
      }
      step(dut, LATENCY)

      val hwVal = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      val refVal = tf32Double(0, -10, 1) * tf32Double(0, -10, 1)
      val denom = Math.max(Math.abs(refVal), 1e-30)
      val err = Math.abs(hwVal - refVal) / denom
      assert(err < 0.1, s"cin=0 shift: HW=$hwVal REF=$refVal err=${err*100}%")

      dut.io.s0_valid.poke(false.B); step(dut, LATENCY)
    }
  }

  it should "acc tree=0: cancelling tree with high exp does not shift non-zero cin" in {
    runDPUnit { dut =>
      initDUT(dut)
      dut.io.s0_mode_tf32.poke(true.B); dut.io.s0_valid.poke(true.B)

      // Cycle 0 (clear=1): 16 路小正数 → 累积非零值到 acc_reg[0]
      dut.io.s0_acc_clear.poke(true.B); dut.io.s0_acc_idx.poke(0.U)
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        dut.io.s0_a(p * 2 + c).poke(tf32Pack(0, -5, 128).U)
        dut.io.s0_b(p * 2 + c).poke(tf32Pack(0, -5, 128).U)
      }
      step(dut, LATENCY)
      val accVal = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)

      // Cycle 1 (clear=0): 仅 2 路 (1正+1负) 高指数, 其余 14 路全零 → tree_sum=0, tree_exp=10
      // 若未修复: tree_exp_adjusted=17 >> acc_exp≈-13 → combined_max=17 → cin >> 30 → ≈0
      // 修复后: tree=0 → cin 不移位 → sum = cin (≈ accVal)
      dut.io.s0_acc_clear.poke(false.B)
      for (p <- 0 until N_GROUPS; c <- 0 until 2) {
        val i = p * 2 + c
        if (i == 0) {
          dut.io.s0_a(p * 2 + c).poke(tf32Pack(0, 5, 128).U)  // 正
          dut.io.s0_b(p * 2 + c).poke(tf32Pack(0, 5, 128).U)
        } else if (i == 1) {
          dut.io.s0_a(p * 2 + c).poke(tf32Pack(1, 5, 128).U)  // 负
          dut.io.s0_b(p * 2 + c).poke(tf32Pack(0, 5, 128).U)
        } else {
          dut.io.s0_a(p * 2 + c).poke(tf32Pack(0, 0, 0).U)    // 零 (frac=0)
          dut.io.s0_b(p * 2 + c).poke(tf32Pack(0, 0, 0).U)
        }
      }
      step(dut, LATENCY)

      val hwVal = hwToDouble(dut.io.s7_exp.peekValue().asBigInt, dut.io.s7_frac.peekValue().asBigInt)
      val refVal = accVal                        // tree=0, 累加器值不变
      val denom = Math.max(Math.abs(refVal), 1e-30)
      val err = Math.abs(hwVal - refVal) / denom
      assert(err < 0.01, s"tree=0 shift: HW=$hwVal REF=$refVal err=${err*100}%")

      dut.io.s0_valid.poke(false.B); step(dut, LATENCY)
    }
  }
}
