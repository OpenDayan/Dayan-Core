package rvtng.fpmath.DPArray

import chisel3._
import chisel3.experimental.hierarchy.{instantiable, public}
import chisel3.util._
import rvtng.utils.U4MulBase

object DPUnitOperand {
  val N_LANES = 16
  private val N_U4 = N_LANES / 2
  val N_MUL = 9

  private val u12Map = Seq(
    (2, 2), (2, 1), (1, 2), (2, 0), (1, 1),
    (0, 2), (1, 0), (0, 1), (0, 0))

  private def fp4Magnitude(value: UInt): UInt =
    MuxLookup(value(2, 1), 0.U(4.W))(Seq(
      0.U -> Cat(0.U(3.W), value(0)),
      1.U -> Cat(0.U(2.W), 1.U(1.W), value(0)),
      2.U -> Cat(0.U(1.W), 1.U(1.W), value(0), 0.U(1.W)),
      3.U -> Cat(1.U(1.W), value(0), 0.U(2.W))))

  private def split4(value: UInt, count: Int): Vec[UInt] =
    VecInit.tabulate(count)(i => value(4 * i + 3, 4 * i))

  /** 独立完成一个操作数的模式选择，结果可在 DPArray 中按行/列各寄存一份。 */
  def selectMultiplierOperand(
    input: Vec[UInt],
    modeTf32: Bool,
    modeFp14: Bool,
    isFp4: Bool,
    isS4: Bool,
    leftOperand: Boolean
  ): Vec[Vec[UInt]] = {
    require(input.length == N_LANES)
    val result = Wire(Vec(N_LANES, Vec(N_MUL, UInt(4.W))))

    for (lane <- 0 until N_LANES) {
      val value = input(lane)
      val u12 = Wire(UInt(12.W))
      u12 := value(10, 0)
      val blocks12 = split4(u12, 3)
      val blocks8 = VecInit(
        split4(value(7, 0), 2),
        split4(value(15, 8), 2))
      val nibbles = VecInit.tabulate(N_U4)(i => value(4 * i + 3, 4 * i))
      val s4Sign = VecInit.tabulate(N_U4)(i => isS4 && nibbles(i)(3))
      val intMagnitude = VecInit.tabulate(N_U4)(i =>
        (nibbles(i) ^ Fill(4, s4Sign(i))) + s4Sign(i).asUInt)
      val u4Magnitude = VecInit.tabulate(N_U4)(i =>
        Mux(isFp4, fp4Magnitude(nibbles(i)), intMagnitude(i)))

      for (k <- 0 until N_MUL) {
        val (a12Idx, b12Idx) = u12Map(k)
        val block12 = blocks12(if (leftOperand) a12Idx else b12Idx)
        val block8 = if (k < 4) blocks8(0)(1 - (if (leftOperand) k / 2 else k % 2))
          else if (k > 4) {
            val local = k - 5
            blocks8(1)(1 - (if (leftOperand) local / 2 else local % 2))
          } else 0.U(4.W)
        val block4 = if (k < N_U4) u4Magnitude(k) else 0.U(4.W)
        result(lane)(k) := Mux(modeTf32, block12, Mux(modeFp14, block8, block4))
      }
    }
    result
  }
}

// Fixed 16-lane dot-product pipeline with dedicated TF32, FP14 and 4-bit
// multipliers, alignment and dot-product trees. All three paths reach the
// accumulator in s4 and produce their registered result in s7.
@instantiable
class DPUnit(val fracWidth: Int = 32) extends Module {
  require(fracWidth >= 25, "DPUnit requires fracWidth >= 25")

  private val N_LANES = 16
  private val N_ACC = 4
  private val N_U4 = 8
  private val SUM_WIDTH = fracWidth + 4

  @public val io = IO(new Bundle {
    // ---- Stage 0 控制 ----
    val s0_valid = Input(Bool())
    val s0_mode_tf32 = Input(Bool())
    val s0_mode_fp14 = Input(Bool())
    val s0_mode_4bit = Input(Bool())
    val s0_mode_a_is_fp4 = Input(Bool())
    val s0_mode_b_is_fp4 = Input(Bool())
    val s0_mode_a_is_s4 = Input(Bool())
    val s0_mode_b_is_s4 = Input(Bool())
    val s0_acc_idx = Input(UInt(2.W))
    val s0_acc_clear = Input(Bool())

    // ---- Stage 0 数据，固定 16 路 ----
    val s0_a = Input(Vec(16, UInt(32.W)))
    val s0_b = Input(Vec(16, UInt(32.W)))
    val s0_u4_scale_a = Input(Vec(8, SInt(9.W)))
    val s0_u4_scale_b = Input(Vec(8, SInt(9.W)))

    // ---- Stage 1 乘法操作数，由 DPArray 按行/列寄存后广播 ----
    val s1_mul_a = Input(Vec(16, Vec(9, UInt(4.W))))
    val s1_mul_b = Input(Vec(16, Vec(9, UInt(4.W))))

    // ---- Stage 4 数据 (u8 模式 scale) ----
    val s4_u8_scale_a = Input(SInt(9.W))
    val s4_u8_scale_b = Input(SInt(9.W))

    // ---- Stage 7 输出 ----
    val s7_exp = Output(SInt(10.W))
    val s7_frac = Output(SInt(SUM_WIDTH.W))
    val s7_valid = Output(Bool())
    val s7_clear = Output(Bool())
  })

  // Shared pipeline control. mode = {u4FracAdjust[1:0], u4, fp14, tf32};
  // S4/U4 attributes are consumed in s0 and are not replicated downstream.
  // accCtrl = {clear, index[1:0]}.
  val s0_valid = io.s0_valid
  val s1_valid = RegNext(s0_valid, false.B)
  val s2_valid = RegNext(s1_valid, false.B)
  val s3_valid = RegNext(s2_valid, false.B)
  val s4_valid = RegNext(s3_valid, false.B)
  val s5_valid = RegNext(s4_valid, false.B)
  val s6_valid = RegNext(s5_valid, false.B)
  val s7_valid = RegNext(s6_valid, false.B)

  val s0_mode = Cat(
    io.s0_mode_a_is_fp4.asUInt +& io.s0_mode_b_is_fp4.asUInt,
    io.s0_mode_4bit,
    io.s0_mode_fp14,
    io.s0_mode_tf32)
  val s1_mode = RegEnable(s0_mode, s0_valid)
  val s2_mode = RegEnable(s1_mode, s1_valid)
  val s3_mode = RegEnable(s2_mode, s2_valid)
  val s4_mode = RegEnable(s3_mode, s3_valid)

  def modeTf32(mode: UInt): Bool = mode(0)
  def modeFp14(mode: UInt): Bool = mode(1)
  def modeU4(mode: UInt): Bool = mode(2)
  def modeU4FracAdjust(mode: UInt): UInt = mode(4, 3)

  val s0_acc_ctrl = Cat(io.s0_acc_clear, io.s0_acc_idx)
  val s1_acc_ctrl = RegEnable(s0_acc_ctrl, s0_valid)
  val s2_acc_ctrl = RegEnable(s1_acc_ctrl, s1_valid)
  val s3_acc_ctrl = RegEnable(s2_acc_ctrl, s2_valid)
  val s4_acc_ctrl = RegEnable(s3_acc_ctrl, s3_valid)
  val s5_acc_ctrl = RegEnable(s4_acc_ctrl, s4_valid)
  val s6_acc_ctrl = RegEnable(s5_acc_ctrl, s5_valid)

  def accClear(ctrl: UInt): Bool = ctrl(2)
  def accIdx(ctrl: UInt): UInt = ctrl(1, 0)

  // s0: input decode and exponent/sign preprocessing.
  val s0_u4_sign = Wire(Vec(N_LANES, Vec(N_U4, Bool())))
  val s0_tf32_sign = Wire(Vec(N_LANES, Bool()))
  val s0_fp14_sign = Wire(Vec(N_LANES, Vec(2, Bool())))
  val s0_exp = Wire(Vec(N_LANES, SInt(10.W)))
  val s0_fp14_exp = Wire(Vec(N_LANES, Vec(2, SInt(8.W))))

  for (lane <- 0 until N_LANES) {
    val a = io.s0_a(lane)
    val b = io.s0_b(lane)

    val tf32_a_exp = a(24, 16).asSInt
    val tf32_b_exp = b(24, 16).asSInt
    val tf32_a_frac = a(10, 0)
    val tf32_b_frac = b(10, 0)

    val fp14_a_sign = VecInit(a(30), a(31))
    val fp14_b_sign = VecInit(b(30), b(31))
    val fp14_a_exp = VecInit(a(21, 16).asSInt, a(27, 22).asSInt)
    val fp14_b_exp = VecInit(b(21, 16).asSInt, b(27, 22).asSInt)
    val fp14_a_frac = VecInit(a(7, 0), a(15, 8))
    val fp14_b_frac = VecInit(b(7, 0), b(15, 8))

    val a_nibble = VecInit.tabulate(N_U4)(i => a(4 * i + 3, 4 * i))
    val b_nibble = VecInit.tabulate(N_U4)(i => b(4 * i + 3, 4 * i))

    for (i <- 0 until N_U4) {
      val a_sign = a_nibble(i)(3) && (io.s0_mode_a_is_fp4 || io.s0_mode_a_is_s4)
      val b_sign = b_nibble(i)(3) && (io.s0_mode_b_is_fp4 || io.s0_mode_b_is_s4)
      s0_u4_sign(lane)(i) := a_sign ^ b_sign
    }

    s0_tf32_sign(lane) := a(31) ^ b(31)
    s0_fp14_sign(lane) := VecInit.tabulate(2)(i => fp14_a_sign(i) ^ fp14_b_sign(i))

    val tf32_exp_sum = Mux(
      tf32_a_frac === 0.U || tf32_b_frac === 0.U,
      (-512).S(10.W),
      tf32_a_exp +& tf32_b_exp)
    val fp14_exp_sum = VecInit.tabulate(2) { i =>
      val zero = fp14_a_frac(i) === 0.U || fp14_b_frac(i) === 0.U
      val sum = Wire(SInt(8.W))
      sum := fp14_a_exp(i) +& fp14_b_exp(i)
      Mux(zero, (-128).S(8.W), sum)
    }
    val fp14_exp_max = Mux(fp14_exp_sum(0) < fp14_exp_sum(1), fp14_exp_sum(1), fp14_exp_sum(0))
    val u4_exp_sum = io.s0_u4_scale_a(lane / 2) + io.s0_u4_scale_b(lane / 2)
    s0_fp14_exp(lane) := fp14_exp_sum
    s0_exp(lane) := Mux(
      io.s0_mode_tf32, tf32_exp_sum,
      Mux(io.s0_mode_fp14, fp14_exp_max.pad(10),
        Mux(io.s0_mode_4bit, u4_exp_sum.pad(10), 0.S(10.W))))
  }

  val s1_u4_sign = RegEnable(s0_u4_sign, s0_valid)
  val s1_tf32_sign = RegEnable(s0_tf32_sign, s0_valid)
  val s1_fp14_sign = RegEnable(s0_fp14_sign, s0_valid)
  val s1_exp = RegEnable(s0_exp, s0_valid)
  val s1_fp14_exp = RegEnable(s0_fp14_exp, s0_valid)

  // s1: each format has dedicated multipliers driven on every valid operation.
  val s1_tf32_product = Wire(Vec(N_LANES, UInt(22.W)))
  val s1_fp14_product = Wire(Vec(N_LANES, Vec(2, UInt(16.W))))
  val s1_u4_sum = Wire(Vec(N_LANES, Vec(2, SInt(12.W))))
  val s1_u8_exp_diff = Wire(Vec(N_LANES, Vec(2, UInt(8.W))))
  val s1_group_max = Wire(Vec(4, SInt(10.W)))

  for (lane <- 0 until N_LANES) {
    val a = io.s1_mul_a(lane)
    val b = io.s1_mul_b(lane)
    // The broadcast operand map repeats the same nibble at several indices.
    // TF32 uses high/middle/low slots 0/4/8 and FP14 uses 0/3 and 5/8.
    val tf32_a = Cat(a(0)(2, 0), a(4), a(8))
    val tf32_b = Cat(b(0)(2, 0), b(4), b(8))
    s1_tf32_product(lane) := tf32_a * tf32_b
    s1_fp14_product(lane)(0) := Cat(a(0), a(3)) * Cat(b(0), b(3))
    s1_fp14_product(lane)(1) := Cat(a(5), a(8)) * Cat(b(5), b(8))

    val u4Terms = Seq.tabulate(N_U4) { k =>
      val mul = Module(new U4MulBase)
      mul.io.a := a(k)
      mul.io.b := b(k)
      val magnitude = mul.io.c.zext
      Mux(s1_u4_sign(lane)(k), -magnitude, magnitude).pad(12)
    }
    for (half <- 0 until 2) {
      val k = half * 4
      s1_u4_sum(lane)(half) := (u4Terms(k) + u4Terms(k + 1)) + (u4Terms(k + 2) + u4Terms(k + 3))
    }
    for (i <- 0 until 2) {
      val diff = (s1_exp(lane) - s1_fp14_exp(lane)(i).pad(10)).asUInt
      s1_u8_exp_diff(lane)(i) := diff(7, 0)
    }
  }
  for (group <- 0 until 4) {
    val pair0 = Mux(
      s1_exp(group * 4) < s1_exp(group * 4 + 1),
      s1_exp(group * 4 + 1),
      s1_exp(group * 4))
    val pair1 = Mux(
      s1_exp(group * 4 + 2) < s1_exp(group * 4 + 3),
      s1_exp(group * 4 + 3),
      s1_exp(group * 4 + 2))
    s1_group_max(group) := Mux(pair0 < pair1, pair1, pair0)
  }

  val s2_tf32_product = RegEnable(s1_tf32_product, s1_valid)
  val s2_fp14_product = RegEnable(s1_fp14_product, s1_valid)
  val s2_u4_sum = RegEnable(s1_u4_sum, s1_valid)
  val s2_tf32_sign = RegEnable(s1_tf32_sign, s1_valid)
  val s2_fp14_sign = RegEnable(s1_fp14_sign, s1_valid)
  val s2_u8_exp_diff = RegEnable(s1_u8_exp_diff, s1_valid)
  val s2_exp = RegEnable(s1_exp, s1_valid)
  val s2_group_max = RegEnable(s1_group_max, s1_valid)

  // s2: apply the product signs and place all formats at their binary points.
  val s2_tf32_result = Wire(Vec(N_LANES, SInt(fracWidth.W)))
  val s2_fp14_result = Wire(Vec(N_LANES, Vec(2, SInt(fracWidth.W))))
  val s2_u4_result = Wire(Vec(N_LANES, SInt(fracWidth.W)))
  for (lane <- 0 until N_LANES) {
    val tf32 = s2_tf32_product(lane).zext
    val signedTf32 = Mux(s2_tf32_sign(lane), -tf32, tf32)
    s2_tf32_result(lane) := signedTf32 << (fracWidth - 25)
    for (part <- 0 until 2) {
      val fp14 = s2_fp14_product(lane)(part).zext
      val signedFp14 = Mux(s2_fp14_sign(lane)(part), -fp14, fp14)
      s2_fp14_result(lane)(part) := signedFp14 << (fracWidth - 19)
    }
    val u4Sum = s2_u4_sum(lane)(0).pad(16) + s2_u4_sum(lane)(1).pad(16)
    s2_u4_result(lane) := u4Sum << (fracWidth - 19)
  }

  val s2_exp_max = s2_group_max.reduceTree((left, right) => Mux(left < right, right, left))
  val s2_exp_diff = VecInit.tabulate(N_LANES)(lane => (s2_exp_max - s2_exp(lane)).asUInt)

  val s3_tf32_result = RegEnable(s2_tf32_result, s2_valid)
  val s3_fp14_result = RegEnable(s2_fp14_result, s2_valid)
  val s3_u4_result = RegEnable(s2_u4_result, s2_valid)
  val s3_exp_max = RegEnable(s2_exp_max, s2_valid)
  val s3_exp_diff = RegEnable(s2_exp_diff, s2_valid)
  val s3_u8_exp_diff = RegEnable(s2_u8_exp_diff, s2_valid)

  // s3: align each format independently.
  def alignLane(source: SInt, diff: UInt): SInt = {
    val shiftWidth = log2Ceil(fracWidth)
    val saturated = diff(diff.getWidth - 1, shiftWidth).orR
    Mux(saturated, Fill(fracWidth, source(fracWidth - 1)).asSInt,
      source >> diff(shiftWidth - 1, 0))
  }

  val s3_tf32_aligned = VecInit.tabulate(N_LANES) { lane =>
    alignLane(s3_tf32_result(lane), s3_exp_diff(lane))
  }
  val s3_fp14_aligned = VecInit.tabulate(N_LANES) { lane =>
    val aligned = VecInit.tabulate(2) { part =>
      val diff = s3_exp_diff(lane) + s3_u8_exp_diff(lane)(part)
      alignLane(s3_fp14_result(lane)(part), diff)
    }
    aligned(0) + aligned(1)
  }
  val s3_u4_aligned = VecInit.tabulate(N_LANES) { lane =>
    alignLane(s3_u4_result(lane), s3_exp_diff(lane))
  }

  val s4_tf32_aligned = RegEnable(s3_tf32_aligned, s3_valid)
  val s4_fp14_aligned = RegEnable(s3_fp14_aligned, s3_valid)
  val s4_u4_aligned = RegEnable(s3_u4_aligned, s3_valid)
  val s4_exp_max = RegEnable(s3_exp_max, s3_valid)

  // s4: select the result after all three 16-lane trees.
  def csa(a: UInt, b: UInt, c: UInt, width: Int): (UInt, UInt) = {
    val wa = Wire(UInt(width.W)); wa := a
    val wb = Wire(UInt(width.W)); wb := b
    val wc = Wire(UInt(width.W)); wc := c
    val sum = Wire(UInt(width.W)); sum := wa ^ wb ^ wc
    val carry = Wire(UInt((width + 1).W))
    carry := ((wa & wb) | (wa & wc) | (wb & wc)) << 1
    (sum, carry)
  }

  def csaLayer(in: Seq[UInt], width: Int): Seq[UInt] = {
    val out = Seq.newBuilder[UInt]
    for (i <- 0 until in.length / 3) {
      val (sum, carry) = csa(in(3 * i), in(3 * i + 1), in(3 * i + 2), width)
      out += sum
      out += carry
    }
    for (i <- in.length / 3 * 3 until in.length) {
      out += in(i)
    }
    out.result()
  }

  def dotProductTree(aligned: Vec[SInt]): SInt = {
    val inputs: Seq[UInt] = aligned.map(_.pad(SUM_WIDTH).asUInt).toSeq
    val reduced = (0 until 6).foldLeft(inputs) { (terms, level) =>
      csaLayer(terms, SUM_WIDTH + level)
    }
    val sum = reduced(0).asSInt +& reduced(1).asSInt
    sum(SUM_WIDTH - 1, 0).asSInt
  }

  val s4_tf32_sum = dotProductTree(s4_tf32_aligned)
  val s4_fp14_sum = dotProductTree(s4_fp14_aligned)
  val s4_u4_sum = dotProductTree(s4_u4_aligned)
  val s4_use_fp = modeTf32(s4_mode) || modeFp14(s4_mode)
  val s4_tree_sum = Mux(
    modeTf32(s4_mode), s4_tf32_sum,
    Mux(modeFp14(s4_mode), s4_fp14_sum, s4_u4_sum))

  // 累加数据由有效计算写入，数据通路本身不复位。
  val acc_exp = Reg(Vec(N_ACC, SInt(10.W)))
  val acc_frac = Reg(Vec(N_ACC, SInt(SUM_WIDTH.W)))
  val s6_write_valid = Wire(Bool())
  val s6_write_idx = Wire(UInt(2.W))
  val s6_write_exp = Wire(SInt(10.W))

  val s4_frac_bits = Wire(SInt(6.W))
  when (s4_use_fp) {
    s4_frac_bits := (fracWidth - 5).S
  }.elsewhen (modeU4(s4_mode)) {
    s4_frac_bits := 13.S + modeU4FracAdjust(s4_mode).zext
  }.otherwise {
    s4_frac_bits := 0.S
  }
  val s4_u8_scale = Mux(
    modeFp14(s4_mode),
    (io.s4_u8_scale_a +& io.s4_u8_scale_b).pad(10),
    0.S(10.W))
  val s4_array_exp = s4_exp_max - s4_frac_bits + (SUM_WIDTH - 2).S + s4_u8_scale
  val s4_acc_exp = Mux(
    s6_write_valid && s6_write_idx === accIdx(s4_acc_ctrl),
    s6_write_exp,
    acc_exp(accIdx(s4_acc_ctrl)))
  val s4_cin_exp = Mux(accClear(s4_acc_ctrl), s4_array_exp, s4_acc_exp)
  val s4_cin_smaller = s4_cin_exp < s4_array_exp
  val s4_max_exp = Mux(s4_cin_smaller, s4_array_exp, s4_cin_exp)
  val s4_exp_diff = Mux(
    s4_cin_smaller,
    (s4_array_exp - s4_cin_exp).asUInt,
    (s4_cin_exp - s4_array_exp).asUInt)
  val s4_exp_meta = Cat(s4_cin_exp.asUInt, s4_max_exp.asUInt, s4_exp_diff)

  val s5_tree_sum = RegEnable(s4_tree_sum, s4_valid)
  val s5_exp_meta = RegEnable(s4_exp_meta, s4_valid)

  // s5: accumulator alignment and addition.
  val s5_cin_exp = s5_exp_meta(29, 20).asSInt
  val s5_max_exp = s5_exp_meta(19, 10).asSInt
  val s5_exp_diff = s5_exp_meta(9, 0)
  val s5_tree_zero = s5_tree_sum === 0.S
  val s5_cin_frac = Mux(
    accClear(s5_acc_ctrl),
    0.S(SUM_WIDTH.W),
    acc_frac(accIdx(s5_acc_ctrl)))
  val s5_shift_cin = s5_cin_exp =/= s5_max_exp && !s5_tree_zero
  val s5_shift_sat = s5_exp_diff >= SUM_WIDTH.U
  val s5_shift_amt = s5_exp_diff(log2Ceil(SUM_WIDTH) - 1, 0)
  val s5_cin_shifted = Wire(SInt(SUM_WIDTH.W))
  val s5_tree_shifted = Wire(SInt(SUM_WIDTH.W))
  when (s5_shift_cin) {
    s5_cin_shifted := Mux(
      s5_shift_sat,
      Fill(SUM_WIDTH, s5_cin_frac(SUM_WIDTH - 1)).asSInt,
      s5_cin_frac >> s5_shift_amt)
    s5_tree_shifted := s5_tree_sum
  }.otherwise {
    s5_cin_shifted := s5_cin_frac
    s5_tree_shifted := Mux(
      s5_tree_zero,
      0.S,
      Mux(
        s5_shift_sat,
        Fill(SUM_WIDTH, s5_tree_sum(SUM_WIDTH - 1)).asSInt,
        s5_tree_sum >> s5_shift_amt))
  }
  val s5_cout_sum = s5_cin_shifted +& s5_tree_shifted
  val s5_exp_for_norm = Mux(s5_tree_zero, s5_cin_exp, s5_max_exp)

  val s6_cout_sum = RegEnable(s5_cout_sum, s5_valid)
  val s6_exp_for_norm = RegEnable(s5_exp_for_norm, s5_valid)

  // s6: normalization and accumulator writeback.
  val s6_sign = s6_cout_sum(SUM_WIDTH)
  val s6_zero = s6_cout_sum === 0.S
  val s6_norm_candidates = VecInit.tabulate(SUM_WIDTH)(i =>
    s6_cout_sum(SUM_WIDTH - 1 - i) =/= s6_sign)
  val s6_shift = PriorityEncoder(s6_norm_candidates)
  val s6_shift_sint = Cat(0.U(1.W), s6_shift).asSInt
  val s6_frac_norm = Mux(
    s6_zero,
    0.U(SUM_WIDTH.W),
    (s6_cout_sum << s6_shift)(SUM_WIDTH, 1))
  val s6_exp_norm = Mux(
    s6_zero,
    0.S(10.W),
    s6_exp_for_norm - s6_shift_sint + 1.S)

  s6_write_valid := s6_valid
  s6_write_idx := accIdx(s6_acc_ctrl)
  s6_write_exp := Mux(s6_zero, (-512).S(10.W), s6_exp_norm)

  when (s6_valid) {
    acc_exp(s6_write_idx) := s6_write_exp
    acc_frac(accIdx(s6_acc_ctrl)) := s6_frac_norm.asSInt
  }

  // s7: registered output.
  io.s7_exp := RegEnable(s6_exp_norm, 0.S(10.W), s6_valid)
  io.s7_frac := RegEnable(s6_frac_norm.asSInt, 0.S(SUM_WIDTH.W), s6_valid)
  io.s7_valid := s7_valid
  io.s7_clear := RegEnable(accClear(s6_acc_ctrl), false.B, s6_valid)
}

import _root_.circt.stage.ChiselStage

object DPUnit extends App {
  ChiselStage.emitSystemVerilog(
    new DPUnit(),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/DPUnit"
    )
  )
}
