package rvtng.sfu

import chisel3._
import chisel3.util._

/** 浮点转定点：FP32转Qm.n */
class FP32ToFixed extends Module {
  val io = IO(new Bundle {
    val fp_in = Input(UInt(32.W))
    val fixed_out = Output(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  })
  
  val sign = io.fp_in(31)
  val exponent = io.fp_in(30, 23)  // UInt(8.W)
  val mantissa = io.fp_in(22, 0)
  
  val mantissa_full = Mux(exponent === 0.U, 
    Cat(0.U(1.W), mantissa),
    Cat(1.U(1.W), mantissa)
  )
  
  // 优化：只处理实际使用的exponent值（125,126,127）
  // LOG2/RCP: exponent=127 → shift_amt=1 (左移1)
  // RSQRT: exponent=126→0 (左移0), 127→1 (左移1)
  // 可能出现exponent=125时 → shift_amt=-1 (右移1)
  val shift_info = MuxLookup(exponent, 0.U(6.W))(Seq(
    125.U -> Cat(0.U(1.W), 1.U(5.W)),   // 右移1
    126.U -> Cat(1.U(1.W), 0.U(5.W)),   // 左移0
    127.U -> Cat(1.U(1.W), 1.U(5.W))    // 左移1
  ))
  
  val shift_direction = shift_info(5)  // 0=右移, 1=左移
  val shift_amount = shift_info(4, 0)
  
  val shifted = Wire(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
  when(shift_direction === 1.U) {
    val extended = Cat(0.U((SFUConfig.FIXED_TOTAL_BITS - 24).W), mantissa_full)
    shifted := (extended << shift_amount)(SFUConfig.FIXED_TOTAL_BITS - 1, 0)
  }.otherwise {
    shifted := (mantissa_full >> shift_amount).asUInt
  }
  
  io.fixed_out := Mux(sign, (~shifted + 1.U), shifted)
}

/** 定点转浮点：Qm.n转FP32 */
class FixedToFP32 extends Module {
  val io = IO(new Bundle {
    val fixed_in = Input(UInt(SFUConfig.FIXED_TOTAL_BITS.W))
    val fp_out = Output(UInt(32.W))
  })
  
  val abs_value = io.fixed_in
  val is_zero = abs_value === 0.U
  
  val msb_position = Wire(UInt(log2Ceil(SFUConfig.FIXED_TOTAL_BITS).W))
  val found = Wire(Bool())
  
  val reversed = Reverse(abs_value)
  val low_msb_pos = PriorityEncoder(reversed)
  msb_position := (SFUConfig.FIXED_TOTAL_BITS - 1).U - low_msb_pos
  found := abs_value.orR
  
  val exponent_raw = msb_position +& (127 - SFUConfig.FIXED_FRAC_BITS).U
  
  val mantissa_raw = Mux(
    msb_position >= 23.U,
    abs_value >> (msb_position - 23.U),
    abs_value << (23.U - msb_position)
  )
  val mantissa = mantissa_raw(22, 0)
  
  val underflow = exponent_raw < 1.U || !found
  val overflow = exponent_raw > 254.U
  
  val exponent_final = Mux(is_zero || underflow, 0.U(8.W),
                        Mux(overflow, 255.U(8.W), exponent_raw(7, 0)))
  val mantissa_final = Mux(is_zero || underflow || overflow, 0.U(23.W), mantissa)
  
  io.fp_out := Cat(0.U(1.W), exponent_final, mantissa_final)
}

/**
 * 通用FP32转定点转换器（指数101-133范围，Q9.24或Q4.24）
 * 用于EXP2和SIN/COS的Stage1转定点，使用MuxLookup避免减法器
 * 
 * 使用方式：
 * - EXP2: 输出结果为Q9.24，包含整数部分
 * - SIN/COS: 输出结果为Q4.24（截断高4位），纯小数部分
 */
class FP32ToFixedShifted extends Module {
  val io = IO(new Bundle {
    val mantissa = Input(UInt(23.W))      // FP32的尾数
    val exponent = Input(UInt(8.W))       // FP32的指数
    val output_bits = Output(UInt(33.W))  // Q9.24输出（33位）
  })
  
  val mantissa_full = Cat(1.U(1.W), io.mantissa)  // 隐藏位+尾数
  
  // 移位映射：[5]=方向(0=右移,1=左移), [4:0]=移位量
  // 仅处理有效范围[101-133]，外部调用者需保证
  val shift_info = MuxLookup(io.exponent, 0.U(6.W))(Seq(
    101.U -> "b011001".U, 102.U -> "b011000".U, 103.U -> "b010111".U, 104.U -> "b010110".U,
    105.U -> "b010101".U, 106.U -> "b010100".U, 107.U -> "b010011".U, 108.U -> "b010010".U,
    109.U -> "b010001".U, 110.U -> "b010000".U, 111.U -> "b001111".U, 112.U -> "b001110".U,
    113.U -> "b001101".U, 114.U -> "b001100".U, 115.U -> "b001011".U, 116.U -> "b001010".U,
    117.U -> "b001001".U, 118.U -> "b001000".U, 119.U -> "b000111".U, 120.U -> "b000110".U,
    121.U -> "b000101".U, 122.U -> "b000100".U, 123.U -> "b000011".U, 124.U -> "b000010".U,
    125.U -> "b000001".U, 126.U -> "b100000".U, 127.U -> "b100001".U, 128.U -> "b100010".U,
    129.U -> "b100011".U, 130.U -> "b100100".U, 131.U -> "b100101".U, 132.U -> "b100110".U,
    133.U -> "b100111".U
  ))
  
  val shift_direction = shift_info(5)  // 0=右移, 1=左移
  val shift_amount = shift_info(4, 0)
  
  val shifted = Wire(UInt(33.W))
  when(shift_direction === 1.U) {
    // 左移
    shifted := (mantissa_full << shift_amount).pad(33)
  }.otherwise {
    // 右移
    shifted := (mantissa_full >> shift_amount).asUInt
  }
  
  io.output_bits := shifted
}

