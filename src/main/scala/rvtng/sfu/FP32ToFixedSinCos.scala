package rvtng.sfu

import chisel3._
import chisel3.util._

/**
 * SIN/COS专用浮点转定点转换器
 * 输出Q(n+1).m格式（28位），支持[0, 2π)范围
 */
class FP32ToFixedSinCos extends Module {
  val io = IO(new Bundle {
    val fp_in = Input(UInt(32.W))
    val fixed_out = Output(UInt(SFUConfig.SINCOS_TOTAL_BITS.W))
  })
  
  val sign = io.fp_in(31)
  val exponent = io.fp_in(30, 23).zext
  val mantissa = io.fp_in(22, 0)
  
  // 构造完整的尾数：denormal时隐藏位为0，normal时为1
  val mantissa_full = Mux(exponent === 0.S, 
    Cat(0.U(1.W), mantissa),
    Cat(1.U(1.W), mantissa)
  )
  
  // 计算移位量：将FP32转换为Q(n+1).m格式
  // FP32: mantissa × 2^(exp-127)
  // Fixed: value × 2^FRAC_BITS
  // shift = (exp - 127) + FRAC_BITS - 23
  val shift_amount = exponent - (150 - SFUConfig.FIXED_FRAC_BITS).S
  
  val shifted = Wire(UInt(SFUConfig.SINCOS_TOTAL_BITS.W))
  when(shift_amount >= 0.S) {
    // 左移：高位补零
    val extended = Cat(0.U((SFUConfig.SINCOS_TOTAL_BITS - 24).W), mantissa_full)
    shifted := (extended << shift_amount.asUInt)(SFUConfig.SINCOS_TOTAL_BITS - 1, 0)
  }.otherwise {
    // 右移：舍入
    val right_shift = -shift_amount
    shifted := (mantissa_full >> right_shift.asUInt).asUInt
  }
  
  io.fixed_out := shifted
}
