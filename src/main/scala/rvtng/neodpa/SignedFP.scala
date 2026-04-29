package rvtng.neodpa

import chisel3._

// 内部浮点数
class SignedFP(val wE: Int, val wI: Int, val wF: Int) extends Bundle {
  val exp = SInt(wE.W)
  val frac = new SignedFIX(wI, wF)

  // 数据值为 (2 ** exp) * frac
}
