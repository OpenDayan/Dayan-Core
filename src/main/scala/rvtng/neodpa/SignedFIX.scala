package rvtng.neodpa

import chisel3._

// 内部定点数
class SignedFIX(val wI: Int, val wF: Int) extends Bundle {
  val data = SInt((wI + wF).W)
}
