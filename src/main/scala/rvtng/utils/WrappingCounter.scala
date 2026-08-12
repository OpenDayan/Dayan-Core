package rvtng.utils

import chisel3._
import chisel3.util.isPow2

/** Combinational next-state helpers for modulo counters. */
object WrappingCounter {
  /** Increment `value` modulo `modulus` when `enable` is asserted.
    *
    * A power-of-two modulus uses the UInt width's natural truncation.  Other
    * moduli explicitly wrap their terminal value to zero.
    */
  def increment(value: UInt, enable: Bool, modulus: Int): UInt = {
    require(modulus > 0, "WrappingCounter modulus must be positive.")
    require(value.getWidth >= math.max(1, chisel3.util.log2Ceil(modulus)),
      "WrappingCounter value is too narrow for its modulus.")

    if (modulus == 1) {
      0.U(value.getWidth.W)
    } else if (isPow2(modulus)) {
      value + enable.asUInt
    } else {
      Mux(enable,
        Mux(value === (modulus - 1).U, 0.U, value + 1.U),
        value)
    }
  }
}
