package rvtng.neouram

import chisel3._
import chisel3.util._

object SwizzleAddr {
  def apply(addr: UInt, S: UInt, B: UInt, M: UInt, maxMask : Int = 8): UInt = {
    require(maxMask > 0 && maxMask <= 10)
    require(addr.getWidth > 15)
    // Swizzle only the byte-address bits inside one 32 KiB region.
    val localAddr = addr(14, 5)
    val shiftedAddr = localAddr >> S(3, 0)
    val lowMask = ((1.U(maxMask.W) << B(3, 0)) - 1.U)(maxMask - 1, 0)
    val mask = (lowMask.pad(10) << (M(3, 0) - 5.U))(9, 0)
    Cat(addr(addr.getWidth - 1, 15), localAddr ^ (shiftedAddr & mask), addr(4, 0))
  }
  def apply(addr: UInt, MBS: UInt, maxMask: Int): UInt = {
    val M = MBS(23, 16)
    val B = MBS(15,  8)
    val S = MBS( 7,  0)
    SwizzleAddr(addr, S, B, M, maxMask)
  }
  def apply(addr: UInt, MBS: UInt): UInt = {
    val M = MBS(23, 16)
    val B = MBS(15,  8)
    val S = MBS( 7,  0)
    SwizzleAddr(addr, S, B, M)
  }
}
