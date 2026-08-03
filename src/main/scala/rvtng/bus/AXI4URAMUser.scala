package rvtng.bus

import chisel3._

import freechips.rocketchip.amba.axi4.AXI4BundleParameters
import freechips.rocketchip.util.{ControlKey, SimpleBundleField}

/** Per-burst URAM address swizzle control carried by AXI ARUSER/AWUSER.
  *
  * Bit layout is identical to the LSU TCSR: M[23:16], B[15:8], S[7:0].
  */
case object AXI4URAMSwizzleMBS
    extends ControlKey[UInt]("uram_swizzle_mbs")

case class AXI4URAMSwizzleMBSField()
    extends SimpleBundleField(AXI4URAMSwizzleMBS)(Output(UInt(24.W)), 0.U)

object AXI4URAMUser {
  val width = 24

  def bundleParameters(
      addrBits: Int,
      dataBits: Int,
      idBits: Int
  ): AXI4BundleParameters =
    AXI4BundleParameters(
      addrBits = addrBits,
      dataBits = dataBits,
      idBits = idBits,
      requestFields = Seq(AXI4URAMSwizzleMBSField())
    )
}
