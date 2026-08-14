package rvtng.neodma

import chisel3.util.log2Ceil
import rvtng.neouram.URAMParms
import rvtng.utils.Context

case class NeoDMAParams(
  addressBits: Int = 48,
  log2MaxOutStanding: Int = 8,
  maxBurstLen: Int = 8,
  tcsrBanks: Int = 16,
  uramParams: URAMParms = URAMParms()
) {
  val beatBytes: Int = 64
  val dataBits: Int = beatBytes * 8
  val bankCount: Int = beatBytes
  val bankDepth: Int = 256
  val maxTranspose: Int = 6
  val maxOutStanding: Int = 1 << log2MaxOutStanding
  val rowCountBits: Int = log2MaxOutStanding + 1
  val burstCountBits: Int = log2Ceil(maxBurstLen + 1)
  val burstLenBits: Int = math.max(1, log2Ceil(maxBurstLen))
  val byteOffsetBits: Int = log2Ceil(beatBytes)
  val tcsrBankBits: Int = log2Ceil(Context.logicalTcsrGroups)
  val inputMetaPayloadBits: Int = 6 + 64 + 3 + log2MaxOutStanding + byteOffsetBits
  val inputMetaBits: Int = inputMetaPayloadBits

  require(addressBits >= 12)
  require(log2MaxOutStanding >= maxTranspose && log2MaxOutStanding <= 8)
  require(maxBurstLen >= 1 && maxBurstLen <= 256)
  require(tcsrBanks >= Context.logicalTcsrGroups && tcsrBanks <= 64 && (tcsrBanks & (tcsrBanks - 1)) == 0)
}
