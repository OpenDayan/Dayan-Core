package rvtng.neodma

import chisel3.util.log2Ceil
import rvtng.neouram.URAMParms

case class NeoDMAParams(
  addressBits: Int = 48,
  log2MaxOutStanding: Int = 8,
  maxBurstLen: Int = 8,
  tcsrBanks: Int = 8,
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
  val byteOffsetBits: Int = log2Ceil(beatBytes)
  val tcsrBankBits: Int = log2Ceil(tcsrBanks)
  val inputMetaPayloadBits: Int = 6 + 64 + 3 + log2MaxOutStanding + byteOffsetBits
  val inputMetaReservedBits: Int = 2 - inputMetaPayloadBits % 2
  val inputMetaBits: Int = inputMetaPayloadBits + inputMetaReservedBits

  require(addressBits >= 12)
  require(log2MaxOutStanding >= maxTranspose && log2MaxOutStanding <= 8)
  require(maxBurstLen >= 1 && maxBurstLen <= 256)
  require(tcsrBanks >= 2 && tcsrBanks <= 8 && (tcsrBanks & (tcsrBanks - 1)) == 0)
  require(inputMetaBits % 2 == 0)
}
