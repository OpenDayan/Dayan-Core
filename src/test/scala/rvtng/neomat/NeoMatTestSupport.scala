/*
 * NeoMat Chisel test metadata
 * Tier: Support harness
 * Covers: shared test parameters and host instruction encoders used by NeoMat specs.
 * Notes: Keep this file limited to test infrastructure; assertions belong in Specs.
 */
package rvtng.neomat

object NeoMatTestSupport {
  val smallMatTopParams: MatParams = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 2,
    sK = 2,
    cM = 2,
    cN = 2,
    cK = 32,
    busChannel = 2,
    channelWidth = 32,
    tcsrBanks = 8
  )

  def matCsrInstWord(bank: Int, subAddr: Int, isRead: Boolean = false, rd: Int = 0): BigInt = {
    (BigInt(0x2) << 23) | (BigInt(bank) << 18) | (BigInt(subAddr) << 13) |
      (BigInt(if (isRead) 1 else 0) << 12) | (BigInt(rd) << 7)
  }

  def matTaskInstWord(bank: Int, mma: Boolean = false): BigInt = {
    (BigInt(0x1) << 29) | (BigInt(bank) << 25) |
      (BigInt(if (mma) 0x1 else 0x0) << 12)
  }

  def convTaskInstWord(bank: Int, mma: Boolean = false): BigInt = {
    (BigInt(0x1) << 29) | (BigInt(bank) << 25) |
      (BigInt(if (mma) 0x3 else 0x2) << 12)
  }

  def setptrInstWord(bank: Int): BigInt = {
    (BigInt(0x1) << 29) | (BigInt(bank) << 25) | (BigInt(0x4) << 12)
  }
}
