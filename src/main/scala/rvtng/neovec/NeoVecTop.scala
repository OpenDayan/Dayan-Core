package rvtng.neovec

import chisel3.util._

case class VecParams(
    vecBytes: Int = 64,
    uramAddrBits: Int = 24,
    uramPortPerChannel: Int = 4,
    opCodeBites: Int = 8,
    tcsrBanks: Int = 8,
    genCounts: Int = 4
) {
    val log2Level = log2Ceil(vecBytes / 4)
    val log2GenCounts = log2Ceil(genCounts)
}

