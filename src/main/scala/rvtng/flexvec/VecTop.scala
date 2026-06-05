package rvtng.flexvec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.top._
import rvtng.uram._

case class VecParams(
                    maxInstCount: Int = 256,//VecInstQueue 最多能缓存多少条向量指令。
                    maxThreadCount: Int = 8, // 最多同时 8 个并行线程
                    maxLatency: Int = 8,//调度器考虑的最大固定延迟范围
                    tcsrBanks: Int = 8,
                    laneWidth: Int = 64,
                    uramAddrBits: Int = 22,
                    sparsememAddrBits: Int = 32,
                    sparseBankCount: Int = 32,
                    sparseEntriesPerBank: Int = 64,
                    sparseWordBytes: Int = 4,
                    sourceBits: Int = 1,
                    uramPortPerChannel: Int = 4
                    ) {
  val log2MaxInstCount = log2Ceil(maxInstCount)
  val log2MaxLatency = log2Ceil(maxLatency)
  val log2MaxThreadCount = log2Ceil(maxThreadCount)
}
