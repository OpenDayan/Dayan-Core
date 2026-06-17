package rvtng.flexvec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.top._
import rvtng.uram._

case class VecParams(
                    aluGroupCount: Int = 6,
                    muxMinMaxRatio: Int = 1,
                    fpAddSubRatio: Int = 2,
                    multiplyRatio: Int = 2,
                    integerRatio: Int = 2,
                    sfuRatio: Int = 8,
                    convertRatio: Int = 1,

                    maxInstCount: Int = 512,//VecInstQueue 最多能缓存多少条向量指令。
                    maxInflightBlock: Int = 4, // vFork 最多同时跟踪的在途 block 数量。
                    maxThreadCount: Int = 8, // 每个 Subcore 最多同时 8 个并行线程
                    maxVecSubCore:  Int = 4, // 四个 Vec SubCore
                    laneWidth: Int = 64,
                    uramAddrBits: Int = 22,
                    instQueueBank: Int = 2,

                    subRegLaneWidth: Int = 16,
                    vecRegCount: Int = 32,
                    subRegBankCount: Int = 4,
                    // nbWritePortCount: Int = 2,

                    sparsememAddrBits: Int = 32,
                    sparseBankCount: Int = 32,
                    sparseEntriesPerBank: Int = 64,
                    sparseWordBytes: Int = 4,

                    vecWriteQueueTrackDepth: Int = 4,
                    vecShuffleLatency: Int = 2,
                    vecIntLatency: Int = 2,
                    vecFpLatency: Int = 4,
                    vecMultiplyLatency: Int = 5,
                    vecMuxLatency: Int = 2,
                    vecCmpLatency: Int = 1
                    ) {
  def log2MaxInstCount = log2Ceil(maxInstCount)
  def log2MaxThreadCount = log2Ceil(maxThreadCount)
  def totalThreadCount = maxVecSubCore * maxThreadCount

  def log2VecRegCount = log2Ceil(vecRegCount)
  def subRegEntriesPerThreadPerBank = vecRegCount / subRegBankCount
  def subRegBankDepth = maxThreadCount * subRegEntriesPerThreadPerBank
  require(muxMinMaxRatio > 0)
  require(fpAddSubRatio > 0)
  require(multiplyRatio > 0)
  require(integerRatio > 0)
  require(sfuRatio > 0)
  require(convertRatio > 0)

  require(subRegLaneWidth % muxMinMaxRatio == 0)
  require(subRegLaneWidth % fpAddSubRatio == 0)
  require(subRegLaneWidth % multiplyRatio == 0)
  require(subRegLaneWidth % integerRatio == 0)
  require(subRegLaneWidth % sfuRatio == 0)
  require(subRegLaneWidth % convertRatio == 0)
}
