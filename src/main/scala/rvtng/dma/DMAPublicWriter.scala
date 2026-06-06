package rvtng.dma

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

class DMAWriteReq(params: DMAParams) extends Bundle {
  val addr = UInt(params.addressBits.W) // Address Should be Aligned to 64B in DRAM Access, Aligned to 8B in URAM Access
  val data = Vec(params.N, params.genD)
  val id   = UInt(params.log2MaxOutStanding.W) // Outstanding Transaction ID
  val burstBeats = UInt(params.burstLenBits.W)
  val isDRAM = Bool()
  // For URAMWriter Swizzle algorithm
  val UramSwizzleS = UInt(8.W)
  val UramSwizzleB = UInt(8.W)
  val UramSwizzleM = UInt(8.W)
}

/*
* 需求：
*    本模块用于将每一个请求组，进一步拆分为写回请求块，发送给 URAM / Tilelink 后段进行执行。
*
* 端口：
*    inStream：  流式握手信号，处理所有来自 ROTB 的 Write 请求。
*    outReqStream：  流式握手信号，输出到 TLWriter / URAMWriter，请求一个 Write 事务。
*    outCompStream： 流式握手信号，来自 TLWriter / URAMWriter，完成一个 Write 事务。
*    instFinish：脉冲信号，标记一条指令完成执行。
* 实现：
*    本模块内置一个特殊的 ReorderScoreboard 用于 ID 的分配及回收，与 Response 的排序。
*
* */

class DMAPublicWriter(params: DMAParams, enableAxiBurst: Boolean = true) extends Module{
  private val log2MaxOutStanding: Int = params.log2MaxOutStanding
  private val log2N: Int = params.log2N
  private val log2CN: Int = params.transposeLog2CNSize // Fixed for now?
  private val genD: UInt = params.byteType
  private val N  = params.N
  private val CN = 1 << log2CN
  private val log2BANK = log2N - log2CN
  private val BANK = N / CN
  private val maxOutStanding = 1 << log2MaxOutStanding

  // Bypass InStream to OutStream, Prevent any Queue / FIFO Here.
  val inReqStream = IO(Flipped(Decoupled(new DMAStreamDataOut(params))))
  val instFinish = IO(Output(Bool()))

  val outReqStream = IO(Decoupled(new DMAWriteReq(params)))
  val outCompStream = IO(Flipped(Decoupled(UInt(log2MaxOutStanding.W)))) // Return ID

  outReqStream.bits.data := inReqStream.bits.data
  outCompStream.ready := 1.B

  // Address Calculation Logic
  private val curBlock   = RegInit(0.U(8.W))
  private val latchAddr  = Reg(UInt(params.addressBits.W))
  private val firstBlock = curBlock === 0.U
  private val lastBlock  = curBlock === inReqStream.bits.info.block
  private val curAddr = Mux(firstBlock, inReqStream.bits.info.addr, latchAddr)
  private val nxtAddr = curAddr + inReqStream.bits.info.stride

  // ID Allocation Logic
  private val curIdAllocateHead = RegInit(0.U(log2MaxOutStanding.W))
  private val curIdReleaseHead = RegInit(0.U(log2MaxOutStanding.W))
  private val curIdFree = RegInit(maxOutStanding.U((1 + log2MaxOutStanding).W))
  private val burstTailLeft = RegInit(0.U(params.burstLenBits.W))
  private val isBurstHead = burstTailLeft === 0.U

  private val blockIsDim0Burst = inReqStream.bits.info.block === 0.U && inReqStream.bits.info.burstBeats > 1.U
  private val writeRemaining = (inReqStream.bits.info.block - curBlock) +& 1.U
  private val requestedRemaining = Mux(blockIsDim0Burst, inReqStream.bits.info.burstBeats, writeRemaining)
  private val writeMaxBurst = params.maxBurstLen.U(requestedRemaining.getWidth.W)
  private val writeBurstCapped = Mux(requestedRemaining < writeMaxBurst, requestedRemaining, writeMaxBurst)
  private val beatOffsetBits = log2Ceil(params.beatBytes)
  private val pageOffsetBits = 12
  private val maxPageBeats = 4096 / params.beatBytes
  private val writePageCapped = if (beatOffsetBits >= pageOffsetBits) {
    1.U(writeRemaining.getWidth.W)
  } else {
    val beatInPage = curAddr(pageOffsetBits - 1, beatOffsetBits)
    val beatsToPage = maxPageBeats.U((pageOffsetBits - beatOffsetBits + 1).W) - beatInPage
    Mux(beatsToPage < writeBurstCapped, beatsToPage, writeBurstCapped)(writeRemaining.getWidth - 1, 0)
  }
  private val canUseAxiBurst =
    enableAxiBurst.B & inReqStream.bits.info.isDRAM &
      (inReqStream.bits.info.stride === params.beatBytes.U || blockIsDim0Burst)
  private val headBurstBeats = Mux(
    canUseAxiBurst,
    writePageCapped(params.burstLenBits - 1, 0),
    1.U
  )
  private val curReqBurstBeats = Mux(isBurstHead, headBurstBeats, 1.U)
  private val hasEnoughId = Mux(isBurstHead, curIdFree >= headBurstBeats, curIdFree =/= 0.U)

  outReqStream.bits.id := curIdAllocateHead
  outReqStream.bits.burstBeats := curReqBurstBeats
  outReqStream.valid := inReqStream.valid & hasEnoughId
  inReqStream.ready := outReqStream.ready & hasEnoughId
  when(outReqStream.fire) {
    curIdAllocateHead := curIdAllocateHead + 1.U
    when(isBurstHead) {
      burstTailLeft := headBurstBeats - 1.U
    }.otherwise {
      burstTailLeft := burstTailLeft - 1.U
    }
  }

  // Generator Address
  when(inReqStream.fire) {
    latchAddr := nxtAddr
    when(lastBlock) {
      curBlock := 0.U
    }.otherwise {
      curBlock := curBlock + 1.U
    }
  }
  outReqStream.bits.addr := curAddr
  outReqStream.bits.isDRAM := inReqStream.bits.info.isDRAM
  outReqStream.bits.UramSwizzleS := inReqStream.bits.info.UramSwizzleS
  outReqStream.bits.UramSwizzleB := inReqStream.bits.info.UramSwizzleB
  outReqStream.bits.UramSwizzleM := inReqStream.bits.info.UramSwizzleM

  // Completion Logic
  private val compValid = RegInit(VecInit.fill(maxOutStanding)(false.B))
  private val groupSize = RegInit(VecInit.fill(maxOutStanding)(1.U(params.burstLenBits.W)))
  private val groupLast = RegInit(VecInit.fill(maxOutStanding)(false.B))

  private val headEndBlock = curBlock + headBurstBeats - 1.U
  when(outReqStream.fire && isBurstHead) {
    groupSize(curIdAllocateHead) := headBurstBeats
    groupLast(curIdAllocateHead) := inReqStream.bits.info.isLastInst &
      Mux(inReqStream.bits.info.block === 0.U, true.B, headEndBlock === inReqStream.bits.info.block)
  }

  private val releaseSize = groupSize(curIdReleaseHead)
  private val compIsReleaseHead = outCompStream.valid && outCompStream.bits === curIdReleaseHead
  private val releaseValid = compValid(curIdReleaseHead) || compIsReleaseHead

  when(outCompStream.valid) {
    compValid(outCompStream.bits) := true.B
  }
  when(releaseValid) {
    compValid(curIdReleaseHead) := false.B
    curIdReleaseHead := curIdReleaseHead + releaseSize
  }

  instFinish := groupLast(curIdReleaseHead) & releaseValid
  curIdFree := curIdFree + Mux(releaseValid, releaseSize, 0.U) - outReqStream.fire.asUInt

}
