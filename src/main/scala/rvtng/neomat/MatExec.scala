package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import rvtng.fpmath.DPArray.DPArrayTop
import rvtng.fpmath.signedFP.SignedFP
import rvtng.utils.{RVTPerfPlacer, URAMRange}
import xs.utils.mbist.MbistPipeline

// 内部浮点数
object MatInnerSingedFP {
  def apply(params: MatParams): SignedFP = new SignedFP(params.wE, params.wF)
}

// 内部总线抽象
class MatInnerTileReadReq(params: MatParams, regIdWidth: Int, posWidth: Int) extends Bundle {
  val regId = UInt(regIdWidth.W)
  val position = UInt(posWidth.W) // 一个 Tile Register Fetch 请求，可能会切分为多个 transaction 去执行，此时用 position 区别。
  val addr = UInt(params.addrWidth.W)
  // pairedAddr selects two four-port affine streams:
  // ports 0..3 use addr, while ports 4..7 use addr1.
  val addr1 = UInt(params.addrWidth.W)
  val pairedAddr = Bool()
  val stride = UInt(params.addrWidth.W)
  val swizzle = UInt(24.W)
  val uramRange = new URAMRange
  val portMask = UInt(params.busChannel.W) // 允许 scale 合并读取只激活实际需要的 URAM ports。
  val byteMode = Bool() // byte-granular lane loads; response byte is returned in data(0).
  val dataType = UInt(NeoMatDataType.width.W)
  val wideK = Bool()
  val zeroPad = new ConvAZeroPadMask(params)
  val last = Bool() // 最后一个请求
}

// Tile Register 和 MatExec 之间的内部读取请求，添加 padding 信号
class MatTileReadReq(params: MatParams, regIdWidth: Int, posWidth: Int) extends Bundle {
  val regId = UInt(regIdWidth.W)
  val position = UInt(posWidth.W)
  val addr = UInt(params.addrWidth.W)
  val stride = UInt(params.addrWidth.W)
  val swizzle = UInt(24.W)
  val uramRange = new URAMRange
  val portMask = UInt(params.busChannel.W)
  val dataType = UInt(NeoMatDataType.width.W)
  val wideK = Bool()
  val last = Bool()
  val zeroPad = new ConvAZeroPadMask(params)
}

class MatTileReadResp(params: MatParams, regIdWidth: Int, posWidth: Int) extends Bundle {
  val portMask = UInt(params.busChannel.W)
  val regId = UInt(regIdWidth.W)
  val position = UInt(posWidth.W) // 一个 Tile Register Fetch 请求，可能会切分为多个 transaction 去执行，此时用 position 区别。
  val dataType = UInt(NeoMatDataType.width.W)
  val wideK = Bool()
  val zeroPad = new ConvAZeroPadMask(params)
  val last = Bool()
  val data = Vec(params.busChannel, Vec(params.channelWidth, UInt(8.W)))
}

class MatInnerTileWriteReq(params: MatParams) extends Bundle {
  val addr = UInt(params.addrWidth.W)
  val swizzle = UInt(24.W)
  val uramRange = new URAMRange
  val last = Bool()
  val data = Vec(params.channelWidth, UInt(8.W))
}

class MatAtomicCWriteReq(params: MatParams) extends Bundle {
  val addr = Vec(params.busWriteChannel, UInt(params.addrWidth.W))
  val data = Vec(params.busWriteChannel, Vec(params.channelWidth, UInt(8.W)))
  val swizzle = UInt(24.W)
  val uramRange = new URAMRange
  val last = Bool()
}

class MatInnerTileChannelWriteResp extends Bundle {
  val valid = Bool()
  val last = Bool()
}

/** One physical 4-row slice drained by the DPArray collector. */
class MatResultRowBlock(params: MatParams) extends Bundle {
  val rowBase = UInt(log2Ceil(params.cM).W)
  val cSlot = UInt(params.log2CountCTile.W)
  val lastInGroup = Bool()
  val data = Vec(4, Vec(params.cN, MatInnerSingedFP(params)))
}

/** Allocation-order record used to join payload and companion-scale loads.
  *
  * The producer-facing ack is intentionally still untagged because the legacy
  * producer consumes completions in allocation order.  Internally, however,
  * both completions are tagged with the physical TileRegister regId, so a late
  * scale response for another slot can never be paired with this entry.
  */
class MatLoadJoinEntry(regIdWidth: Int) extends Bundle {
  val regId = UInt(regIdWidth.W)
  val needScale = Bool()
}

// 该模块作为执行后段，接收来自前端发来的 load / calc 指令，完成矩阵乘法运算并将结果流式输出给 PE 做后处理。
class MatExec(params: MatParams) extends Module {
  val aTileSize = params.cM * params.cK
  val bTileSize = params.cN * params.cK
  val aTransactionCount = (aTileSize * 2 + (params.busChannel * params.channelWidth) - 1) / (params.busChannel * params.channelWidth)
  val log2ATransactionCount = log2Ceil(aTransactionCount)
  val bTransactionCount = (bTileSize * 2 + (params.busChannel * params.channelWidth) - 1) / (params.busChannel * params.channelWidth)
  val log2BTransactionCount = log2Ceil(bTransactionCount)
  val aScalePositionWidth = MatScaleRegisters.positionWidth(params.cM, params.busChannel)
  val bScalePositionWidth = MatScaleRegisters.positionWidth(params.cN, params.busChannel)
  val io = IO(new Bundle {
    val ldA = Flipped(Decoupled(new DPALoadCmd(params, params.log2CountATile)))
    val ldAAck = Output(Bool())
    val ldARelease = Output(Bool())
    val ldB = Flipped(Decoupled(new DPALoadCmd(params, params.log2CountBTile)))
    val ldBAck = Output(Bool())
    val ldBRelease = Output(Bool())
    val calc = Flipped(Decoupled(new DPACalcCmd(params)))

    // ppAlloc reserves the complete C tile, so collector row blocks cannot be
    // backpressured at this boundary.
    val result = Valid(new MatResultRowBlock(params))

    // 简化总线接口
    val busAReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountATile, log2ATransactionCount))
    val busBReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountBTile, log2BTransactionCount))
    val busAScaleReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountATile, aScalePositionWidth))
    val busBScaleReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountBTile, bScalePositionWidth))
    val busAResp = Flipped(Decoupled(
      new MatTileReadResp(params, params.log2CountATile, log2ATransactionCount)))
    val busBResp = Flipped(Decoupled(
      new MatTileReadResp(params, params.log2CountBTile, log2BTransactionCount)))
    val busAScaleResp = Flipped(Decoupled(
      new MatTileReadResp(params, params.log2CountATile, aScalePositionWidth)))
    val busBScaleResp = Flipped(Decoupled(
      new MatTileReadResp(params, params.log2CountBTile, bScalePositionWidth)))
  })

  // BUS 2B View
  val busDataA_2B = io.busAResp.bits.data
    .asTypeOf(Vec(params.busChannel, Vec(params.channelWidth / 2, UInt(16.W))))
  val busDataB_2B = io.busBResp.bits.data
    .asTypeOf(Vec(params.busChannel, Vec(params.channelWidth / 2, UInt(16.W))))
  dontTouch(busDataA_2B)
  dontTouch(busDataB_2B)

  private val dpPairs = 8
  private val dpCtrls = dpPairs * 2
  private val dpFracWidth = 32
  private val dpSumWidth = dpFracWidth + log2Ceil(dpCtrls)
  private val dpLatency = 7
  private val dpBlockM = 4
  private val dpBlockN = 4
  private val dpTileRows = params.cM / dpBlockM
  private val dpTileCols = params.cN / dpBlockN
  private val collectorDrainCycles = dpTileRows * params.countCTile - params.countCTile
  private val alignedHalfBlockBits = dpBlockM * dpBlockN * (params.wE + params.wF)
  require(params.countCTile == 4, "The systolic collector protocol requires exactly four C slots.")
  require(params.cM % dpBlockM == 0 && params.cN % dpBlockN == 0,
    "MatExec systolic routing requires integral 4x4 DPTiles.")
  require(dpTileCols == 2,
    "MatExec row-block collector currently aligns exactly two 4-column DPTile columns.")
  require(alignedHalfBlockBits <= 68 * 8,
    "Column alignment may retain at most one converted 4x4 half-block.")
  require(params.cK == 32,
    "MatExec DPUnit input packing expects a 32B base K group; FP4 uses wideData as two consecutive groups.")
  require(params.channelWidth == params.cK,
    "MatExec tile payload path expects one K group per bus channel.")

  val dpa = Module(new DPArrayTop(
    cM = params.cM,
    cN = params.cN,
    cK = params.cK,
    bM = dpBlockM,
    bN = dpBlockN,
    nPairs = dpPairs,
    fracWidth = dpFracWidth,
    dpLatency = dpLatency
  ))

  // Tile Register
  val aTile = Module(new MatTileRegisters(
    params, params.log2CountATile, aTileSize,
    enableLaneMask = true, blockRows = dpBlockM))
  MbistPipeline.PlaceMbistPipeline(2, "TileRegFileA", true)
  val bTile = Module(new MatTileRegisters(
    params, params.log2CountBTile, bTileSize,
    enableLaneMask = false, blockRows = dpBlockN))
  MbistPipeline.PlaceMbistPipeline(2, "TileRegFileB", true)
  // MbistPipeline.PlaceMbistPipeline(2, "Mat", true)
  val aScaleTile = Module(new MatScaleRegisters(
    params, params.log2CountATile, params.cM))
  val bScaleTile = Module(new MatScaleRegisters(
    params, params.log2CountBTile, params.cN))

  // Tile View
  val aTileBytes = Wire(Vec(params.cM, Vec(params.cK, UInt(8.W))))
  val bTileBytes = Wire(Vec(params.cN, Vec(params.cK, UInt(8.W))))
  val aTileWideBytes = Wire(Vec(params.cM, Vec(params.cK * 2, UInt(8.W))))
  val bTileWideBytes = Wire(Vec(params.cN, Vec(params.cK * 2, UInt(8.W))))
  for (m <- 0 until params.cM) {
    for (k <- 0 until params.cK) {
      aTileBytes(m)(k) := aTile.io.data(m * params.cK + k)
      aTileWideBytes(m)(k) := aTile.io.wideData(m * params.cK * 2 + k)
      aTileWideBytes(m)(params.cK + k) := aTile.io.wideData(m * params.cK * 2 + params.cK + k)
    }
  }
  for (n <- 0 until params.cN) {
    for (k <- 0 until params.cK) {
      bTileBytes(n)(k) := bTile.io.data(n * params.cK + k)
      bTileWideBytes(n)(k) := bTile.io.wideData(n * params.cK * 2 + k)
      bTileWideBytes(n)(params.cK + k) := bTile.io.wideData(n * params.cK * 2 + params.cK + k)
    }
  }
  val aTileBF16 = aTileBytes.asTypeOf(Vec(params.cM, Vec(params.cK / 2, UInt(16.W))))
  val bTileBF16 = bTileBytes.asTypeOf(Vec(params.cN, Vec(params.cK / 2, UInt(16.W))))
  dontTouch(aTileBytes)
  dontTouch(bTileBytes)
  dontTouch(aTileBF16)
  dontTouch(bTileBF16)

  val calcUsesScale = NeoMatDataType.isMXFP8E4M3(io.calc.bits.dataType) ||
    NeoMatDataType.isMXFP4(io.calc.bits.dataType)
  val aPayloadReleasePulse = io.calc.fire && io.calc.bits.releaseA
  val bPayloadReleasePulse = io.calc.fire && io.calc.bits.releaseB
  val aScaleReleasePulse = aPayloadReleasePulse && calcUsesScale
  val bScaleReleasePulse = bPayloadReleasePulse && calcUsesScale
  // A Calc first reads row group 0.  The same logical A slot is read again by
  // row groups 1..3 on the following three physical clocks; B has one delayed
  // column group.  Keep the producer credit and companion scale owner live
  // through the last SRAM request.
  val aPayloadReleaseDelayed = ShiftRegister(aPayloadReleasePulse, dpTileRows - 1, false.B, true.B)
  val bPayloadReleaseDelayed = ShiftRegister(bPayloadReleasePulse, dpTileCols - 1, false.B, true.B)
  val aScaleReleaseDelayed = ShiftRegister(aScaleReleasePulse, dpTileRows - 1, false.B, true.B)
  val bScaleReleaseDelayed = ShiftRegister(bScaleReleasePulse, dpTileCols - 1, false.B, true.B)
  val aReleaseRegIdDelayed = ShiftRegister(io.calc.bits.regA, dpTileRows - 1,
    0.U(params.log2CountATile.W), true.B)
  val bReleaseRegIdDelayed = ShiftRegister(io.calc.bits.regB, dpTileCols - 1,
    0.U(params.log2CountBTile.W), true.B)

  // Tile Command Interface
  val aJoinQ = Module(new Queue(new MatLoadJoinEntry(params.log2CountATile), params.countATile + 1,
    pipe = false, flow = false, useSyncReadMem = false, hasFlush = false))
  val aScaleCmdQ = Module(new Queue(new DPALoadCmd(params, params.log2CountATile), params.countATile + 1,
    pipe = false, flow = false, useSyncReadMem = false, hasFlush = false))
  val aPayloadDone = RegInit(VecInit(Seq.fill(params.countATile)(false.B)))
  val aScaleDone = RegInit(VecInit(Seq.fill(params.countATile)(false.B)))
  val aScaleCmdReady = !io.ldA.bits.scale.enable || aScaleCmdQ.io.enq.ready
  val aCmdReady = aTile.io.cmdIn.ready && aJoinQ.io.enq.ready && aScaleCmdReady
  val aCmdFire = io.ldA.valid && aCmdReady
  io.ldA.ready := aCmdReady
  aTile.io.cmdIn.valid := aCmdFire
  aTile.io.cmdIn.bits := io.ldA.bits
  aScaleCmdQ.io.enq.valid := aCmdFire && io.ldA.bits.scale.enable
  aScaleCmdQ.io.enq.bits := io.ldA.bits
  aScaleTile.io.cmdIn <> aScaleCmdQ.io.deq
  aJoinQ.io.enq.valid := aCmdFire
  aJoinQ.io.enq.bits.regId := io.ldA.bits.regId
  aJoinQ.io.enq.bits.needScale := io.ldA.bits.scale.enable
  val aHeadRegId = aJoinQ.io.deq.bits.regId
  val aAckComplete = aJoinQ.io.deq.valid && aPayloadDone(aHeadRegId) &&
    (!aJoinQ.io.deq.bits.needScale || aScaleDone(aHeadRegId))
  aJoinQ.io.deq.ready := aAckComplete
  when(aTile.io.ack) {
    aPayloadDone(aTile.io.ackRegId) := true.B
  }
  when(aScaleTile.io.ack) {
    aScaleDone(aScaleTile.io.ackRegId) := true.B
  }
  when(aAckComplete) {
    aPayloadDone(aHeadRegId) := false.B
    when(aJoinQ.io.deq.bits.needScale) {
      aScaleDone(aHeadRegId) := false.B
    }
  }
  io.ldAAck := aAckComplete

  val aTileReq = Wire(Decoupled(new MatTileReadReq(params, params.log2CountATile, log2ATransactionCount)))
  aTile.io.busReq <> aTileReq
  io.busAReq.valid := aTileReq.valid
  aTileReq.ready := io.busAReq.ready
  io.busAReq.bits.regId := aTileReq.bits.regId
  io.busAReq.bits.position := aTileReq.bits.position
  io.busAReq.bits.addr := aTileReq.bits.addr
  io.busAReq.bits.addr1 := 0.U
  io.busAReq.bits.pairedAddr := false.B
  io.busAReq.bits.stride := aTileReq.bits.stride
  io.busAReq.bits.swizzle := aTileReq.bits.swizzle
  io.busAReq.bits.uramRange := aTileReq.bits.uramRange
  io.busAReq.bits.portMask := aTileReq.bits.portMask
  io.busAReq.bits.byteMode := false.B
  io.busAReq.bits.dataType := aTileReq.bits.dataType
  io.busAReq.bits.wideK := aTileReq.bits.wideK
  io.busAReq.bits.zeroPad := aTileReq.bits.zeroPad
  io.busAReq.bits.last := aTileReq.bits.last
  aTile.io.busResp <> io.busAResp
  // Cancellation is intentionally not exposed here: it would have to drain
  // payload, scale, join, and producer-credit state as one transaction.
  aScaleTile.io.flush := false.B
  aScaleTile.io.release.valid := aScaleReleaseDelayed
  aScaleTile.io.release.bits := aReleaseRegIdDelayed
  io.busAScaleReq.valid := aScaleTile.io.busReq.valid
  aScaleTile.io.busReq.ready := io.busAScaleReq.ready
  io.busAScaleReq.bits.regId := aScaleTile.io.busReq.bits.regId
  io.busAScaleReq.bits.position := aScaleTile.io.busReq.bits.position
  io.busAScaleReq.bits.addr := aScaleTile.io.busReq.bits.addr
  io.busAScaleReq.bits.addr1 := 0.U
  io.busAScaleReq.bits.pairedAddr := false.B
  io.busAScaleReq.bits.stride := aScaleTile.io.busReq.bits.stride
  io.busAScaleReq.bits.swizzle := aScaleTile.io.busReq.bits.swizzle
  io.busAScaleReq.bits.uramRange := aScaleTile.io.busReq.bits.uramRange
  io.busAScaleReq.bits.portMask := aScaleTile.io.busReq.bits.portMask
  io.busAScaleReq.bits.byteMode := aScaleTile.io.busReq.bits.byteMode
  io.busAScaleReq.bits.dataType := aScaleTile.io.busReq.bits.dataType
  io.busAScaleReq.bits.wideK := aScaleTile.io.busReq.bits.wideK
  io.busAScaleReq.bits.zeroPad := aScaleTile.io.busReq.bits.zeroPad
  io.busAScaleReq.bits.last := aScaleTile.io.busReq.bits.last
  aScaleTile.io.busResp <> io.busAScaleResp

  val bJoinQ = Module(new Queue(new MatLoadJoinEntry(params.log2CountBTile), params.countBTile + 1,
    pipe = false, flow = false, useSyncReadMem = false, hasFlush = false))
  val bScaleCmdQ = Module(new Queue(new DPALoadCmd(params, params.log2CountBTile), params.countBTile + 1,
    pipe = false, flow = false, useSyncReadMem = false, hasFlush = false))
  val bPayloadDone = RegInit(VecInit(Seq.fill(params.countBTile)(false.B)))
  val bScaleDone = RegInit(VecInit(Seq.fill(params.countBTile)(false.B)))
  val bScaleCmdReady = !io.ldB.bits.scale.enable || bScaleCmdQ.io.enq.ready
  val bCmdReady = bTile.io.cmdIn.ready && bJoinQ.io.enq.ready && bScaleCmdReady
  val bCmdFire = io.ldB.valid && bCmdReady
  io.ldB.ready := bCmdReady
  bTile.io.cmdIn.valid := bCmdFire
  bTile.io.cmdIn.bits := io.ldB.bits
  bScaleCmdQ.io.enq.valid := bCmdFire && io.ldB.bits.scale.enable
  bScaleCmdQ.io.enq.bits := io.ldB.bits
  bScaleTile.io.cmdIn <> bScaleCmdQ.io.deq
  bJoinQ.io.enq.valid := bCmdFire
  bJoinQ.io.enq.bits.regId := io.ldB.bits.regId
  bJoinQ.io.enq.bits.needScale := io.ldB.bits.scale.enable
  val bHeadRegId = bJoinQ.io.deq.bits.regId
  val bAckComplete = bJoinQ.io.deq.valid && bPayloadDone(bHeadRegId) &&
    (!bJoinQ.io.deq.bits.needScale || bScaleDone(bHeadRegId))
  bJoinQ.io.deq.ready := bAckComplete
  when(bTile.io.ack) {
    bPayloadDone(bTile.io.ackRegId) := true.B
  }
  when(bScaleTile.io.ack) {
    bScaleDone(bScaleTile.io.ackRegId) := true.B
  }
  when(bAckComplete) {
    bPayloadDone(bHeadRegId) := false.B
    when(bJoinQ.io.deq.bits.needScale) {
      bScaleDone(bHeadRegId) := false.B
    }
  }
  io.ldBAck := bAckComplete

  val bTileReq = Wire(Decoupled(new MatTileReadReq(params, params.log2CountBTile, log2BTransactionCount)))
  bTile.io.busReq <> bTileReq
  io.busBReq.valid := bTileReq.valid
  bTileReq.ready := io.busBReq.ready
  io.busBReq.bits.regId := bTileReq.bits.regId
  io.busBReq.bits.position := bTileReq.bits.position
  io.busBReq.bits.addr := bTileReq.bits.addr
  io.busBReq.bits.addr1 := 0.U
  io.busBReq.bits.pairedAddr := false.B
  io.busBReq.bits.stride := bTileReq.bits.stride
  io.busBReq.bits.swizzle := bTileReq.bits.swizzle
  io.busBReq.bits.uramRange := bTileReq.bits.uramRange
  io.busBReq.bits.portMask := bTileReq.bits.portMask
  io.busBReq.bits.byteMode := false.B
  io.busBReq.bits.dataType := bTileReq.bits.dataType
  io.busBReq.bits.wideK := bTileReq.bits.wideK
  io.busBReq.bits.zeroPad := bTileReq.bits.zeroPad
  io.busBReq.bits.last := bTileReq.bits.last
  bTile.io.busResp <> io.busBResp
  bScaleTile.io.flush := false.B
  bScaleTile.io.release.valid := bScaleReleaseDelayed
  bScaleTile.io.release.bits := bReleaseRegIdDelayed
  io.busBScaleReq.valid := bScaleTile.io.busReq.valid
  bScaleTile.io.busReq.ready := io.busBScaleReq.ready
  io.busBScaleReq.bits.regId := bScaleTile.io.busReq.bits.regId
  io.busBScaleReq.bits.position := bScaleTile.io.busReq.bits.position
  io.busBScaleReq.bits.addr := bScaleTile.io.busReq.bits.addr
  io.busBScaleReq.bits.addr1 := 0.U
  io.busBScaleReq.bits.pairedAddr := false.B
  io.busBScaleReq.bits.stride := bScaleTile.io.busReq.bits.stride
  io.busBScaleReq.bits.swizzle := bScaleTile.io.busReq.bits.swizzle
  io.busBScaleReq.bits.uramRange := bScaleTile.io.busReq.bits.uramRange
  io.busBScaleReq.bits.portMask := bScaleTile.io.busReq.bits.portMask
  io.busBScaleReq.bits.byteMode := bScaleTile.io.busReq.bits.byteMode
  io.busBScaleReq.bits.dataType := bScaleTile.io.busReq.bits.dataType
  io.busBScaleReq.bits.wideK := bScaleTile.io.busReq.bits.wideK
  io.busBScaleReq.bits.zeroPad := bScaleTile.io.busReq.bits.zeroPad
  io.busBScaleReq.bits.last := bScaleTile.io.busReq.bits.last
  bScaleTile.io.busResp <> io.busBScaleResp
  aScaleTile.io.re := io.calc.fire && calcUsesScale
  aScaleTile.io.readSlot := io.calc.bits.regA
  bScaleTile.io.re := io.calc.fire && calcUsesScale
  bScaleTile.io.readSlot := io.calc.bits.regB

  private def dpOutToMatInner(exp: SInt, frac: SInt): SignedFP = {
    val out = Wire(new SignedFP(params.wE, params.wF))
    val isZero = frac === 0.S
    val adjustedExp = exp + 1.S
    val clippedExp = Mux(adjustedExp > ((BigInt(1) << (params.wE - 1)) - 1).S,
      ((BigInt(1) << (params.wE - 1)) - 1).S,
      Mux(adjustedExp < (-(BigInt(1) << (params.wE - 1))).S,
        (-(BigInt(1) << (params.wE - 1))).S,
        adjustedExp))
    out.exp := Mux(isZero, (-(BigInt(1) << (params.wE - 1))).S(params.wE.W),
      clippedExp.asUInt(params.wE - 1, 0).asSInt)
    out.frac := Mux(isZero, 0.S(params.wF.W),
      frac(dpSumWidth - 1, dpSumWidth - params.wF).asSInt)
    out
  }

  // -------------------------------------------------------------------------
  // Four-phase C-slot framer
  // -------------------------------------------------------------------------
  // Every reduction cohort occupies physical phases C0..C3.  Real phases
  // consume Calc commands; tail phases are local bubbles.  On the final round
  // those bubbles become dummy collector tokens without touching Tile/Scale
  // registers, producer credits, ppAlloc, or matExecEvent.
  val slotPhase = RegInit(0.U(params.log2CountCTile.W))
  val cohortActive = RegInit(false.B)
  val cohortMaskReg = RegInit(0.U(params.countCTile.W))
  val cohortWritebackReg = RegInit(false.B)

  val activeCohortMask = Mux(cohortActive, cohortMaskReg, io.calc.bits.cSlotMask)
  val activeCohortWriteback = Mux(cohortActive, cohortWritebackReg, io.calc.bits.writeback)
  val phaseIsReal = activeCohortMask(slotPhase)

  // DPTile consumes four collector tokens in S0..S3, then drains through the
  // remaining states.  A later writeback cohort may not reach the collector
  // during this fixed tail; ordinary reduction work may continue.
  val collectorCooldown = RegInit(0.U(math.max(1, log2Ceil(collectorDrainCycles + 1)).W))
  val collectorMaskQ = Module(new Queue(UInt(params.countCTile.W), 4,
    pipe = false, flow = false, useSyncReadMem = false, hasFlush = false))
  val canStartCohort = !activeCohortWriteback ||
    (collectorCooldown === 0.U && collectorMaskQ.io.enq.ready)
  val realPhaseAdvance = phaseIsReal && io.calc.valid && (cohortActive || canStartCohort)
  val dummyPhaseAdvance = !phaseIsReal &&
    Mux(cohortActive, true.B, io.calc.valid && canStartCohort)
  val slotAdvance = realPhaseAdvance || dummyPhaseAdvance

  io.calc.ready := phaseIsReal && (cohortActive || canStartCohort)

  when(!cohortActive && io.calc.valid) {
    chisel3.assert(io.calc.bits.cSlotMask.orR,
      "A systolic C-slot cohort must contain at least one real slot.")
  }
  when(io.calc.fire) {
    chisel3.assert(io.calc.bits.cSlotMask === activeCohortMask,
      "All real Calc commands in a cohort must carry the same cSlotMask.")
    chisel3.assert(io.calc.bits.writeback === activeCohortWriteback,
      "All real Calc commands in a cohort must agree on writeback phase.")
    chisel3.assert(io.calc.bits.regC === slotPhase,
      "Real Calc command arrived out of fixed C0..C3 phase order.")
    chisel3.assert(phaseIsReal, "A real Calc fired in a masked-off C phase.")
  }

  when(!cohortActive && slotAdvance) {
    cohortMaskReg := io.calc.bits.cSlotMask
    cohortWritebackReg := io.calc.bits.writeback
  }
  when(slotAdvance) {
    when(slotPhase === (params.countCTile - 1).U) {
      slotPhase := 0.U
      cohortActive := false.B
    }.otherwise {
      slotPhase := slotPhase + 1.U
      cohortActive := true.B
    }
  }

  // Publish metadata at the first physical phase.  The four tokens may be
  // separated by arbitrary real-command stalls and the first output can drain
  // before phase 3 is admitted.
  val finalCohortStart = !cohortActive && slotAdvance && activeCohortWriteback
  val finalCohortEnd = slotAdvance &&
    slotPhase === (params.countCTile - 1).U && activeCohortWriteback
  collectorMaskQ.io.enq.valid := finalCohortStart
  collectorMaskQ.io.enq.bits := activeCohortMask
  chisel3.assert(!(collectorMaskQ.io.enq.valid && !collectorMaskQ.io.enq.ready),
    "Collector metadata queue overflowed despite admission reservation.")
  chisel3.assert(!(finalCohortStart && collectorCooldown =/= 0.U),
    "A new collector cohort started during the previous drain window.")

  when(finalCohortEnd) {
    collectorCooldown := collectorDrainCycles.U
  }.elsewhen(collectorCooldown =/= 0.U) {
    collectorCooldown := collectorCooldown - 1.U
  }

  val collectorTokenCount = RegInit(0.U(log2Ceil(params.countCTile + 1).W))
  when(slotAdvance && activeCohortWriteback) {
    when(slotPhase === (params.countCTile - 1).U) {
      chisel3.assert(collectorTokenCount === (params.countCTile - 1).U,
        "A writeback cohort must contain exactly four collector tokens.")
      collectorTokenCount := 0.U
    }.otherwise {
      collectorTokenCount := collectorTokenCount + 1.U
    }
  }

  // This history advances every physical clock, including local dummy phases
  // and upstream stalls.  It protects the four accumulator banks without
  // compressing away bubbles.
  class CFireHistory extends Bundle {
    val valid = Bool()
    val regC = UInt(params.log2CountCTile.W)
  }
  val cFireHistory = RegInit(VecInit(Seq.fill(3)(0.U.asTypeOf(new CFireHistory))))
  for (idx <- cFireHistory.indices.reverse) {
    if (idx == 0) {
      cFireHistory(idx).valid := io.calc.fire
      cFireHistory(idx).regC := io.calc.bits.regC
    } else {
      cFireHistory(idx) := cFireHistory(idx - 1)
    }
  }
  chisel3.assert(!(io.calc.fire && VecInit(cFireHistory.map { old =>
    old.valid && old.regC === io.calc.bits.regC
  }).asUInt.orR), "A C bank was reused less than four physical clocks apart.")

  // TileRegister and ScaleRegister are synchronous.  A real command reaches
  // row/column zero one cycle after fire; a dummy follows the same boundary
  // register but launches no computation.
  val calcCmdD1 = RegEnable(io.calc.bits, io.calc.fire)
  val computeValid = RegNext(io.calc.fire, false.B)
  val realWriteback = computeValid && calcCmdD1.writeback
  val dummyWriteback = RegNext(dummyPhaseAdvance && activeCohortWriteback, false.B)

  io.ldARelease := aPayloadReleaseDelayed
  io.ldBRelease := bPayloadReleaseDelayed

  aTile.io.re := io.calc.fire
  bTile.io.re := io.calc.fire
  aTile.io.regId := io.calc.bits.regA
  bTile.io.regId := io.calc.bits.regB

  val calcDataTypeD1 = calcCmdD1.dataType
  val calcModeTF32D1 = NeoMatDataType.isBF16(calcDataTypeD1) ||
    calcDataTypeD1 === NeoMatDataType.fp16
  val calcModeFP14D1 = NeoMatDataType.isFP8(calcDataTypeD1) ||
    NeoMatDataType.isMXFP8(calcDataTypeD1) ||
    NeoMatDataType.isINT8(calcDataTypeD1)
  val calcModeFP4D1 = NeoMatDataType.isFP4Like(calcDataTypeD1)
  val calcModeINT4D1 = NeoMatDataType.isINT4(calcDataTypeD1)
  val calcModeSupportedD1 = calcModeTF32D1 || calcModeFP14D1 || calcModeFP4D1 || calcModeINT4D1

  dpa.io.in_valid := computeValid && calcModeSupportedD1
  dpa.io.in_mode_tf32 := calcModeTF32D1
  dpa.io.in_mode_fp14 := calcModeFP14D1
  dpa.io.in_mode_fp4 := calcModeFP4D1
  dpa.io.in_mode_int4 := calcModeINT4D1
  dpa.io.in_writeback := realWriteback
  dpa.io.in_dummy_writeback := dummyWriteback
  dpa.io.in_acc_idx := calcCmdD1.regC.pad(2)(1, 0)
  dpa.io.in_acc_clear := calcCmdD1.clear
  RVTPerfPlacer("matExecEvent", dpa.io.in_valid)

  val calcUsesMXFP8ScaleD1 = NeoMatDataType.isMXFP8E4M3(calcDataTypeD1)
  val calcUsesMXFP4ScaleD1 = NeoMatDataType.isMXFP4(calcDataTypeD1)
  val identityScaleExp = 0.S(9.W)
  for (m <- 0 until params.cM) {
    val spatialDelay = m / dpBlockM
    val tileWords = MatOperandPacker.wordsFromStorageBytes(aTileWideBytes(m), dpPairs)
    dpa.io.in_a(m) := tileWords

    // Select with the current D1 mode before delaying.  Selecting a delayed
    // scale with the current mode would mismatch adjacent datatypes.
    val selectedU8 = Mux(calcUsesMXFP8ScaleD1,
      aScaleTile.io.data(m)(0), identityScaleExp)
    dpa.io.in_u8_scale_a(m) := ShiftRegister(selectedU8,
      4 + spatialDelay, identityScaleExp, true.B)
    for (p <- 0 until dpPairs) {
      val selectedU4 = Mux(calcUsesMXFP4ScaleD1,
        aScaleTile.io.data(m)(p / 2), identityScaleExp)
      dpa.io.in_scale_a(m)(p) := ShiftRegister(selectedU4,
        spatialDelay, identityScaleExp, true.B)
    }
  }
  for (n <- 0 until params.cN) {
    val spatialDelay = n / dpBlockN
    val tileWords = MatOperandPacker.wordsFromStorageBytes(bTileWideBytes(n), dpPairs)
    dpa.io.in_b(n) := tileWords

    val selectedU8 = Mux(calcUsesMXFP8ScaleD1,
      bScaleTile.io.data(n)(0), identityScaleExp)
    dpa.io.in_u8_scale_b(n) := ShiftRegister(selectedU8,
      4 + spatialDelay, identityScaleExp, true.B)
    for (p <- 0 until dpPairs) {
      val selectedU4 = Mux(calcUsesMXFP4ScaleD1,
        bScaleTile.io.data(n)(p / 2), identityScaleExp)
      dpa.io.in_scale_b(n)(p) := ShiftRegister(selectedU4,
        spatialDelay, identityScaleExp, true.B)
    }
  }

  chisel3.assert(!computeValid ||
    !(calcUsesMXFP8ScaleD1 || calcUsesMXFP4ScaleD1) ||
    (aScaleTile.io.readReady && bScaleTile.io.readReady),
    "Scaled Calc reached DPArray before companion ScaleRegister data was ready.")
  chisel3.assert(!computeValid || calcModeSupportedD1,
    "MatExec received a datatype unsupported by the DPUnit path.")
  chisel3.assert(!(realWriteback && dummyWriteback),
    "realWriteback and dummyWriteback must be mutually exclusive.")
  chisel3.assert(!dummyWriteback || !computeValid,
    "A dummy collector token must not launch a real computation.")

  // -------------------------------------------------------------------------
  // Systolic collector: align the naturally-late second column and stream one
  // 4x8 row block directly into MatPostProcess.
  // -------------------------------------------------------------------------
  val col0Converted = Wire(Vec(dpBlockM, Vec(dpBlockN, MatInnerSingedFP(params))))
  for (r <- 0 until dpBlockM; n <- 0 until dpBlockN) {
    col0Converted(r)(n) := dpOutToMatInner(dpa.io.out_exp(0)(r)(n), dpa.io.out_frac(0)(r)(n))
  }
  val col0Data = RegNext(col0Converted)
  val col0Valid = RegNext(dpa.io.out_valid(0), 0.U.asTypeOf(dpa.io.out_valid(0)))
  val col0Transmit = RegNext(dpa.io.out_transmit_valid(0), false.B)
  val columnsTransmit = col0Transmit && dpa.io.out_transmit_valid(1)

  chisel3.assert(col0Transmit === dpa.io.out_transmit_valid(1),
    "The systolic collector columns did not align after one-cycle compensation.")

  private val physicalBlocksPerCohort = dpTileRows * params.countCTile
  val physicalBlockIdx = RegInit(0.U(log2Ceil(physicalBlocksPerCohort).W))
  val cSlotOut = physicalBlockIdx(params.log2CountCTile - 1, 0)
  val rowGroup = (dpTileRows - 1).U -
    (physicalBlockIdx >> params.log2CountCTile)
  val rowBaseOut = (rowGroup << log2Ceil(dpBlockM))(log2Ceil(params.cM) - 1, 0)
  val drainMask = Mux(collectorMaskQ.io.deq.valid, collectorMaskQ.io.deq.bits, 0.U)
  val expectedRealBlock = drainMask(cSlotOut)
  val physicalCohortLast = physicalBlockIdx === (physicalBlocksPerCohort - 1).U

  collectorMaskQ.io.deq.ready := columnsTransmit && physicalCohortLast
  when(columnsTransmit) {
    chisel3.assert(collectorMaskQ.io.deq.valid,
      "Systolic collector produced a row block without cohort metadata.")
    when(physicalCohortLast) {
      physicalBlockIdx := 0.U
    }.otherwise {
      physicalBlockIdx := physicalBlockIdx + 1.U
    }
  }

  val alignedValid = Wire(Vec(dpBlockM, Vec(params.cN, Bool())))
  for (r <- 0 until dpBlockM) {
    for (n <- 0 until params.cN) {
      val tileCol = n / dpBlockN
      val localCol = n % dpBlockN
      if (tileCol == 0) {
        io.result.bits.data(r)(n) := col0Data(r)(localCol)
        alignedValid(r)(n) := col0Valid(r)(localCol)
      } else {
        io.result.bits.data(r)(n) := dpOutToMatInner(
          dpa.io.out_exp(tileCol)(r)(localCol), dpa.io.out_frac(tileCol)(r)(localCol))
        alignedValid(r)(n) := dpa.io.out_valid(tileCol)(r)(localCol)
      }
    }
  }
  io.result.bits.rowBase := rowBaseOut
  io.result.bits.cSlot := cSlotOut
  io.result.bits.lastInGroup := !(drainMask >> (cSlotOut +& 1.U)).orR
  io.result.valid := columnsTransmit && expectedRealBlock

  val allPayloadValid = alignedValid.flatten.reduce(_ && _)
  val anyPayloadValid = alignedValid.flatten.reduce(_ || _)
  when(columnsTransmit) {
    when(expectedRealBlock) {
      chisel3.assert(allPayloadValid,
        "A real collector row block contained invalid DP results.")
    }.otherwise {
      chisel3.assert(!anyPayloadValid,
        "A dummy collector row block leaked a stale DP result.")
    }
  }

  val realBlockCount = RegInit(0.U(log2Ceil(physicalBlocksPerCohort + 1).W))
  when(columnsTransmit) {
    val realBlockCountNext = realBlockCount + expectedRealBlock.asUInt
    when(physicalCohortLast) {
      chisel3.assert(realBlockCountNext === PopCount(drainMask) * dpTileRows.U,
        "Collector emitted the wrong number of real row blocks.")
      realBlockCount := 0.U
    }.otherwise {
      realBlockCount := realBlockCountNext
    }
  }
}

object MatExec extends App {
  ChiselStage.emitSystemVerilog(
    new MatExec(MatParams(
      sM = 2, sN = 2, sK = 16
    )),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/MatExec"
    )
  )
}
