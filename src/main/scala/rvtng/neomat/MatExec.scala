package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import rvtng.fpmath.DPArray.DPArray
import rvtng.fpmath.signedFP.SignedFP
import rvtng.utils.genPipe
import rvtng.utils.RVTPerfPlacer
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
  val stride = UInt(params.addrWidth.W)
  val swizzle = UInt(24.W)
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
  val dataType = UInt(NeoMatDataType.width.W)
  val wideK = Bool()
  val last = Bool()
  val zeroPad = new ConvAZeroPadMask(params)
}

class MatInnerTileChannelReadResp(params: MatParams, regIdWidth: Int, posWidth: Int) extends Bundle {
  val valid = Bool()
  val regId = UInt(regIdWidth.W)
  val position = UInt(posWidth.W) // 一个 Tile Register Fetch 请求，可能会切分为多个 transaction 去执行，此时用 position 区别。
  val dataType = UInt(NeoMatDataType.width.W)
  val wideK = Bool()
  val zeroPad = new ConvAZeroPadMask(params)
  val last = Bool()
  val data = Vec(params.channelWidth, UInt(8.W))
}

class MatInnerTileWriteReq(params: MatParams) extends Bundle {
  val addr = UInt(params.addrWidth.W)
  val swizzle = UInt(24.W)
  val last = Bool()
  val data = Vec(params.channelWidth, UInt(8.W))
}

class MatInnerTileChannelWriteResp extends Bundle {
  val valid = Bool()
  val last = Bool()
}

// 该模块作为执行后段，接收来自前端发来的 load / calc 指令，完成矩阵乘法运算并将结果流式输出给 PE 做后处理。
class MatExec(params: MatParams) extends Module {
  val aTileSize = params.cM * params.cK
  val bTileSize = params.cN * params.cK
  val aTransactionCount = (aTileSize * 2 + (params.busChannel * params.channelWidth) - 1) / (params.busChannel * params.channelWidth)
  val log2ATransactionCount = log2Ceil(aTransactionCount)
  val bTransactionCount = (bTileSize * 2 + (params.busChannel * params.channelWidth) - 1) / (params.busChannel * params.channelWidth)
  val log2BTransactionCount = log2Ceil(bTransactionCount)
  val aScaleTransactionCount = params.sM * params.cM * 2
  val log2AScaleTransactionCount = math.max(1, log2Ceil(aScaleTransactionCount))
  val bScaleTransactionCount = params.sN * params.cN * 2
  val log2BScaleTransactionCount = math.max(1, log2Ceil(bScaleTransactionCount))
  val io = IO(new Bundle {
    val ldA = Flipped(Decoupled(new DPALoadCmd(params, params.log2CountATile)))
    val ldAAck = Output(Bool())
    val ldARelease = Output(Bool())
    val ldB = Flipped(Decoupled(new DPALoadCmd(params, params.log2CountBTile)))
    val ldBAck = Output(Bool())
    val ldBRelease = Output(Bool())
    val calc = Flipped(Decoupled(new DPACalcCmd(params)))

    // 结果流式输出
    val result = Decoupled(Vec(params.cM * params.cN, MatInnerSingedFP(params)))

    // 简化总线接口
    val busAReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountATile, log2ATransactionCount))
    val busBReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountBTile, log2BTransactionCount))
    val busAScaleReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountATile, log2AScaleTransactionCount))
    val busBScaleReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountBTile, log2BScaleTransactionCount))
    val busAResp = Input(Vec(params.busChannel, new MatInnerTileChannelReadResp(params, params.log2CountATile, log2ATransactionCount)))
    val busBResp = Input(Vec(params.busChannel, new MatInnerTileChannelReadResp(params, params.log2CountBTile, log2BTransactionCount)))
    val busAScaleResp = Input(Vec(params.busChannel, new MatInnerTileChannelReadResp(params, params.log2CountATile, log2AScaleTransactionCount)))
    val busBScaleResp = Input(Vec(params.busChannel, new MatInnerTileChannelReadResp(params, params.log2CountBTile, log2BScaleTransactionCount)))
    val busAAck = Input(Bool())
    val busBAck = Input(Bool())
    val busAScaleAck = Input(Bool())
    val busBScaleAck = Input(Bool())
    val flushScale = Input(Bool())
    val scaleQuiescent = Output(Bool())
  })

  // BUS 2B View
  val busDataA_2B = VecInit(io.busAResp.map(_.data)).asTypeOf(Vec(params.busChannel, Vec(params.channelWidth / 2, UInt(16.W))))
  val busDataB_2B = VecInit(io.busBResp.map(_.data)).asTypeOf(Vec(params.busChannel, Vec(params.channelWidth / 2, UInt(16.W))))
  dontTouch(busDataA_2B)
  dontTouch(busDataB_2B)

  private val dpPairs = 8
  private val dpCtrls = dpPairs * 2
  private val dpFracWidth = 32
  private val dpSumWidth = dpFracWidth + log2Ceil(dpCtrls)
  private val dpLatency = 7
  // Protect DPUnit's internal C-bank RAW hazard, not the full result latency.
  // A calc command reaches DPUnit input one cycle after fire, reads acc_reg at
  // DPUnit s4 and writes it back at s6; with 4 round-robin C banks this must
  // only block the same regC for the next three accepted calc commands.
  private val cHazardDepth = 3
  require(params.countCTile <= 4, "The new DPUnit accumulator exposes 4 C banks.")
  require(params.cK == 32,
    "MatExec DPUnit input packing expects a 32B base K group; FP4 uses wideData as two consecutive groups.")
  require(params.channelWidth == params.cK,
    "MatExec tile payload path expects one K group per bus channel.")

  val dpa = Module(new DPArray(
    rows = params.cM,
    cols = params.cN,
    nPairs = dpPairs,
    fracWidth = dpFracWidth
  ))

  // Tile Register
  val aTile = Module(new MatTileRegisters(params, params.log2CountATile, aTileSize))
  MbistPipeline.PlaceMbistPipeline(2, "A", true)
  val bTile = Module(new MatTileRegisters(params, params.log2CountBTile, bTileSize))
  MbistPipeline.PlaceMbistPipeline(2, "B", true)
  MbistPipeline.PlaceMbistPipeline(3, "Mat", true)
  val aScaleTile = Module(new MatScaleRegisters(params, params.log2CountATile, params.cM, isA = true))
  val bScaleTile = Module(new MatScaleRegisters(params, params.log2CountBTile, params.cN, isA = false))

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

  // Tile Command Interface
  val aNeedScaleQ = Module(new Queue(Bool(), params.countATile + 1, hasFlush = true))
  val aAckCountWidth = log2Ceil(params.countATile + 3)
  val aPayloadDoneCount = RegInit(0.U(aAckCountWidth.W))
  val aScaleDoneCount = RegInit(0.U(aAckCountWidth.W))
  val aPayloadInflightCount = RegInit(0.U(aAckCountWidth.W))
  val aPayloadDrainCount = RegInit(0.U(aAckCountWidth.W))
  val aPayloadDraining = aPayloadDrainCount =/= 0.U
  aNeedScaleQ.io.flush.get := io.flushScale
  val aCmdReady = !io.flushScale && !aPayloadDraining &&
    aTile.io.cmdIn.ready && aScaleTile.io.cmdIn.ready && aNeedScaleQ.io.enq.ready
  val aCmdFire = io.ldA.valid && aCmdReady
  io.ldA.ready := aCmdReady
  aTile.io.cmdIn.valid := aCmdFire
  aTile.io.cmdIn.bits := io.ldA.bits
  aScaleTile.io.cmdIn.valid := aCmdFire
  aScaleTile.io.cmdIn.bits := io.ldA.bits
  aNeedScaleQ.io.enq.valid := aCmdFire
  aNeedScaleQ.io.enq.bits := io.ldA.bits.scale.enable
  val aPayloadAckLive = aTile.io.ack && !io.flushScale && !aPayloadDraining &&
    aPayloadInflightCount =/= 0.U
  val aPayloadAvail = aPayloadDoneCount + aPayloadAckLive.asUInt
  val aScaleCompletionCount = aScaleTile.io.localAck.asUInt
  val aScaleAvailWide = aScaleDoneCount +& aScaleCompletionCount
  val aAckComplete = !io.flushScale &&
    aNeedScaleQ.io.deq.valid &&
    (aPayloadAvail =/= 0.U) &&
    (!aNeedScaleQ.io.deq.bits || aScaleAvailWide =/= 0.U)
  aNeedScaleQ.io.deq.ready := aAckComplete
  val aScaleNext = aScaleAvailWide - (aAckComplete && aNeedScaleQ.io.deq.bits).asUInt
  val aPayloadDrainAck = aTile.io.ack && aPayloadDraining
  val aPayloadDrainNext = aPayloadDrainCount - aPayloadDrainAck.asUInt
  val aPayloadInflightNext = aPayloadInflightCount + aCmdFire.asUInt - aPayloadAckLive.asUInt
  when(io.flushScale) {
    val aPayloadFlushAck = aTile.io.ack && !aPayloadDraining && aPayloadInflightCount =/= 0.U
    val aPayloadFlushOutstanding = aPayloadInflightCount - aPayloadFlushAck.asUInt
    aPayloadDoneCount := 0.U
    aScaleDoneCount := 0.U
    aPayloadInflightCount := 0.U
    aPayloadDrainCount := Mux(aPayloadDraining, aPayloadDrainNext, aPayloadFlushOutstanding)
  }.otherwise {
    aPayloadDoneCount := aPayloadAvail - aAckComplete.asUInt
    aScaleDoneCount := aScaleNext(aScaleDoneCount.getWidth - 1, 0)
    aPayloadInflightCount := Mux(aPayloadDraining, 0.U, aPayloadInflightNext)
    aPayloadDrainCount := Mux(aPayloadDraining, aPayloadDrainNext, aPayloadDrainCount)
  }
  io.ldAAck := aAckComplete

  val aTileReq = Wire(Decoupled(new MatTileReadReq(params, params.log2CountATile, log2ATransactionCount)))
  aTile.io.busReq <> aTileReq
  io.busAReq.valid := aTileReq.valid
  aTileReq.ready := io.busAReq.ready
  io.busAReq.bits.regId := aTileReq.bits.regId
  io.busAReq.bits.position := aTileReq.bits.position
  io.busAReq.bits.addr := aTileReq.bits.addr
  io.busAReq.bits.stride := aTileReq.bits.stride
  io.busAReq.bits.swizzle := aTileReq.bits.swizzle
  io.busAReq.bits.portMask := Fill(params.busChannel, 1.U(1.W))
  io.busAReq.bits.byteMode := false.B
  io.busAReq.bits.dataType := aTileReq.bits.dataType
  io.busAReq.bits.wideK := aTileReq.bits.wideK
  io.busAReq.bits.zeroPad := aTileReq.bits.zeroPad
  io.busAReq.bits.last := aTileReq.bits.last
  aTile.io.busResp := io.busAResp
  aScaleTile.io.flush := io.flushScale
  aScaleTile.io.release := io.calc.fire & io.calc.bits.releaseA
  io.busAScaleReq.valid := aScaleTile.io.busReq.valid
  aScaleTile.io.busReq.ready := io.busAScaleReq.ready
  io.busAScaleReq.bits.regId := aScaleTile.io.busReq.bits.regId
  io.busAScaleReq.bits.position := aScaleTile.io.busReq.bits.position
  io.busAScaleReq.bits.addr := aScaleTile.io.busReq.bits.addr
  io.busAScaleReq.bits.stride := aScaleTile.io.busReq.bits.stride
  io.busAScaleReq.bits.swizzle := aScaleTile.io.busReq.bits.swizzle
  io.busAScaleReq.bits.portMask := aScaleTile.io.busReq.bits.portMask
  io.busAScaleReq.bits.byteMode := aScaleTile.io.busReq.bits.byteMode
  io.busAScaleReq.bits.dataType := aScaleTile.io.busReq.bits.dataType
  io.busAScaleReq.bits.wideK := aScaleTile.io.busReq.bits.wideK
  io.busAScaleReq.bits.zeroPad := aScaleTile.io.busReq.bits.zeroPad
  io.busAScaleReq.bits.last := aScaleTile.io.busReq.bits.last
  aScaleTile.io.busResp := io.busAScaleResp

  val bNeedScaleQ = Module(new Queue(Bool(), params.countBTile + 1, hasFlush = true))
  val bAckCountWidth = log2Ceil(params.countBTile + 3)
  val bPayloadDoneCount = RegInit(0.U(bAckCountWidth.W))
  val bScaleDoneCount = RegInit(0.U(bAckCountWidth.W))
  val bPayloadInflightCount = RegInit(0.U(bAckCountWidth.W))
  val bPayloadDrainCount = RegInit(0.U(bAckCountWidth.W))
  val bPayloadDraining = bPayloadDrainCount =/= 0.U
  bNeedScaleQ.io.flush.get := io.flushScale
  val bCmdReady = !io.flushScale && !bPayloadDraining &&
    bTile.io.cmdIn.ready && bScaleTile.io.cmdIn.ready && bNeedScaleQ.io.enq.ready
  val bCmdFire = io.ldB.valid && bCmdReady
  io.ldB.ready := bCmdReady
  bTile.io.cmdIn.valid := bCmdFire
  bTile.io.cmdIn.bits := io.ldB.bits
  bScaleTile.io.cmdIn.valid := bCmdFire
  bScaleTile.io.cmdIn.bits := io.ldB.bits
  bNeedScaleQ.io.enq.valid := bCmdFire
  bNeedScaleQ.io.enq.bits := io.ldB.bits.scale.enable
  val bPayloadAckLive = bTile.io.ack && !io.flushScale && !bPayloadDraining &&
    bPayloadInflightCount =/= 0.U
  val bPayloadAvail = bPayloadDoneCount + bPayloadAckLive.asUInt
  val bScaleCompletionCount = bScaleTile.io.localAck.asUInt
  val bScaleAvailWide = bScaleDoneCount +& bScaleCompletionCount
  val bAckComplete = !io.flushScale &&
    bNeedScaleQ.io.deq.valid &&
    (bPayloadAvail =/= 0.U) &&
    (!bNeedScaleQ.io.deq.bits || bScaleAvailWide =/= 0.U)
  bNeedScaleQ.io.deq.ready := bAckComplete
  val bScaleNext = bScaleAvailWide - (bAckComplete && bNeedScaleQ.io.deq.bits).asUInt
  val bPayloadDrainAck = bTile.io.ack && bPayloadDraining
  val bPayloadDrainNext = bPayloadDrainCount - bPayloadDrainAck.asUInt
  val bPayloadInflightNext = bPayloadInflightCount + bCmdFire.asUInt - bPayloadAckLive.asUInt
  when(io.flushScale) {
    val bPayloadFlushAck = bTile.io.ack && !bPayloadDraining && bPayloadInflightCount =/= 0.U
    val bPayloadFlushOutstanding = bPayloadInflightCount - bPayloadFlushAck.asUInt
    bPayloadDoneCount := 0.U
    bScaleDoneCount := 0.U
    bPayloadInflightCount := 0.U
    bPayloadDrainCount := Mux(bPayloadDraining, bPayloadDrainNext, bPayloadFlushOutstanding)
  }.otherwise {
    bPayloadDoneCount := bPayloadAvail - bAckComplete.asUInt
    bScaleDoneCount := bScaleNext(bScaleDoneCount.getWidth - 1, 0)
    bPayloadInflightCount := Mux(bPayloadDraining, 0.U, bPayloadInflightNext)
    bPayloadDrainCount := Mux(bPayloadDraining, bPayloadDrainNext, bPayloadDrainCount)
  }
  io.ldBAck := bAckComplete

  val bTileReq = Wire(Decoupled(new MatTileReadReq(params, params.log2CountBTile, log2BTransactionCount)))
  bTile.io.busReq <> bTileReq
  io.busBReq.valid := bTileReq.valid
  bTileReq.ready := io.busBReq.ready
  io.busBReq.bits.regId := bTileReq.bits.regId
  io.busBReq.bits.position := bTileReq.bits.position
  io.busBReq.bits.addr := bTileReq.bits.addr
  io.busBReq.bits.stride := bTileReq.bits.stride
  io.busBReq.bits.swizzle := bTileReq.bits.swizzle
  io.busBReq.bits.portMask := Fill(params.busChannel, 1.U(1.W))
  io.busBReq.bits.byteMode := false.B
  io.busBReq.bits.dataType := bTileReq.bits.dataType
  io.busBReq.bits.wideK := bTileReq.bits.wideK
  io.busBReq.bits.zeroPad := bTileReq.bits.zeroPad
  io.busBReq.bits.last := bTileReq.bits.last
  bTile.io.busResp := io.busBResp
  bScaleTile.io.flush := io.flushScale
  bScaleTile.io.release := io.calc.fire & io.calc.bits.releaseB
  io.busBScaleReq.valid := bScaleTile.io.busReq.valid
  bScaleTile.io.busReq.ready := io.busBScaleReq.ready
  io.busBScaleReq.bits.regId := bScaleTile.io.busReq.bits.regId
  io.busBScaleReq.bits.position := bScaleTile.io.busReq.bits.position
  io.busBScaleReq.bits.addr := bScaleTile.io.busReq.bits.addr
  io.busBScaleReq.bits.stride := bScaleTile.io.busReq.bits.stride
  io.busBScaleReq.bits.swizzle := bScaleTile.io.busReq.bits.swizzle
  io.busBScaleReq.bits.portMask := bScaleTile.io.busReq.bits.portMask
  io.busBScaleReq.bits.byteMode := bScaleTile.io.busReq.bits.byteMode
  io.busBScaleReq.bits.dataType := bScaleTile.io.busReq.bits.dataType
  io.busBScaleReq.bits.wideK := bScaleTile.io.busReq.bits.wideK
  io.busBScaleReq.bits.zeroPad := bScaleTile.io.busReq.bits.zeroPad
  io.busBScaleReq.bits.last := bScaleTile.io.busReq.bits.last
  bScaleTile.io.busResp := io.busBScaleResp
  aScaleTile.io.re := io.calc.fire
  aScaleTile.io.regId := io.calc.bits.scaleASlot
  bScaleTile.io.re := io.calc.fire
  bScaleTile.io.regId := io.calc.bits.scaleBSlot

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

  // 时序模块，硬流水处理 TileRegister 同步读和 DPUnit 输出。
  val calcCmdD1 = RegEnable(io.calc.bits, io.calc.fire)
  val calcFireD1 = RegNext(io.calc.fire, false.B)
  val delayedCmd = genPipe(calcCmdD1, dpLatency)
  val calcValidPipe = genPipe(calcFireD1, dpLatency)

  // Calc Handshake
  class CRegPipeEntry extends Bundle {
    val valid = Bool()
    val regId = UInt(params.log2CountCTile.W)
  }
  val cRegPipe = RegInit(VecInit(Seq.fill(cHazardDepth)(0.U.asTypeOf(new CRegPipeEntry))))
  cRegPipe.foldLeft({
    val initV = Wire(cRegPipe(0).cloneType)
    initV.valid := io.calc.fire
    initV.regId := io.calc.bits.regC
    initV
  })((l, r) => {
    r := l
    r
  })

  // Note: prevent C data raw hazard.
  io.calc.ready := !VecInit(cRegPipe.map(iter => {
    iter.valid & (iter.regId === io.calc.bits.regC)
  })).reduceTree(_ | _)
  val calcPipeBusy = calcFireD1 || calcValidPipe.asUInt.orR ||
    VecInit(cRegPipe.map(_.valid)).asUInt.orR

  // Early Release of Tile
  io.ldARelease := io.calc.fire & io.calc.bits.releaseA
  io.ldBRelease := io.calc.fire & io.calc.bits.releaseB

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

  dpa.io.in_valid := calcFireD1 && calcModeSupportedD1
  dpa.io.in_mode_tf32 := calcModeTF32D1
  dpa.io.in_mode_fp14 := calcModeFP14D1
  dpa.io.in_mode_fp4 := calcModeFP4D1
  dpa.io.in_mode_int4 := calcModeINT4D1
  dpa.io.in_acc_idx := calcCmdD1.regC.pad(2)(1, 0)
  dpa.io.in_acc_clear := calcCmdD1.clear
  RVTPerfPlacer("matExecEvent", dpa.io.in_valid)

  val calcUsesMXFP8ScaleD1 = NeoMatDataType.isMXFP8E4M3(calcDataTypeD1)
  val calcUsesMXFP4ScaleD1 = NeoMatDataType.isMXFP4(calcDataTypeD1)
  val identityScaleExp = 0.S(9.W)
  for (m <- 0 until params.cM) {
    val u8ScaleExp = Mux(calcUsesMXFP8ScaleD1, aScaleTile.io.data(m), identityScaleExp)
    val u4ScaleExp = Mux(calcUsesMXFP4ScaleD1, aScaleTile.io.data(m), identityScaleExp)
    val tileWords = MatOperandPacker.wordsFromStorageBytes(aTileWideBytes(m), dpPairs)
    dpa.io.in_a(m) := tileWords
    dpa.io.in_u8_scale_a(m) := ShiftRegister(u8ScaleExp, 4)
    for (p <- 0 until dpPairs) {
      dpa.io.in_u4_scale_a(m)(p) := u4ScaleExp
    }
  }
  for (n <- 0 until params.cN) {
    val u8ScaleExp = Mux(calcUsesMXFP8ScaleD1, bScaleTile.io.data(n), identityScaleExp)
    val u4ScaleExp = Mux(calcUsesMXFP4ScaleD1, bScaleTile.io.data(n), identityScaleExp)
    val tileWords = MatOperandPacker.wordsFromStorageBytes(bTileWideBytes(n), dpPairs)
    dpa.io.in_b(n) := tileWords
    dpa.io.in_u8_scale_b(n) := ShiftRegister(u8ScaleExp, 4)
    for (p <- 0 until dpPairs) {
      dpa.io.in_u4_scale_b(n)(p) := u4ScaleExp
    }
  }

  chisel3.assert(!calcFireD1 || calcModeSupportedD1,
    "MatExec received a datatype unsupported by the new DPUnit path.")

  val dpaOut = Wire(Vec(params.cM * params.cN, MatInnerSingedFP(params)))
  for (m <- 0 until params.cM) {
    for (n <- 0 until params.cN) {
      dpaOut(m * params.cN + n) := dpOutToMatInner(dpa.io.out_exp(m)(n), dpa.io.out_frac(m)(n))
    }
  }

  val resultValid = dpa.io.out_valid(0)(0) & delayedCmd(dpLatency).writeback
  io.result.valid := resultValid
  io.result.bits := dpaOut

  chisel3.assert(!(io.result.valid & !io.result.ready))

  val aCmdPathIdle = !io.ldA.valid && !aNeedScaleQ.io.deq.valid &&
    aPayloadDoneCount === 0.U && aScaleDoneCount === 0.U &&
    aPayloadInflightCount === 0.U && !aPayloadDraining && aScaleTile.io.idle
  val bCmdPathIdle = !io.ldB.valid && !bNeedScaleQ.io.deq.valid &&
    bPayloadDoneCount === 0.U && bScaleDoneCount === 0.U &&
    bPayloadInflightCount === 0.U && !bPayloadDraining && bScaleTile.io.idle
  io.scaleQuiescent := aCmdPathIdle && bCmdPathIdle && !io.calc.valid &&
    !calcPipeBusy && !resultValid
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
