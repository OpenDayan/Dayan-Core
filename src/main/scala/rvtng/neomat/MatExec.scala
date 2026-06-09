package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import rvtng.fpmath.DPArray.{FP8BF16FusedDPArray, U8m2n2k1U4m2n2k2Mul, U8k1U4k2MulAsic}
import rvtng.fpmath.signedFP.SignedFP
import rvtng.utils.genPipe
import rvtng.utils.RVTPerfPlacer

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
  val last = Bool() // 最后一个请求
}

// Tile Register 和 MatExec 之间的内部读取请求，添加 padding 信号
class MatTileReadReq(params: MatParams, regIdWidth: Int, posWidth: Int) extends Bundle {
  val regId = UInt(regIdWidth.W)
  val position = UInt(posWidth.W)
  val addr = UInt(params.addrWidth.W)
  val stride = UInt(params.addrWidth.W)
  val swizzle = UInt(24.W)
  val last = Bool()
  val zeroPad = new ConvAZeroPadMask(params)
}

class MatInnerTileChannelReadResp(params: MatParams, regIdWidth: Int, posWidth: Int) extends Bundle {
  val valid = Bool()
  val regId = UInt(regIdWidth.W)
  val position = UInt(posWidth.W) // 一个 Tile Register Fetch 请求，可能会切分为多个 transaction 去执行，此时用 position 区别。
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
  val aTransactionCount = (aTileSize + (params.busChannel * params.channelWidth) - 1) / (params.busChannel * params.channelWidth)
  val log2ATransactionCount = log2Ceil(aTransactionCount)
  val bTransactionCount = (bTileSize + (params.busChannel * params.channelWidth) - 1) / (params.busChannel * params.channelWidth)
  val log2BTransactionCount = log2Ceil(bTransactionCount)
  val aScaleTransactionCount = (params.cM + params.busChannel - 1) / params.busChannel
  val log2AScaleTransactionCount = math.max(1, log2Ceil(aScaleTransactionCount))
  val bScaleTransactionCount = (params.cN + params.busChannel - 1) / params.busChannel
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
  })

  // BUS 2B View
  val busDataA_2B = VecInit(io.busAResp.map(_.data)).asTypeOf(Vec(params.busChannel, Vec(params.channelWidth / 2, UInt(16.W))))
  val busDataB_2B = VecInit(io.busBResp.map(_.data)).asTypeOf(Vec(params.busChannel, Vec(params.channelWidth / 2, UInt(16.W))))
  dontTouch(busDataA_2B)
  dontTouch(busDataB_2B)

  // TODO0: ADD ASIC Compile Options
  // TODO: Use Systolic Array like structure here.
  val dpa = Module(new FP8BF16FusedDPArray(
    // (tM, tN, tK) => new U8m2n2k1U4m2n2k2Mul(tM, tN, tK),
    (tM, tN, tK) => {
      if(params.implTarget == "FPGA" || params.implTarget == "EMU") {
        new U8m2n2k1U4m2n2k2Mul(tM, tN, tK)
      } else {
        new U8k1U4k2MulAsic(tM, tN, tK)
      }
    },
    tM = 2, tN = 2, tK = 2,
    M = params.cM, N = params.cN, K = params.cK, sK = params.cK, // Note: sK is deperated for now.
    wE = params.wE, wF = params.wF,
    debugFP32Output = true, enableStickBit = false, wMul = 17
  ))

  // Tile Register
  val aTile = Module(new MatTileRegisters(params, params.log2CountATile, aTileSize))
  val bTile = Module(new MatTileRegisters(params, params.log2CountBTile, bTileSize))
  val aScaleTile = Module(new MatScaleRegisters(params, params.log2CountATile, params.cM))
  val bScaleTile = Module(new MatScaleRegisters(params, params.log2CountBTile, params.cN))

  // Tile View
  val aTileFP8 = aTile.io.data.asTypeOf(Vec(params.cM, Vec(params.cK, UInt(8.W))))
  val bTileFP8 = bTile.io.data.asTypeOf(Vec(params.cN, Vec(params.cK, UInt(8.W))))
  val aTileBF16 = aTile.io.data.asTypeOf(Vec(params.cM, Vec(params.cK / 2, UInt(16.W))))
  val bTileBF16 = bTile.io.data.asTypeOf(Vec(params.cN, Vec(params.cK / 2, UInt(16.W))))
  dontTouch(aTileFP8)
  dontTouch(bTileFP8)
  dontTouch(aTileBF16)
  dontTouch(bTileBF16)

  // Tile Command Interface
  val aNeedScaleQ = Module(new Queue(Bool(), params.countATile + 1))
  val aPayloadDoneCount = RegInit(0.U(log2Ceil(params.countATile + 3).W))
  val aScaleDoneCount = RegInit(0.U(log2Ceil(params.countATile + 3).W))
  val aCmdReady = aTile.io.cmdIn.ready && aScaleTile.io.cmdIn.ready && aNeedScaleQ.io.enq.ready
  val aCmdFire = io.ldA.valid && aCmdReady
  io.ldA.ready := aCmdReady
  aTile.io.cmdIn.valid := aCmdFire
  aTile.io.cmdIn.bits := io.ldA.bits
  aScaleTile.io.cmdIn.valid := aCmdFire
  aScaleTile.io.cmdIn.bits := io.ldA.bits
  aNeedScaleQ.io.enq.valid := aCmdFire
  aNeedScaleQ.io.enq.bits := io.ldA.bits.scale.enable
  val aPayloadAvail = aPayloadDoneCount + io.busAAck.asUInt
  val aScaleAvail = aScaleDoneCount + (io.busAScaleAck || aScaleTile.io.localAck).asUInt
  val aAckComplete = aNeedScaleQ.io.deq.valid &&
    (aPayloadAvail =/= 0.U) &&
    (!aNeedScaleQ.io.deq.bits || aScaleAvail =/= 0.U)
  aNeedScaleQ.io.deq.ready := aAckComplete
  aPayloadDoneCount := aPayloadAvail - aAckComplete.asUInt
  aScaleDoneCount := aScaleAvail - (aAckComplete && aNeedScaleQ.io.deq.bits).asUInt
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
  io.busAReq.bits.last := aTileReq.bits.last
  aTile.io.busResp := io.busAResp
  aScaleTile.io.flush := io.flushScale
  io.busAScaleReq.valid := aScaleTile.io.busReq.valid
  aScaleTile.io.busReq.ready := io.busAScaleReq.ready
  io.busAScaleReq.bits.regId := aScaleTile.io.busReq.bits.regId
  io.busAScaleReq.bits.position := aScaleTile.io.busReq.bits.position
  io.busAScaleReq.bits.addr := aScaleTile.io.busReq.bits.addr
  io.busAScaleReq.bits.stride := aScaleTile.io.busReq.bits.stride
  io.busAScaleReq.bits.swizzle := aScaleTile.io.busReq.bits.swizzle
  io.busAScaleReq.bits.portMask := aScaleTile.io.busReq.bits.portMask
  io.busAScaleReq.bits.byteMode := aScaleTile.io.busReq.bits.byteMode
  io.busAScaleReq.bits.last := aScaleTile.io.busReq.bits.last
  aScaleTile.io.busResp := io.busAScaleResp

  val bNeedScaleQ = Module(new Queue(Bool(), params.countBTile + 1))
  val bPayloadDoneCount = RegInit(0.U(log2Ceil(params.countBTile + 3).W))
  val bScaleDoneCount = RegInit(0.U(log2Ceil(params.countBTile + 3).W))
  val bCmdReady = bTile.io.cmdIn.ready && bScaleTile.io.cmdIn.ready && bNeedScaleQ.io.enq.ready
  val bCmdFire = io.ldB.valid && bCmdReady
  io.ldB.ready := bCmdReady
  bTile.io.cmdIn.valid := bCmdFire
  bTile.io.cmdIn.bits := io.ldB.bits
  bScaleTile.io.cmdIn.valid := bCmdFire
  bScaleTile.io.cmdIn.bits := io.ldB.bits
  bNeedScaleQ.io.enq.valid := bCmdFire
  bNeedScaleQ.io.enq.bits := io.ldB.bits.scale.enable
  val bPayloadAvail = bPayloadDoneCount + io.busBAck.asUInt
  val bScaleAvail = bScaleDoneCount + (io.busBScaleAck || bScaleTile.io.localAck).asUInt
  val bAckComplete = bNeedScaleQ.io.deq.valid &&
    (bPayloadAvail =/= 0.U) &&
    (!bNeedScaleQ.io.deq.bits || bScaleAvail =/= 0.U)
  bNeedScaleQ.io.deq.ready := bAckComplete
  bPayloadDoneCount := bPayloadAvail - bAckComplete.asUInt
  bScaleDoneCount := bScaleAvail - (bAckComplete && bNeedScaleQ.io.deq.bits).asUInt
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
  io.busBReq.bits.last := bTileReq.bits.last
  bTile.io.busResp := io.busBResp
  bScaleTile.io.flush := io.flushScale
  io.busBScaleReq.valid := bScaleTile.io.busReq.valid
  bScaleTile.io.busReq.ready := io.busBScaleReq.ready
  io.busBScaleReq.bits.regId := bScaleTile.io.busReq.bits.regId
  io.busBScaleReq.bits.position := bScaleTile.io.busReq.bits.position
  io.busBScaleReq.bits.addr := bScaleTile.io.busReq.bits.addr
  io.busBScaleReq.bits.stride := bScaleTile.io.busReq.bits.stride
  io.busBScaleReq.bits.swizzle := bScaleTile.io.busReq.bits.swizzle
  io.busBScaleReq.bits.portMask := bScaleTile.io.busReq.bits.portMask
  io.busBScaleReq.bits.byteMode := bScaleTile.io.busReq.bits.byteMode
  io.busBScaleReq.bits.last := bScaleTile.io.busReq.bits.last
  bScaleTile.io.busResp := io.busBScaleResp
  aScaleTile.io.re := io.calc.fire
  aScaleTile.io.regId := io.calc.bits.regA
  bScaleTile.io.re := io.calc.fire
  bScaleTile.io.regId := io.calc.bits.regB

  // 时序模块，硬流水处理 r0 及 cout 的输出问题
  val delayedVld = genPipe(io.calc.fire, dpa.r0Latency + 3)
  val delayedCmd = genPipe(io.calc.bits, dpa.r0Latency + 3)
  val calcCmdD1 = RegEnable(io.calc.bits, io.calc.fire)
  val calcFireD1 = RegNext(io.calc.fire, false.B)

  // Calc Handshake
  val cRegPipe = Reg(Vec(3, new Bundle {
    val valid = Bool()
    val regId = UInt(params.log2CountCTile.W)
  }))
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

  // Early Release of Tile
  io.ldARelease := io.calc.fire & io.calc.bits.releaseA
  io.ldBRelease := io.calc.fire & io.calc.bits.releaseB

  dpa.valid := calcFireD1
  RVTPerfPlacer("matExecEvent", dpa.valid)
  dpa.bf16 := calcCmdD1.bf16
  aTile.io.re := io.calc.fire
  bTile.io.re := io.calc.fire
  aTile.io.regId := io.calc.bits.regA
  bTile.io.regId := io.calc.bits.regB
  dpa.a := aTileFP8
  dpa.b := bTileFP8
  require(dpa.G == 1, "MatExec currently maps one loaded scale per output lane to one DPA scale group.")
  val calcUsesScaleD1 = calcFireD1 && NeoMatDataType.isMXFP8E4M3(calcCmdD1.dataType)
  val loadedAScale = WireDefault(0.U.asTypeOf(dpa.a_scale))
  val loadedBScale = WireDefault(0.U.asTypeOf(dpa.b_scale))
  for (m <- 0 until params.cM) {
    loadedAScale(m)(0) := aScaleTile.io.data(m)
  }
  for (n <- 0 until params.cN) {
    loadedBScale(n)(0) := bScaleTile.io.data(n)
  }
  dpa.a_scale := Mux(calcUsesScaleD1, loadedAScale, 0.U.asTypeOf(dpa.a_scale))
  dpa.b_scale := Mux(calcUsesScaleD1, loadedBScale, 0.U.asTypeOf(dpa.b_scale))

  // 内建的小型 cBuffer
  val cTile = Reg(Vec(params.sM * params.sN, Vec(params.cM * params.cN, MatInnerSingedFP(params))))
  dpa.r0_cin_exp_in := RegNext(Mux(!delayedVld(dpa.r0Latency) | delayedCmd(dpa.r0Latency).clear,
    VecInit.tabulate(params.cM)(m => VecInit.tabulate(params.cN)(n => (-(BigInt(1) << (params.wE - 1))).S(params.wE.W))),
    VecInit(cTile(delayedCmd(dpa.r0Latency).regC).map(_.exp)).asTypeOf(dpa.r0_cin_exp_in)))
  dpa.r0_cin_frac_in := RegNext(Mux(!delayedVld(dpa.r0Latency) | delayedCmd(dpa.r0Latency).clear,
    VecInit.tabulate(params.cM)(m => VecInit.tabulate(params.cN)(n => 0.S(params.wF.W))),
    VecInit(cTile(delayedCmd(dpa.r0Latency).regC).map(_.frac)).asTypeOf(dpa.r0_cin_frac_in)))
  val dpaOut = Wire(Vec(params.cM * params.cN, MatInnerSingedFP(params)))
  val dpaOutExp = dpa.cout_exp.asTypeOf(Vec(params.cM * params.cN, SInt(params.wE.W)))
  val dpaOutFrac = dpa.cout_frac.asTypeOf(Vec(params.cM * params.cN, SInt(params.wF.W)))
  // 补全 zip 展开
  dpaOut
    .zip(dpaOutExp.zip(dpaOutFrac))
    .foreach { case (out, (exp, frac)) =>
      out.exp := exp
      out.frac := frac
    }
  when(delayedVld(dpa.r0Latency + 3)) {
    cTile(delayedCmd(dpa.r0Latency + 3).regC) := dpaOut
  }

  io.result.valid := delayedVld(dpa.r0Latency + 3) & delayedCmd(dpa.r0Latency + 3).writeback
  io.result.bits := dpaOut

  chisel3.assert(!(io.result.valid & !io.result.ready))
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
