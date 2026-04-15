package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}
import rvtng.neouram.{PartialURAM, URAMParms, SwizzleAddr}
import rvtng.utils.InstScoreboard

case class MatParams(
  // 地址位宽
  val addrWidth: Int = 20,
  val MNKWidth: Int = 16,
  // 描述 DPArray 形状
  // 存驻比
  sM: Int = 2, sN: Int = 2, sK: Int = 16,
  // 运算器尺寸
  cM: Int = 8, cN: Int = 8, cK: Int = 32,
  // 内部精度：累加器
  wE: Int = 9, wF: Int = 25,
  // 总线参数
  busChannel: Int = 8, channelWidth: Int = 32, idWidth: Int = 9,
  // 写总线异构参数
  busWriteChannel: Int = 2,
  // TCSR Bank 个数
  tcsrBanks: Int = 8,
  uramParms: URAMParms = URAMParms()
) {
  // Tile 寄存器数量
  val log2SM = log2Ceil(sM)
  val log2SN = log2Ceil(sN)
  val log2SK = log2Ceil(sK)
  val log2CM = log2Ceil(cM)
  val log2CN = log2Ceil(cN)
  val log2CK = log2Ceil(cK)
  val countATile = sM * sK
  val countBTile = sN * sK
  val countCTile = sM * sN
  val countPETile = sM * sN * 2
  val log2CountATile = log2Ceil(countATile)
  val log2CountBTile = log2Ceil(countBTile)
  val log2CountCTile = log2Ceil(countCTile)
  val log2CountPETile = log2Ceil(countPETile)
}

// 注意：所有指令顺序执行顺序完成，因此返回信号采用脉冲就绪格式。
class MatTop(params: MatParams) extends Module {
  private val aTileSize = params.cM * params.cK
  private val bTileSize = params.cN * params.cK
  private val cTileSize = params.cM * params.cN * 4
  private val aTransactionCount = (aTileSize + (params.busChannel * params.channelWidth) - 1) / (params.busChannel * params.channelWidth)
  private val log2ATransactionCount = log2Ceil(aTransactionCount)
  private val bTransactionCount = (bTileSize + (params.busChannel * params.channelWidth) - 1) / (params.busChannel * params.channelWidth)
  private val log2BTransactionCount = log2Ceil(bTransactionCount)
  private val cTransactionCount = (cTileSize + (params.busChannel * params.channelWidth) - 1) / (params.busChannel * params.channelWidth)
  private val log2CTransactionCount = log2Ceil(cTransactionCount)

  // URAM Switch-0 (A/C Read)
  private val us0 = Module(new MatMemLoadTaskIssue(params, 2, params.log2CountATile,
    math.max(log2ATransactionCount, log2CTransactionCount))).io

  // URAM Switch-1 (B Read)
  private val us1 = Module(new MatMemLoadTaskIssue(params, 1, params.log2CountBTile, log2BTransactionCount)).io

  // URAM Switch-2 (C Write)
  private val us2 = Module(new MatMemStoreTaskIssue(params)).io

  val io = IO(new Bundle {
    val instReq = Flipped(Decoupled(new TensorInst))
    val instResp = Decoupled(new TensorResp)
    val sbComp = Decoupled(new ScoreboardComp())
    val finish = Output(Bool())

    // URAM Ifs
    val uramIfs = MixedVec(Seq(
        us0.uramIf.cloneType,
        us1.uramIf.cloneType,
    ) ++ us2.uramIfs.map(_.cloneType))
  })

  // MAT CSR
  // Mat TCSR
  private val csr = Module(new MatControlStatusRegisters(params)).io

  // Mat Scoreboard
  private val sb = Module(new InstScoreboard(32)).io

  // Mat Task Generator
  private val tgen = Module(new MatTaskGen(params)).io

  // Mat Post-Process
  private val pp = Module(new MatPostProcess(params)).io

  // Mat Exec
  private val exe = Module(new MatExec(params)).io

  // 互联部分
  // 1. Input Instruction -> tgen / tcsr
  private val decodeTaskSpilt = io.instReq.bits.instWord(31, 29) === 0b001.U
  private val decodeCsrReq    = io.instReq.bits.instWord(31, 23) === 0b000000010.U
  private val decodeCompReq   = io.instReq.bits.instWord(31, 27) === 0b000000000.U
  private val decodeIllegal   = !(decodeTaskSpilt | decodeCsrReq | decodeCompReq)

  // SB
  sb.instReq.bits := io.instReq.bits
  sb.instReq.valid := io.instReq.valid & decodeCompReq
  sb.instIssue := tgen.cmdIn.fire
  sb.instCommit := pp.finish
  sb.sbComp <> io.sbComp
  io.finish := pp.finish

  // CSR
  csr.instReq.bits  := io.instReq.bits
  csr.instReq.valid := io.instReq.valid & decodeCsrReq

  // instReq Ready
  io.instReq.ready := (decodeTaskSpilt & tgen.cmdIn.ready) |
    (decodeCsrReq    & csr.instReq.ready) |
    (decodeCompReq   & sb.instReq.ready) | decodeIllegal

  chisel3.assert(!(io.instReq.valid & decodeIllegal))

  // Resp Arb
  private val respArb = Module(new RRArbiter(io.instResp.bits.cloneType, 2)).io
  io.instResp <> respArb.out
  respArb.in(0) <> csr.instResp
  respArb.in(1) <> sb.instResp

  // mat tgen cmdIn generation
  private val curIsBF16 = csr.sel.ctrl.DataType === 0.U
  csr.sel.addr := io.instReq.bits.instWord(27, 25)
  tgen.cmdIn.valid := io.instReq.valid & decodeTaskSpilt
  tgen.cmdIn.bits.bf16 := curIsBF16
  tgen.cmdIn.bits.mma  := io.instReq.bits.instWord(12) // 是否是 MMA 指令
  tgen.cmdIn.bits.aBaseAddr := io.instReq.bits.rs1Data
  tgen.cmdIn.bits.bBaseAddr := io.instReq.bits.rs2Data
  tgen.cmdIn.bits.cBaseAddr := io.instReq.bits.rdData
  tgen.cmdIn.bits.aStride   := csr.sel.ctrl.AStride
  tgen.cmdIn.bits.bStride   := csr.sel.ctrl.BStride
  tgen.cmdIn.bits.cStride   := csr.sel.ctrl.CStride
  tgen.cmdIn.bits.taskM     := csr.sel.ctrl.M
  tgen.cmdIn.bits.taskN     := csr.sel.ctrl.N
  tgen.cmdIn.bits.taskK     := Mux(curIsBF16, Cat(csr.sel.ctrl.K, 1.U(1.W)), csr.sel.ctrl.K)
  tgen.cmdIn.bits.ASwizzleMBS := csr.sel.ctrl.ASwizzleMBS
  tgen.cmdIn.bits.BSwizzleMBS := csr.sel.ctrl.BSwizzleMBS
  tgen.cmdIn.bits.CSwizzleMBS := csr.sel.ctrl.CSwizzleMBS
  tgen.cmdIn.bits.persistentMode := csr.sel.ctrl.PersistentMode

  // tgen connection
  tgen.ldA        <> exe.ldA
  tgen.ldAAck     := exe.ldAAck
  tgen.ldARelease := exe.ldARelease
  tgen.ldB        <> exe.ldB
  tgen.ldBAck     := exe.ldBAck
  tgen.ldBRelease := exe.ldBRelease
  tgen.calc       <> exe.calc

  // pp connection
  pp.cmdIn   <> tgen.pp
  pp.ppAlloc <> tgen.ppAlloc
  pp.result  <> exe.result

  // mem connection
  exe.busAReq  <> us0.busRReq(0)
  exe.busAResp := us0.busRResp(0)
  exe.busAAck  := us0.busRAck(0)
  exe.busBReq  <> us1.busRReq(0)
  exe.busBResp := us1.busRResp(0)
  exe.busBAck  := us1.busRAck(0)
  pp.busRReq   <> us0.busRReq(1)
  pp.busRResp  := us0.busRResp(1)
  pp.busWReq   <> us2.busWReq
  pp.busWResp  := us2.busWResp

  // uram connection
  us0.uramIf <> io.uramIfs(0)
  us1.uramIf <> io.uramIfs(1)
  us2.uramIfs <> io.uramIfs.slice(2, io.uramIfs.length)
}


class MatTestTop(params: MatParams) extends Module {
  private val mat = Module(new MatTop(params)).io

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val sbComp   = IO(Decoupled(new ScoreboardComp()))
  val finish = IO(Output(Bool()))

  mat.instReq <> instReq
  mat.instResp <> instResp
  mat.sbComp <> sbComp

  finish := mat.finish

  // URAM Instance
  private val uram = PartialURAM(mat.uramIfs)
}

object MatTestTop extends App {
  ChiselStage.emitSystemVerilog(
    new MatTestTop(MatParams(
      addrWidth = 20, MNKWidth = 16, sM = 2, sN = 2, sK = 16, cM = 16, cN = 8, cK = 32,
      wE = 9, wF = 25, busChannel = 8, channelWidth = 32, idWidth = 9,
      busWriteChannel = 2, tcsrBanks = 8
    )),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/MatTestTop"
    )
  )
}



