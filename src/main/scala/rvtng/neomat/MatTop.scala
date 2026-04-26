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
  val csr = Module(new MatControlStatusRegisters(params)).io

  // Mat Scoreboard
  val sb = Module(new InstScoreboard(32)).io

  // Mat Task Generator
  val tgen = Module(new MatTaskGen(params)).io
  val ctgen = Module(new ConvTaskGen(params)).io
  val route = Module(new MatTaskRouteState).io

  // Mat Post-Process
  val pp = Module(new MatPostProcess(params)).io

  // Mat Exec
  val exe = Module(new MatExec(params)).io

  // 互联部分
  // 1. Input Instruction -> tgen / tcsr
  // MAT task sub-op is encoded in inst[14:12]:
  // 000 mm, 001 mma, 010 conv2d, 011 conv2da, 100 setptr.
  // bit12 is reused as mma/accumulate within each task family, so decode
  // families by the upper two bits and keep inst[12] for the mode bit.
  private val decodeMatTaskClass = io.instReq.bits.instWord(31, 29) === 0b001.U
  private val decodeTaskFunc3    = io.instReq.bits.instWord(14, 12)
  private val decodeMatTaskSplit = decodeMatTaskClass && (decodeTaskFunc3(2, 1) === 0b00.U)
  private val decodeConvTaskSplit = decodeMatTaskClass && (decodeTaskFunc3(2, 1) === 0b01.U)
  private val decodeTaskSplit    = decodeMatTaskSplit | decodeConvTaskSplit
  private val decodeCsrReq       = io.instReq.bits.instWord(31, 23) === 0b000000010.U
  private val decodeCompReq      = io.instReq.bits.instWord(31, 23) === 0b000000000.U
  private val decodeIllegal      = !(decodeTaskSplit | decodeCsrReq | decodeCompReq)

  // SB
  sb.instReq.bits := io.instReq.bits
  sb.instReq.valid := io.instReq.valid & decodeCompReq
  sb.instIssue := tgen.cmdIn.fire | ctgen.cmdIn.fire
  sb.instCommit := pp.finish
  sb.sbComp <> io.sbComp
  io.finish := pp.finish

  // CSR
  csr.instReq.bits  := io.instReq.bits
  csr.instReq.valid := io.instReq.valid & decodeCsrReq

  chisel3.assert(!(io.instReq.valid & decodeIllegal))

  // Resp Arb
  private val respArb = Module(new RRArbiter(io.instResp.bits.cloneType, 2)).io
  io.instResp <> respArb.out
  respArb.in(0) <> csr.instResp
  respArb.in(1) <> sb.instResp

  // mat tgen cmdIn generation
  private val curIsBF16 = csr.sel.ctrl.DataType === 0.U
  private val taskIsConv = decodeConvTaskSplit
  private val taskCmdReady = Mux(taskIsConv, ctgen.cmdIn.ready, tgen.cmdIn.ready)

  csr.sel.addr := io.instReq.bits.instWord(27, 25)
  tgen.cmdIn.valid := io.instReq.valid & decodeMatTaskSplit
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
  tgen.cmdIn.bits.persistentMode := 0.U

  ctgen.cmdIn.valid := io.instReq.valid & decodeConvTaskSplit
  ctgen.cmdIn.bits.bf16 := curIsBF16
  ctgen.cmdIn.bits.mma := io.instReq.bits.instWord(12)
  ctgen.cmdIn.bits.aBaseAddr := io.instReq.bits.rs1Data
  ctgen.cmdIn.bits.bBaseAddr := io.instReq.bits.rs2Data
  ctgen.cmdIn.bits.cBaseAddr := io.instReq.bits.rdData
  ctgen.cmdIn.bits.hiStride := csr.sel.ctrl.hiStride
  ctgen.cmdIn.bits.wiStride := csr.sel.ctrl.wiStride
  ctgen.cmdIn.bits.coStride := csr.sel.ctrl.coStride
  ctgen.cmdIn.bits.hkStride := csr.sel.ctrl.hkStride
  ctgen.cmdIn.bits.wkStride := csr.sel.ctrl.wkStride
  ctgen.cmdIn.bits.hoStride := csr.sel.ctrl.hoStride
  ctgen.cmdIn.bits.woStride := csr.sel.ctrl.woStride
  ctgen.cmdIn.bits.taskHi := csr.sel.ctrl.taskHi
  ctgen.cmdIn.bits.taskWi := csr.sel.ctrl.taskWi
  ctgen.cmdIn.bits.taskCi := Mux(curIsBF16, csr.sel.ctrl.taskCi << 1, csr.sel.ctrl.taskCi)
  ctgen.cmdIn.bits.taskCo := csr.sel.ctrl.taskCo
  ctgen.cmdIn.bits.taskHk := csr.sel.ctrl.taskHk
  ctgen.cmdIn.bits.taskWk := csr.sel.ctrl.taskWk
  ctgen.cmdIn.bits.taskHo := csr.sel.ctrl.taskHo
  ctgen.cmdIn.bits.taskWo := csr.sel.ctrl.taskWo
  ctgen.cmdIn.bits.strideH := csr.sel.ctrl.strideH
  ctgen.cmdIn.bits.strideW := csr.sel.ctrl.strideW
  ctgen.cmdIn.bits.dilationH := csr.sel.ctrl.dilationH
  ctgen.cmdIn.bits.dilationW := csr.sel.ctrl.dilationW
  ctgen.cmdIn.bits.padU := csr.sel.ctrl.padU
  ctgen.cmdIn.bits.padL := csr.sel.ctrl.padL
  ctgen.cmdIn.bits.ASwizzleMBS := csr.sel.ctrl.ASwizzleMBS
  ctgen.cmdIn.bits.BSwizzleMBS := csr.sel.ctrl.BSwizzleMBS
  ctgen.cmdIn.bits.CSwizzleMBS := csr.sel.ctrl.CSwizzleMBS
  ctgen.cmdIn.bits.persistentMode := 0.U
  route.issueMat := tgen.cmdIn.fire
  route.issueConv := ctgen.cmdIn.fire
  route.finish := pp.finish
  route.instValid := io.instReq.valid
  route.instIsConv := taskIsConv
  route.exeLdAAck := exe.ldAAck
  route.exeLdARelease := exe.ldARelease
  route.exeLdBAck := exe.ldBAck
  route.exeLdBRelease := exe.ldBRelease
  private val routeConv = route.routeConv

  // tgen connection
  exe.ldA.valid := Mux(routeConv, ctgen.ldA.valid, tgen.ldA.valid)
  exe.ldA.bits := Mux(routeConv, ctgen.ldA.bits, tgen.ldA.bits)
  tgen.ldA.ready := !routeConv && exe.ldA.ready
  ctgen.ldA.ready := routeConv && exe.ldA.ready
  tgen.ldAAck := route.matLdAAck
  ctgen.ldAAck := route.convLdAAck
  tgen.ldARelease := route.matLdARelease
  ctgen.ldARelease := route.convLdARelease

  exe.ldB.valid := Mux(routeConv, ctgen.ldB.valid, tgen.ldB.valid)
  exe.ldB.bits := Mux(routeConv, ctgen.ldB.bits, tgen.ldB.bits)
  tgen.ldB.ready := !routeConv && exe.ldB.ready
  ctgen.ldB.ready := routeConv && exe.ldB.ready
  tgen.ldBAck := route.matLdBAck
  ctgen.ldBAck := route.convLdBAck
  tgen.ldBRelease := route.matLdBRelease
  ctgen.ldBRelease := route.convLdBRelease

  exe.calc.valid := Mux(routeConv, ctgen.calc.valid, tgen.calc.valid)
  exe.calc.bits := Mux(routeConv, ctgen.calc.bits, tgen.calc.bits)
  tgen.calc.ready := !routeConv && exe.calc.ready
  ctgen.calc.ready := routeConv && exe.calc.ready

  // pp connection
  pp.cmdIn.valid := Mux(routeConv, ctgen.pp.valid, tgen.pp.valid)
  pp.cmdIn.bits := Mux(routeConv, ctgen.pp.bits, tgen.pp.bits)
  tgen.pp.ready := !routeConv && pp.cmdIn.ready
  ctgen.pp.ready := routeConv && pp.cmdIn.ready

  tgen.ppAlloc.valid := !routeConv && pp.ppAlloc.valid
  tgen.ppAlloc.bits := pp.ppAlloc.bits
  ctgen.ppAlloc.valid := routeConv && pp.ppAlloc.valid
  ctgen.ppAlloc.bits := pp.ppAlloc.bits
  pp.ppAlloc.ready := Mux(routeConv, ctgen.ppAlloc.ready, tgen.ppAlloc.ready)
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

  io.instReq.ready := (decodeTaskSplit & taskCmdReady) |
    (decodeCsrReq    & csr.instReq.ready) |
    (decodeCompReq   & sb.instReq.ready) | decodeIllegal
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
