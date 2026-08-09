package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}
import rvtng.neouram.{PartialURAM, URAMParms, SwizzleAddr}
import rvtng.utils.InstScoreboard
import xs.utils.mbist.MbistPipeline

case class MatParams(
  // 地址位宽
  val addrWidth: Int = URAMParms().addrWidth,
  val MNKWidth: Int = 16,
  // 描述 DPArray 形状
  // 存驻比
  sM: Int =  2, sN: Int = 2, sK: Int = 16,
  // 运算器尺寸
  cM: Int = 16, cN: Int = 8, cK: Int = 32,
  // 内部精度：累加器
  wE: Int =  9, wF: Int = 25,
  // 总线参数
  busChannel: Int = 8, channelWidth: Int = 32, idWidth: Int = 9,
  // 写总线异构参数
  busWriteChannel: Int = 2,
  // TCSR Bank 个数
  tcsrBanks: Int = 8,
  uramParms: URAMParms = URAMParms(),
  implTarget: String = "ASIC" // ASIC / FPGA / EMU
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
  private val aTransactionCount = (aTileSize * 2 + (params.busChannel * params.channelWidth) - 1) / (params.busChannel * params.channelWidth)
  private val log2ATransactionCount = log2Ceil(aTransactionCount)
  private val bTransactionCount = (bTileSize * 2 + (params.busChannel * params.channelWidth) - 1) / (params.busChannel * params.channelWidth)
  private val log2BTransactionCount = log2Ceil(bTransactionCount)
  private val cTransactionCount = (cTileSize + (params.busChannel * params.channelWidth) - 1) / (params.busChannel * params.channelWidth)
  private val log2CTransactionCount = log2Ceil(cTransactionCount)
  private val aScalePositionWidth =
    MatScaleRegisters.positionWidth(params.cM, params.busChannel)
  private val bScalePositionWidth =
    MatScaleRegisters.positionWidth(params.cN, params.busChannel)

  // URAM Switch-0 (A/C/A-scale Read)
  private val us0 = Module(new MatMemLoadTaskIssue(params, 3, params.log2CountATile,
    Seq(log2ATransactionCount, log2CTransactionCount, aScalePositionWidth).max)).io

  // URAM Switch-1 (B/B-scale Read)
  private val us1 = Module(new MatMemLoadTaskIssue(params, 2, params.log2CountBTile,
    math.max(log2BTransactionCount, bScalePositionWidth))).io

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

  // Mat/Conv Task Generator
  val ctgen = Module(new ConvTaskGen(params)).io

  // Mat Post-Process
  val pp = Module(new MatPostProcess(params, useSystolicCollectorOrder = true)).io

  // Mat Exec
  val exe = Module(new MatExec(params)).io

  // 互联部分
  // 1. Input Instruction -> task generator / tcsr
  // MAT task sub-op is encoded in inst[14:12]:
  // 000 mm, 001 mma, 010 conv2d, 011 conv2da, 100 setptr.
  // bit12 is reused as mma/accumulate within each task family, so decode
  // families by the upper two bits and keep inst[12] for the mode bit.
  private val decodeMatTaskClass = io.instReq.bits.instWord(31, 29) === 0b001.U
  private val decodeTaskFunc3    = io.instReq.bits.instWord(14, 12)
  private val decodeMatTaskSplit = decodeMatTaskClass && (decodeTaskFunc3(2, 1) === 0b00.U)
  private val decodeConvTaskSplit = decodeMatTaskClass && (decodeTaskFunc3(2, 1) === 0b01.U)
  private val decodeSetPtr       = decodeMatTaskClass && decodeTaskFunc3 === 0b100.U
  private val decodeTaskSplit    = decodeMatTaskSplit | decodeConvTaskSplit
  private val decodeCsrReq       = io.instReq.bits.instWord(31, 23) === 0b000000010.U
  private val decodeCompReq      = io.instReq.bits.instWord(31, 23) === 0b000000000.U
  private val decodeIllegal      = !(decodeTaskSplit | decodeSetPtr | decodeCsrReq | decodeCompReq)

  val scaleABasePtrs = RegInit(VecInit(Seq.fill(params.tcsrBanks)(0.U(params.addrWidth.W))))
  val scaleBBasePtrs = RegInit(VecInit(Seq.fill(params.tcsrBanks)(0.U(params.addrWidth.W))))
  private val setptrGroup = io.instReq.bits.instWord(27, 25)
  private val setptrFire = io.instReq.fire && decodeSetPtr
  // setptr publishes a pointer value for future task admissions.  Every
  // admitted task already carries an absolute scale address snapshot, so it
  // must not cancel or flush scale requests belonging to the live task.
  when(setptrFire) {
    scaleABasePtrs(setptrGroup) := io.instReq.bits.rs1Data(params.addrWidth - 1, 0)
    scaleBBasePtrs(setptrGroup) := io.instReq.bits.rs2Data(params.addrWidth - 1, 0)
  }

  // SB
  sb.instReq.bits := io.instReq.bits
  sb.instReq.valid := io.instReq.valid & decodeCompReq
  sb.instIssue := ctgen.cmdIn.fire
  sb.instCommit := pp.finish
  sb.sbComp <> io.sbComp
  io.finish := pp.finish

  // CSR
  csr.instReq.bits  := io.instReq.bits
  csr.instReq.valid := io.instReq.valid & decodeCsrReq

  chisel3.assert(!(io.instReq.valid & decodeIllegal))

  // Resp Arb
  private val respArb = Module(new RRArbiter(io.instResp.bits.cloneType, 2, initLastGrant = true)).io
  io.instResp <> respArb.out
  respArb.in(0) <> csr.instResp
  respArb.in(1) <> sb.instResp

  // unified task generator cmdIn generation
  private val curDataType = csr.sel.ctrl.DataType
  private val curIsBF16 = NeoMatDataType.isBF16(curDataType)
  private val curUsesScale = NeoMatDataType.isMXFP8E4M3(curDataType) ||
    NeoMatDataType.isMXFP4(curDataType)
  private val taskIsConv = decodeConvTaskSplit
  private val taskCmdReady = ctgen.cmdIn.ready
  private val matTaskM = csr.sel.ctrl.M + 1.U
  private val matTaskN = csr.sel.ctrl.N + 1.U
  private val matTaskKBytes = Mux(curIsBF16, (csr.sel.ctrl.K << 1) + 2.U, csr.sel.ctrl.K + 1.U)

  csr.sel.addr := io.instReq.bits.instWord(27, 25)
  ctgen.cmdIn.valid := io.instReq.valid & decodeTaskSplit
  ctgen.cmdIn.bits.dataType := curDataType
  ctgen.cmdIn.bits.bf16 := curIsBF16
  ctgen.cmdIn.bits.mma := io.instReq.bits.instWord(12)
  ctgen.cmdIn.bits.aBaseAddr := io.instReq.bits.rs1Data
  ctgen.cmdIn.bits.bBaseAddr := io.instReq.bits.rs2Data
  ctgen.cmdIn.bits.cBaseAddr := io.instReq.bits.rdData
  ctgen.cmdIn.bits.scaleEnable := curUsesScale
  ctgen.cmdIn.bits.aScaleBaseAddr := scaleABasePtrs(csr.sel.addr)
  ctgen.cmdIn.bits.bScaleBaseAddr := scaleBBasePtrs(csr.sel.addr)
  ctgen.cmdIn.bits.scaleWiStride := csr.sel.ctrl.AScaleStride
  ctgen.cmdIn.bits.scaleHiStride := Mux(taskIsConv, csr.sel.ctrl.ScaleHiStride, 0.U)
  ctgen.cmdIn.bits.scaleWkStride := Mux(taskIsConv, csr.sel.ctrl.ScaleWkStride, 0.U)
  ctgen.cmdIn.bits.scaleHkStride := Mux(taskIsConv, csr.sel.ctrl.ScaleHkStride, 0.U)
  ctgen.cmdIn.bits.scaleCoStride := csr.sel.ctrl.BScaleStride
  ctgen.cmdIn.bits.hiStride := Mux(taskIsConv, csr.sel.ctrl.hiStride, 0.U)
  ctgen.cmdIn.bits.wiStride := Mux(taskIsConv, csr.sel.ctrl.wiStride, csr.sel.ctrl.AStride)
  ctgen.cmdIn.bits.coStride := Mux(taskIsConv, csr.sel.ctrl.coStride, csr.sel.ctrl.BStride)
  ctgen.cmdIn.bits.hkStride := Mux(taskIsConv, csr.sel.ctrl.hkStride, 0.U)
  ctgen.cmdIn.bits.wkStride := Mux(taskIsConv, csr.sel.ctrl.wkStride, 0.U)
  ctgen.cmdIn.bits.hoStride := Mux(taskIsConv, csr.sel.ctrl.hoStride, 0.U)
  ctgen.cmdIn.bits.woStride := Mux(taskIsConv, csr.sel.ctrl.woStride, csr.sel.ctrl.CStride)
  ctgen.cmdIn.bits.taskHi := Mux(taskIsConv, csr.sel.ctrl.taskHi, 1.U)
  ctgen.cmdIn.bits.taskWi := Mux(taskIsConv, csr.sel.ctrl.taskWi, matTaskM)
  ctgen.cmdIn.bits.taskCi := Mux(taskIsConv, Mux(curIsBF16, csr.sel.ctrl.taskCi << 1, csr.sel.ctrl.taskCi), matTaskKBytes)
  ctgen.cmdIn.bits.taskCo := Mux(taskIsConv, csr.sel.ctrl.taskCo, matTaskN)
  ctgen.cmdIn.bits.taskHk := Mux(taskIsConv, csr.sel.ctrl.taskHk, 1.U)
  ctgen.cmdIn.bits.taskWk := Mux(taskIsConv, csr.sel.ctrl.taskWk, 1.U)
  ctgen.cmdIn.bits.taskHo := Mux(taskIsConv, csr.sel.ctrl.taskHo, 1.U)
  ctgen.cmdIn.bits.taskWo := Mux(taskIsConv, csr.sel.ctrl.taskWo, matTaskM)
  ctgen.cmdIn.bits.strideH := Mux(taskIsConv, csr.sel.ctrl.strideH, 1.U)
  ctgen.cmdIn.bits.strideW := Mux(taskIsConv, csr.sel.ctrl.strideW, 1.U)
  ctgen.cmdIn.bits.dilationH := Mux(taskIsConv, csr.sel.ctrl.dilationH, 1.U)
  ctgen.cmdIn.bits.dilationW := Mux(taskIsConv, csr.sel.ctrl.dilationW, 1.U)
  ctgen.cmdIn.bits.padU := Mux(taskIsConv, csr.sel.ctrl.padU, 0.U)
  ctgen.cmdIn.bits.padL := Mux(taskIsConv, csr.sel.ctrl.padL, 0.U)
  ctgen.cmdIn.bits.ASwizzleMBS := csr.sel.ctrl.ASwizzleMBS
  ctgen.cmdIn.bits.BSwizzleMBS := csr.sel.ctrl.BSwizzleMBS
  ctgen.cmdIn.bits.CSwizzleMBS := csr.sel.ctrl.CSwizzleMBS
  ctgen.cmdIn.bits.persistentMode := 0.U

  // task generator connection
  exe.ldA <> ctgen.ldA
  ctgen.ldAAck := exe.ldAAck
  ctgen.ldARelease := exe.ldARelease

  exe.ldB <> ctgen.ldB
  ctgen.ldBAck := exe.ldBAck
  ctgen.ldBRelease := exe.ldBRelease

  exe.calc <> ctgen.calc

  // pp connection
  pp.cmdIn <> ctgen.pp
  ctgen.ppAlloc <> pp.ppAlloc
  pp.result  <> exe.result

  // mem connection
  exe.busAReq  <> us0.busRReq(0)
  exe.busAResp := us0.busRResp(0)
  exe.busAAck  := us0.busRAck(0)
  exe.busBReq  <> us1.busRReq(0)
  exe.busBResp := us1.busRResp(0)
  exe.busBAck  := us1.busRAck(0)
  exe.busAScaleReq  <> us0.busRReq(2)
  exe.busAScaleResp := us0.busRResp(2)
  exe.busAScaleAck  := us0.busRAck(2)
  exe.busBScaleReq  <> us1.busRReq(1)
  exe.busBScaleResp := us1.busRResp(1)
  exe.busBScaleAck  := us1.busRAck(1)
  pp.busRReq   <> us0.busRReq(1)
  pp.busRResp  := us0.busRResp(1)
  pp.busWReq   <> us2.busWReq
  pp.busWResp  := us2.busWResp

  // uram connection
  us0.uramIf <> io.uramIfs(0)
  us1.uramIf <> io.uramIfs(1)
  us2.uramIfs <> io.uramIfs.slice(2, io.uramIfs.length)

  io.instReq.ready := (decodeTaskSplit & taskCmdReady) |
    decodeSetPtr |
    (decodeCsrReq    & csr.instReq.ready) |
    (decodeCompReq   & sb.instReq.ready) | decodeIllegal
  MbistPipeline.PlaceMbistPipeline(3, "MatTopMbistPipeline", true)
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
  private val uramParams = URAMParms()
  ChiselStage.emitSystemVerilog(
    new MatTestTop(MatParams(
      addrWidth = uramParams.addrWidth, MNKWidth = 16, sM = 2, sN = 2, sK = 16, cM = 16, cN = 8, cK = 32,
      wE = 9, wF = 25, busChannel = 8, channelWidth = 32, idWidth = 9,
      busWriteChannel = 2, tcsrBanks = 8, uramParms = uramParams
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
