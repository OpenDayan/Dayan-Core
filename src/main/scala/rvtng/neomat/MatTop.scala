package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}
import rvtng.neouram.{PartialURAM, URAMIf, URAMParms, URAMReq, SwizzleAddr}
import rvtng.utils.{Context, InstScoreboard, RVTIntPlacer}
import xs.utils.mbist.MbistPipeline
import xs.utils.queue.FastQueue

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
  busWriteChannel: Int = 4,
  // TCSR Bank 个数
  tcsrBanks: Int = 16,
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
  val scaleEntryWidth = math.max(1, math.max(log2CountATile, log2CountBTile))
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
  private val cReadTransactionCount =
    ((params.cM + 3) / 4) * params.countCTile
  private val log2CTransactionCount =
    math.max(1, log2Ceil(math.max(cTransactionCount, cReadTransactionCount)))
  private val aScalePositionWidth =
    MatScaleRegisters.positionWidth(params.cM)
  private val bScalePositionWidth =
    MatScaleRegisters.positionWidth(params.cN)

  // Dedicated NeoMat URAM channels.  A-scale and B-scale are independent
  // one-port channels; neither carries a source id or source arbiter.
  private val uramARead = Module(new MatMemLoadTaskIssue(
    params, 1, params.log2CountATile, log2ATransactionCount,
    "neomat_uram_a_read")).io
  private val uramBRead = Module(new MatMemLoadTaskIssue(
    params, 1, params.log2CountBTile, log2BTransactionCount,
    "neomat_uram_b_read")).io
  private val uramAScaleRead = Module(new MatScaleLoadTaskIssue(
    params, params.log2CountATile, aScalePositionWidth,
    "neomat_uram_a_scale_read")).io
  private val uramBScaleRead = Module(new MatScaleLoadTaskIssue(
    params, params.log2CountBTile, bScalePositionWidth,
    "neomat_uram_b_scale_read", trackPosition = false)).io
  private val uramCRead = Module(new MatCReadTaskIssue(
    params, log2CTransactionCount, "neomat_uram_c_read")).io
  private val uramCWrite = Module(new MatMemStoreTaskIssue(
    params, "neomat_uram_c_write")).io

  val io = IO(new Bundle {
    val instReq = Flipped(Decoupled(new TensorInst))
    val instResp = Decoupled(new TensorResp)
    val sbComp = Decoupled(new ScoreboardComp())
    val finish = Output(Bool())

    // URAM Ifs
    // Stable ordering: A-read, B-read, A-scale, B-scale, C-read, C-write.
    val uramIfs = MixedVec(Seq(
      uramARead.uramIf.cloneType,
      uramBRead.uramIf.cloneType,
      uramAScaleRead.uramIf.cloneType,
      uramBScaleRead.uramIf.cloneType,
      uramCRead.uramIf.cloneType,
      uramCWrite.uramIf.cloneType
    ))

  })

  // MAT CSR
  // Mat TCSR
  val csr = Module(new MatControlStatusRegisters(params)).io

  // Mat Scoreboard
  val sb = Module(new InstScoreboard(32)).io

  // Mat/Conv Task Generator
  val ctgen = Module(new ConvTaskGen(params)).io

  // Mat Post-Process
  val pp = Module(new MatPostProcess(params)).io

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
  private val decodeContextWrite = io.instReq.bits.instWord(31, 23) === 0.U &&
    io.instReq.bits.instWord(22, 13) === Context.address.U &&
    !io.instReq.bits.instWord(12)
  private val decodeCompReq      = io.instReq.bits.instWord(31, 23) === 0.U &&
    io.instReq.bits.instWord(22, 17) === 0.U
  private val decodeBaseIllegal  = !(decodeTaskSplit | decodeSetPtr | decodeCsrReq |
    decodeContextWrite | decodeCompReq)
  private val curDataType = csr.sel.ctrl.DataType
  private val curAType = NeoMatDataType.aType(curDataType)
  private val curIsBF16 = NeoMatDataType.isBF16(curDataType)
  private val curIs16BitFloat = NeoMatDataType.is16BitClass(curAType)
  private val invalidDataType = decodeTaskSplit && !NeoMatDataType.isSupported(curDataType)
  private val legalTask = decodeTaskSplit && !invalidDataType
  private val decodeIllegal = decodeBaseIllegal

  val scaleABasePtrs = RegInit(VecInit(Seq.fill(params.tcsrBanks)(0.U(params.addrWidth.W))))
  val scaleBBasePtrs = RegInit(VecInit(Seq.fill(params.tcsrBanks)(0.U(params.addrWidth.W))))
  private val setptrGroup = io.instReq.bits.instWord(27, 25)
  private val physicalGroupBits = log2Ceil(params.tcsrBanks)
  private val setptrPhysicalGroupWide = setptrGroup +& csr.context.matTMap.tcsrBase
  private val setptrPhysicalGroup = setptrPhysicalGroupWide(physicalGroupBits - 1, 0)
  private val setptrFire = io.instReq.fire && decodeSetPtr
  // setptr publishes a pointer value for future task admissions.  Every
  // admitted task already carries an absolute scale address snapshot, so it
  // must not cancel or flush scale requests belonging to the live task.
  when(setptrFire) {
    scaleABasePtrs(setptrPhysicalGroup) := io.instReq.bits.rs1Data(params.addrWidth - 1, 0)
    scaleBBasePtrs(setptrPhysicalGroup) := io.instReq.bits.rs2Data(params.addrWidth - 1, 0)
  }

  // SB
  sb.instReq.bits := io.instReq.bits
  sb.instReq.valid := io.instReq.valid & decodeCompReq
  sb.instIssue := ctgen.cmdIn.fire
  sb.instCommit := pp.finish
  sb.sbComp <> io.sbComp

  // Invalid datatype tasks complete as side-effect-free no-ops.  A small event
  // counter serializes the rare cycle in which a real completion and a no-op
  // completion arrive together, so neither finish event is lost.
  private val invalidTaskFire = io.instReq.fire && invalidDataType
  private val finishPending = RegInit(0.U(3.W))
  private val finishArrivals = pp.finish.asUInt +& invalidTaskFire.asUInt
  private val finishAvailable = finishPending +& finishArrivals
  io.finish := finishAvailable =/= 0.U
  finishPending := Mux(io.finish, finishAvailable - 1.U, finishAvailable)
  chisel3.assert(finishAvailable <= 7.U,
    "MAT finish event counter overflowed.")

  // CSR
  csr.instReq.bits  := io.instReq.bits
  csr.instReq.valid := io.instReq.valid & (decodeCsrReq | decodeContextWrite)

  RVTIntPlacer(
    "neomat_decode_error",
    io.instReq.fire && decodeIllegal,
    io.instReq.bits.instWord(31, 0)
  )
  RVTIntPlacer(
    "neomat_datatype_error",
    io.instReq.fire && invalidDataType,
    curDataType
  )

  // Resp Arb
  private val respArb = Module(new RRArbiter(io.instResp.bits.cloneType, 2, initLastGrant = true)).io
  io.instResp <> respArb.out
  respArb.in(0) <> csr.instResp
  respArb.in(1) <> sb.instResp

  // unified task generator cmdIn generation
  private val taskIsConv = decodeConvTaskSplit
  private val taskCmdReady = ctgen.cmdIn.ready && !sb.instStall
  private val matTaskM = csr.sel.ctrl.M + 1.U
  private val matTaskN = csr.sel.ctrl.N + 1.U
  private val matTaskKBytes = Mux(curIs16BitFloat, (csr.sel.ctrl.K << 1) + 2.U, csr.sel.ctrl.K + 1.U)

  private val taskLogicalGroup = io.instReq.bits.instWord(27, 25)
  private val taskPhysicalGroupWide = taskLogicalGroup +& csr.context.matTMap.tcsrBase
  private val taskPhysicalGroup = taskPhysicalGroupWide(physicalGroupBits - 1, 0)
  csr.sel.addr := taskLogicalGroup
  csr.sel.read := io.instReq.fire && legalTask
  csr.sel.info := io.instReq.bits.instWord(31, 0)
  ctgen.cmdIn.valid := io.instReq.valid && legalTask && !sb.instStall
  ctgen.cmdIn.bits.dataType := curDataType
  ctgen.cmdIn.bits.bf16 := curIsBF16
  ctgen.cmdIn.bits.mma := io.instReq.bits.instWord(12)
  ctgen.cmdIn.bits.aBaseAddr := io.instReq.bits.rs1Data
  ctgen.cmdIn.bits.bBaseAddr := io.instReq.bits.rs2Data
  ctgen.cmdIn.bits.cBaseAddr := io.instReq.bits.rdData
  ctgen.cmdIn.bits.aScaleBaseAddr := scaleABasePtrs(taskPhysicalGroup)
  ctgen.cmdIn.bits.bScaleBaseAddr := scaleBBasePtrs(taskPhysicalGroup)
  ctgen.cmdIn.bits.aScaleBlockStride := csr.sel.ctrl.AScaleBlockStride
  ctgen.cmdIn.bits.bScaleBlockStride := csr.sel.ctrl.BScaleBlockStride
  ctgen.cmdIn.bits.hiStride := Mux(taskIsConv, csr.sel.ctrl.hiStride, 0.U)
  ctgen.cmdIn.bits.wiStride := Mux(taskIsConv, csr.sel.ctrl.wiStride, csr.sel.ctrl.AStride)
  ctgen.cmdIn.bits.coStride := Mux(taskIsConv, csr.sel.ctrl.coStride, csr.sel.ctrl.BStride)
  ctgen.cmdIn.bits.hkStride := Mux(taskIsConv, csr.sel.ctrl.hkStride, 0.U)
  ctgen.cmdIn.bits.wkStride := Mux(taskIsConv, csr.sel.ctrl.wkStride, 0.U)
  ctgen.cmdIn.bits.hoStride := Mux(taskIsConv, csr.sel.ctrl.hoStride, 0.U)
  ctgen.cmdIn.bits.woStride := Mux(taskIsConv, csr.sel.ctrl.woStride, csr.sel.ctrl.CStride)
  ctgen.cmdIn.bits.taskHi := Mux(taskIsConv, csr.sel.ctrl.taskHi, 1.U)
  ctgen.cmdIn.bits.taskWi := Mux(taskIsConv, csr.sel.ctrl.taskWi, matTaskM)
  ctgen.cmdIn.bits.taskCi := Mux(taskIsConv, Mux(curIs16BitFloat, csr.sel.ctrl.taskCi << 1, csr.sel.ctrl.taskCi), matTaskKBytes)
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
  ctgen.cmdIn.bits.strideDilationH := Mux(taskIsConv,
    csr.sel.ctrl.strideDilationH,
    0.U)
  ctgen.cmdIn.bits.strideDilationW := Mux(taskIsConv,
    csr.sel.ctrl.strideDilationW,
    csr.sel.ctrl.AStride)
  ctgen.cmdIn.bits.ASwizzleMBS := csr.sel.ctrl.ASwizzleMBS
  ctgen.cmdIn.bits.BSwizzleMBS := csr.sel.ctrl.BSwizzleMBS
  ctgen.cmdIn.bits.CSwizzleMBS := csr.sel.ctrl.CSwizzleMBS
  ctgen.cmdIn.bits.uramRange := csr.context.uramRange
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
  exe.busAReq  <> uramARead.busRReq(0)
  exe.busAResp <> uramARead.busRResp(0)
  exe.busBReq  <> uramBRead.busRReq(0)
  exe.busBResp <> uramBRead.busRResp(0)
  exe.busAScaleReq  <> uramAScaleRead.busRReq
  exe.busAScaleResp <> uramAScaleRead.busRResp
  exe.busBScaleReq  <> uramBScaleRead.busRReq
  exe.busBScaleResp <> uramBScaleRead.busRResp
  pp.busRReq   <> uramCRead.busRReq
  pp.busRResp  <> uramCRead.busRResp
  pp.busWReq   <> uramCWrite.busWReq
  pp.busWResp  := uramCWrite.busWResp

  // uram connection
  // Keep every outward request signal behind the FastQueue driver register.
  // Two entries preserve one request per cycle while isolating address,
  // byte-enable, id, and valid generation from the MatTop output boundary.
  private def connectRegisteredUramRequest(
      name: String,
      internal: URAMIf,
      external: URAMIf
  ): Unit = {
    require(internal.params == external.params)
    val requestQ = Module(new FastQueue(new URAMReq(internal.params), 2))
    requestQ.suggestName(name)
    requestQ.io.enq <> internal.a
    external.a <> requestQ.io.deq
    internal.d <> external.d
  }

  connectRegisteredUramRequest("uramAReadReqQ", uramARead.uramIf, io.uramIfs(0))
  connectRegisteredUramRequest("uramBReadReqQ", uramBRead.uramIf, io.uramIfs(1))
  connectRegisteredUramRequest("uramAScaleReadReqQ", uramAScaleRead.uramIf, io.uramIfs(2))
  connectRegisteredUramRequest("uramBScaleReadReqQ", uramBScaleRead.uramIf, io.uramIfs(3))
  connectRegisteredUramRequest("uramCReadReqQ", uramCRead.uramIf, io.uramIfs(4))
  connectRegisteredUramRequest("uramCWriteReqQ", uramCWrite.uramIf, io.uramIfs(5))

  io.instReq.ready := (legalTask && taskCmdReady) |
    invalidDataType |
    decodeSetPtr |
    ((decodeCsrReq | decodeContextWrite) & csr.instReq.ready) |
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
      busWriteChannel = 4, tcsrBanks = 8, uramParms = uramParams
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
