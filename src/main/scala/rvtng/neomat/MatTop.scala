package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}
import rvtng.neouram.{PartialURAM, URAMIf, URAMParms, URAMReq, SwizzleAddr}
import rvtng.utils.{Context, InstScoreboard, RVTIntPlacer}
import rvtng.res.ResourceTcsr
import xs.utils.mbist.MbistPipeline
import xs.utils.queue.FastQueue

// 注意：所有指令顺序执行顺序完成，因此返回信号采用脉冲就绪格式。
class MatTop(matParams: MatParams) extends Module {
  // Dedicated NeoMat URAM channels.  A-scale and B-scale are independent
  // one-port channels; neither carries a source id or source arbiter.
  private val uramARead = Module(new MatMemLoadTaskIssue(
    matParams = matParams,
    operandParams = matParams.a,
    interruptSource = "neomat_uram_a_read")).io
  private val uramBRead = Module(new MatMemLoadTaskIssue(
    matParams = matParams,
    operandParams = matParams.b,
    interruptSource = "neomat_uram_b_read")).io
  private val uramAScaleRead = Module(new MatScaleLoadTaskIssue(
    matParams = matParams,
    scaleParams = matParams.aScale,
    interruptSource = "neomat_uram_a_scale_read")).io
  private val uramBScaleRead = Module(new MatScaleLoadTaskIssue(
    matParams = matParams,
    scaleParams = matParams.bScale,
    interruptSource = "neomat_uram_b_scale_read")).io
  private val uramCRead = Module(new MatCReadTaskIssue(
    matParams = matParams, resultParams = matParams.c, interruptSource = "neomat_uram_c_read")).io
  private val uramCWrite = Module(new MatMemStoreTaskIssue(
    matParams = matParams, resultParams = matParams.c, interruptSource = "neomat_uram_c_write")).io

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

  private val instReq = Queue(io.instReq, 4)

  // MAT CSR
  // Mat TCSR
  val csr = Module(new MatControlStatusRegisters(matParams)).io

  // Mat Scoreboard
  val sb = Module(new InstScoreboard(128)).io

  // Mat/Conv Task Generator
  val taskGen = Module(new MatTaskGen(matParams)).io

  // Mat Post-Process
  val pp = Module(new MatPostProcess(matParams, matParams.c)).io

  // Mat Exec
  val exe = Module(new MatExec(matParams)).io

  // 互联部分
  // 1. Input Instruction -> task generator / tcsr
  // MAT task sub-op is encoded in inst[14:12]:
  // 000 mm, 001 mma, 010 conv2d, 011 conv2da, 100 setptr.
  // bit12 is reused as mma/accumulate within each task family, so decode
  // families by the upper two bits and keep inst[12] for the mode bit.
  private val decodeMatTaskClass = instReq.bits.instWord(31, 29) === 0b001.U
  private val decodeTaskFunc3    = instReq.bits.instWord(14, 12)
  private val decodeMatTaskSplit = decodeMatTaskClass && (decodeTaskFunc3(2, 1) === 0b00.U)
  private val decodeConvTaskSplit = decodeMatTaskClass && (decodeTaskFunc3(2, 1) === 0b01.U)
  private val decodeSetPtr       = decodeMatTaskClass && decodeTaskFunc3 === 0b100.U
  private val decodeTaskSplit    = decodeMatTaskSplit | decodeConvTaskSplit
  private val decodeCsrReq       = instReq.bits.instWord(31, 23) === 0b000000010.U
  private val decodeContextWrite = instReq.bits.instWord(31, 23) === 0.U &&
    instReq.bits.instWord(22, 13) === Context.address.U &&
    !instReq.bits.instWord(12)
  private val decodeCompReq = ResourceTcsr.isUnitScoreboard(instReq.bits.instWord, 2)
  private val decodeBaseIllegal  = !(decodeTaskSplit | decodeSetPtr | decodeCsrReq |
    decodeContextWrite | decodeCompReq)
  private val curDataType = csr.sel.ctrl.DataType
  private val curAType = NeoMatDataType.aType(curDataType)
  private val curIsBF16 = NeoMatDataType.isBF16(curDataType)
  private val curIs16BitFloat = NeoMatDataType.is16BitClass(curAType)
  private val invalidDataType = decodeTaskSplit && !NeoMatDataType.isSupported(curDataType)
  private val legalTask = decodeTaskSplit && !invalidDataType
  private val decodeIllegal = decodeBaseIllegal

  val scaleABasePtrs = RegInit(VecInit(Seq.fill(matParams.tcsrBanks)(0.U(matParams.addrWidth.W))))
  val scaleBBasePtrs = RegInit(VecInit(Seq.fill(matParams.tcsrBanks)(0.U(matParams.addrWidth.W))))
  private val setptrGroup = instReq.bits.instWord(27, 25)
  private val physicalGroupBits = log2Ceil(matParams.tcsrBanks)
  private val setptrPhysicalGroupWide = setptrGroup +& csr.context.matTMap.tcsrBase
  private val setptrPhysicalGroup = setptrPhysicalGroupWide(physicalGroupBits - 1, 0)
  private val setptrFire = instReq.fire && decodeSetPtr
  // setptr publishes a pointer value for future task admissions.  Every
  // admitted task already carries an absolute scale address snapshot, so it
  // must not cancel or flush scale requests belonging to the live task.
  when(setptrFire) {
    scaleABasePtrs(setptrPhysicalGroup) := instReq.bits.rs1Data(matParams.addrWidth - 1, 0)
    scaleBBasePtrs(setptrPhysicalGroup) := instReq.bits.rs2Data(matParams.addrWidth - 1, 0)
  }

  // SB
  sb.instReq.bits := instReq.bits
  sb.instReq.valid := instReq.valid & decodeCompReq
  sb.instIssue := taskGen.cmdIn.fire
  sb.instCommit := pp.finish
  sb.sbComp <> io.sbComp

  // Invalid datatype tasks complete as side-effect-free no-ops.  A small event
  // counter serializes the rare cycle in which a real completion and a no-op
  // completion arrive together, so neither finish event is lost.
  private val invalidTaskFire = instReq.fire && invalidDataType
  private val finishPending = RegInit(0.U(3.W))
  private val finishArrivals = pp.finish.asUInt +& invalidTaskFire.asUInt
  private val finishAvailable = finishPending +& finishArrivals
  io.finish := finishAvailable =/= 0.U
  finishPending := Mux(io.finish, finishAvailable - 1.U, finishAvailable)
  chisel3.assert(finishAvailable <= 7.U,
    "MAT finish event counter overflowed.")

  // CSR
  csr.instReq.bits  := instReq.bits
  csr.instReq.valid := instReq.valid & (decodeCsrReq | decodeContextWrite)

  RVTIntPlacer(
    "neomat_decode_error",
    instReq.fire && decodeIllegal,
    instReq.bits.instWord(31, 0)
  )
  RVTIntPlacer(
    "neomat_datatype_error",
    instReq.fire && invalidDataType,
    curDataType
  )

  // Resp Arb
  private val respArb = Module(new RRArbiter(io.instResp.bits.cloneType, 2, initLastGrant = true)).io
  io.instResp <> respArb.out
  respArb.in(0) <> csr.instResp
  respArb.in(1) <> sb.instResp

  // unified task generator cmdIn generation
  private val taskIsConv = decodeConvTaskSplit
  private val taskCmdReady = taskGen.cmdIn.ready
  private val matTaskM = csr.sel.ctrl.M + 1.U
  private val matTaskN = csr.sel.ctrl.N + 1.U
  private val matTaskKBytes = Mux(curIs16BitFloat, (csr.sel.ctrl.K << 1) + 2.U, csr.sel.ctrl.K + 1.U)

  private val taskLogicalGroup = instReq.bits.instWord(27, 25)
  private val taskPhysicalGroupWide = taskLogicalGroup +& csr.context.matTMap.tcsrBase
  private val taskPhysicalGroup = taskPhysicalGroupWide(physicalGroupBits - 1, 0)
  csr.sel.addr := taskLogicalGroup
  csr.sel.read := instReq.fire && legalTask
  csr.sel.info := instReq.bits.instWord(31, 0)
  taskGen.cmdIn.valid := instReq.valid && legalTask
  taskGen.cmdIn.bits.dataType := curDataType
  taskGen.cmdIn.bits.bf16 := curIsBF16
  taskGen.cmdIn.bits.mma := instReq.bits.instWord(12)
  taskGen.cmdIn.bits.aBaseAddr := instReq.bits.rs1Data
  taskGen.cmdIn.bits.bBaseAddr := instReq.bits.rs2Data
  taskGen.cmdIn.bits.cBaseAddr := instReq.bits.rdData
  taskGen.cmdIn.bits.aScaleBaseAddr := scaleABasePtrs(taskPhysicalGroup)
  taskGen.cmdIn.bits.bScaleBaseAddr := scaleBBasePtrs(taskPhysicalGroup)
  taskGen.cmdIn.bits.aScaleBlockStride := csr.sel.ctrl.AScaleBlockStride
  taskGen.cmdIn.bits.bScaleBlockStride := csr.sel.ctrl.BScaleBlockStride
  taskGen.cmdIn.bits.hiStride := Mux(taskIsConv, csr.sel.ctrl.hiStride, 0.U)
  taskGen.cmdIn.bits.wiStride := Mux(taskIsConv, csr.sel.ctrl.wiStride, csr.sel.ctrl.AStride)
  taskGen.cmdIn.bits.coStride := Mux(taskIsConv, csr.sel.ctrl.coStride, csr.sel.ctrl.BStride)
  taskGen.cmdIn.bits.hkStride := Mux(taskIsConv, csr.sel.ctrl.hkStride, 0.U)
  taskGen.cmdIn.bits.wkStride := Mux(taskIsConv, csr.sel.ctrl.wkStride, 0.U)
  taskGen.cmdIn.bits.hoStride := Mux(taskIsConv, csr.sel.ctrl.hoStride, 0.U)
  taskGen.cmdIn.bits.woStride := Mux(taskIsConv, csr.sel.ctrl.woStride, csr.sel.ctrl.CStride)
  taskGen.cmdIn.bits.taskHi := Mux(taskIsConv, csr.sel.ctrl.taskHi, 1.U)
  taskGen.cmdIn.bits.taskWi := Mux(taskIsConv, csr.sel.ctrl.taskWi, matTaskM)
  taskGen.cmdIn.bits.taskCi := Mux(taskIsConv, Mux(curIs16BitFloat, csr.sel.ctrl.taskCi << 1, csr.sel.ctrl.taskCi), matTaskKBytes)
  taskGen.cmdIn.bits.taskCo := Mux(taskIsConv, csr.sel.ctrl.taskCo, matTaskN)
  taskGen.cmdIn.bits.taskHk := Mux(taskIsConv, csr.sel.ctrl.taskHk, 1.U)
  taskGen.cmdIn.bits.taskWk := Mux(taskIsConv, csr.sel.ctrl.taskWk, 1.U)
  taskGen.cmdIn.bits.taskHo := Mux(taskIsConv, csr.sel.ctrl.taskHo, 1.U)
  taskGen.cmdIn.bits.taskWo := Mux(taskIsConv, csr.sel.ctrl.taskWo, matTaskM)
  taskGen.cmdIn.bits.strideH := Mux(taskIsConv, csr.sel.ctrl.strideH, 1.U)
  taskGen.cmdIn.bits.strideW := Mux(taskIsConv, csr.sel.ctrl.strideW, 1.U)
  taskGen.cmdIn.bits.dilationH := Mux(taskIsConv, csr.sel.ctrl.dilationH, 1.U)
  taskGen.cmdIn.bits.dilationW := Mux(taskIsConv, csr.sel.ctrl.dilationW, 1.U)
  taskGen.cmdIn.bits.padU := Mux(taskIsConv, csr.sel.ctrl.padU, 0.U)
  taskGen.cmdIn.bits.padL := Mux(taskIsConv, csr.sel.ctrl.padL, 0.U)
  taskGen.cmdIn.bits.strideDilationH := Mux(taskIsConv,
    csr.sel.ctrl.strideDilationH,
    0.U)
  taskGen.cmdIn.bits.strideDilationW := Mux(taskIsConv,
    csr.sel.ctrl.strideDilationW,
    csr.sel.ctrl.AStride)
  taskGen.cmdIn.bits.ASwizzleMBS := csr.sel.ctrl.ASwizzleMBS
  taskGen.cmdIn.bits.BSwizzleMBS := csr.sel.ctrl.BSwizzleMBS
  taskGen.cmdIn.bits.CSwizzleMBS := csr.sel.ctrl.CSwizzleMBS
  taskGen.cmdIn.bits.uramRange := csr.context.uramRange
  taskGen.cmdIn.bits.persistentMode := 0.U

  // task generator connection
  exe.ldA <> taskGen.ldA
  taskGen.ldAAck := exe.ldAAck
  taskGen.ldARelease := exe.ldARelease

  exe.ldB <> taskGen.ldB
  taskGen.ldBAck := exe.ldBAck
  taskGen.ldBRelease := exe.ldBRelease

  exe.calc <> taskGen.calc

  // pp connection
  pp.cmdIn <> taskGen.pp
  taskGen.ppAlloc <> pp.ppAlloc
  pp.result  <> exe.result

  // mem connection
  exe.busAReq  <> uramARead.busRReq
  exe.busAResp <> uramARead.busRResp
  exe.busBReq  <> uramBRead.busRReq
  exe.busBResp <> uramBRead.busRResp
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

  instReq.ready := (legalTask && taskCmdReady) |
    invalidDataType |
    decodeSetPtr |
    ((decodeCsrReq | decodeContextWrite) & csr.instReq.ready) |
    (decodeCompReq   & sb.instReq.ready) | decodeIllegal
  MbistPipeline.PlaceMbistPipeline(3, "MatTopMbistPipeline", true)
}


class MatTestTop(matParams: MatParams) extends Module {
  private val mat = Module(new MatTop(matParams)).io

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
      MNKWidth = 16, sM = 2, sN = 2, sK = 16,
      cM = 16, cN = 8, wE = 9, wF = 25,
      tcsrBanks = 8, uramParms = uramParams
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
