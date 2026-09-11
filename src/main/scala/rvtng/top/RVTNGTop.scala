package rvtng.top

import chisel3._
import chisel3.util._
import rvtng.bus.{AXI4ToURAM, AXI4URAMUser, DPIAXI4}
import rvtng.flexvec.{FlexVecTop, VecParams}
import rvtng.neomat.{MatParams, MatTop}
import rvtng.neovec.{NeoVecTop, VecParams => NeoVecParams}
import rvtng.neodma.{NeoDMAParams, NeoDMATop}
import rvtng.neouram.{URAMParms, PartialURAM}
import rvtng.res.{ResourceLocalScheduler, ShareResourcePort}
import rvtng.utils.{
  genPipe,
  PerformanceCounterUnit,
  ProduceOutstandingTracker,
  RVTGlobalControlStatusRegisters,
  RVTNGPerformanceEvent,
  RVTIntHandler,
  RVTIntPlacer,
  RVTPerfEvent,
  RVTPerfPlacer,
  TensorInstWatchdog
}
import freechips.rocketchip.amba.apb.APBBundleParameters
import _root_.circt.stage.ChiselStage
import xs.utils.mbist.MbistPipeline

import freechips.rocketchip.amba.axi4._
import xs.utils.sram.{SramCtrlBundle, SramHelper}

case class RVTNGTopConfig(
  enableMat: Boolean = true,
  enableLSU: Boolean = true,
  enableVec: Boolean = true,
  enableMacro: Boolean = true,
  resourceIssueEntries: Int = 16,
  resourceWaitEntries: Int = 64
)

object RVTNGTopConfig {
  def fromSystemProperties(prefix: String = "rvtng."): RVTNGTopConfig = {
    def bool(name: String, default: Boolean): Boolean =
      sys.props.get(prefix + name).map(_.toBoolean).getOrElse(default)

    RVTNGTopConfig(
      enableMat = bool("enableMat", true),
      enableLSU = bool("enableLSU", true),
      enableVec = bool("enableVec", true),
      enableMacro = bool("enableMacro", true),
      resourceIssueEntries = sys.props.get(prefix + "resourceIssueEntries").map(_.toInt).getOrElse(16),
      resourceWaitEntries = sys.props.get(prefix + "resourceWaitEntries").map(_.toInt).getOrElse(64)
    )
  }
}

// Full 8-TFlops/GHz/Core Implementation
class RVTNGTop(
  matParams: MatParams, 
  dmaParams: NeoDMAParams,
  vecParams: VecParams,
  macroParams: NeoVecParams,
  axi4Params: AXI4BundleParameters,
  uramParams: URAMParms,
  config: RVTNGTopConfig = RVTNGTopConfig(),
  name: String = "RVTNGTop") extends Module with RequireAsyncReset {
  RVTPerfPlacer.clear()
  RVTIntPlacer.clear()

  // 实例化 MAT、Vec、DMA、URAM，并完成顶层指令分发、Scoreboard 实现。
  private val mat = if (config.enableMat) Some(Module(new MatTop(matParams)).io) else None
  val matRamctl = Wire(new SramCtrlBundle)
  matRamctl := DontCare
  SramHelper.genSramCtrlBundleTop() := matRamctl
  private val dma = if (config.enableLSU) Some(Module(new NeoDMATop(dmaParams))) else None
  val dmaRamctl = Wire(new SramCtrlBundle)
  dmaRamctl := DontCare
  SramHelper.genSramCtrlBundleTop() := dmaRamctl
  private val vec = if (config.enableVec) Some(Module(new FlexVecTop(vecParams)).io) else None
  val vecRamctl = Wire(new SramCtrlBundle)
  vecRamctl := DontCare
  SramHelper.genSramCtrlBundleTop() := vecRamctl
  private val macroUnit = if (config.enableMacro) Some(Module(new NeoVecTop(macroParams)).io) else None
  val axi2u = Module(new AXI4ToURAM(axi4Params, uramParams)).io
  private val matUramIfs = mat.toSeq.flatMap(_.uramIfs)
  private val dmaUramIfs = dma.toSeq.flatMap(_.uram.toSeq)
  private val vecUramIfs = vec.toSeq.flatMap(_.uramIfs)
  private val macroUramIfs = macroUnit.toSeq.flatMap(_.uramIfs)
  val uram = PartialURAM(matUramIfs ++ dmaUramIfs ++ vecUramIfs ++ macroUramIfs ++ Seq(axi2u.uramIf))
  val uramRamctl = Wire(new SramCtrlBundle)
  uramRamctl := DontCare
  SramHelper.genSramCtrlBundleTop() := uramRamctl
  // Scoreboard
  private val sb = Module(new RVTNGScoreBoard(16, 4))
  private val unitIds = Seq(2, 3, 1, 4)
  private val enabledUnits = Seq(config.enableMat, config.enableVec, config.enableLSU, config.enableMacro)
  private val activeUnitIds = unitIds.zip(enabledUnits).collect { case (id, true) => id }
  private val resource = Module(new ResourceLocalScheduler(
    unitIds = activeUnitIds,
    issueEntries = config.resourceIssueEntries,
    waitEntries = config.resourceWaitEntries
  ))

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val interrupt = IO(Output(Bool()))
  // 每核只例化 LocalScheduler；Cluster 将这些端口连接到同一个 ResourceGlobalMgr。
  val sharedResource = IO(new ShareResourcePort)
  // val resourceClear = IO(Input(Bool()))
  val axi4 = dma.toSeq.map(d => IO(d.axi.cloneType))
  val axi4s = IO(Flipped(axi2u.axi4.cloneType))
  val perf = IO(Output(new RVTPerfEvent))
  axi2u.axi4 <> axi4s

  override def desiredName: String = name
  // Instruction Dispatch logic
  private val disp = Module(new RVTNGInstDispatch(
    enableMat = config.enableMat,
    enableLSU = config.enableLSU,
    enableVec = config.enableVec,
    enableMacro = config.enableMacro
  ))
  private val instWatchdog = Module(new TensorInstWatchdog)
  instWatchdog.io.in <> instReq
  disp.instReq <> instWatchdog.io.out
  RVTIntPlacer("tensor_inst_watchdog_timeout", instWatchdog.io.timeout)
  disp.instResp <> instResp

  resource.io.instReq <> disp.resourceReq
  resource.io.instResp <> disp.resourceResp
  resource.io.shared <> sharedResource
  resource.io.clear := false.B
  sb.resourceToken <> resource.io.token
  resource.io.tokenExt := sb.tokenExt
  RVTIntPlacer("resource_scheduler_error", resource.io.error, resource.io.errorAddr)

  // Resource Produce 的登记与向单元转发共用一次握手，前端不能让后继指令越过它。
  // 完成端按随指令保存的 isResource 分流，普通 Produce 继续进入原 Scoreboard。
  private val resourceProduceReady = WireDefault(VecInit(Seq.fill(unitIds.size)(false.B)))
  resource.io.produceReq.ready := resourceProduceReady.asUInt.orR
  private def connectUnit(
    index: Int,
    unitReq: DecoupledIO[TensorInst], unitResp: DecoupledIO[TensorResp],
    completion: DecoupledIO[ScoreboardComp],
    dispatchReq: DecoupledIO[TensorInst], dispatchResp: DecoupledIO[TensorResp]
  ): Unit = {
    val selected = resource.io.produceReq.bits.instWord(16, 13) === unitIds(index).U
    val resourceValid = resource.io.produceReq.valid && selected
    unitReq.valid := dispatchReq.valid || resourceValid
    unitReq.bits := Mux(resourceValid, resource.io.produceReq.bits, dispatchReq.bits)
    dispatchReq.ready := unitReq.ready && !resourceValid
    resourceProduceReady(index) := selected && unitReq.ready
    unitResp <> dispatchResp
    assert(!(dispatchReq.valid && resourceValid), "Resource Produce bypassed instruction order")

    val resourceComp = resource.io.sbComp(activeUnitIds.indexOf(unitIds(index)))
    sb.sbComp(index).valid := completion.valid && !completion.bits.isResource
    sb.sbComp(index).bits := completion.bits
    resourceComp.valid := completion.valid && completion.bits.isResource
    resourceComp.bits := completion.bits
    completion.ready := Mux(completion.bits.isResource, resourceComp.ready, sb.sbComp(index).ready)
  }

  mat match {
    case Some(m) =>
      connectUnit(0, m.instReq, m.instResp, m.sbComp, disp.matReq, disp.matResp)
    case None =>
      disp.matReq.ready := true.B
      disp.matResp.valid := false.B
      disp.matResp.bits := DontCare
      sb.sbComp(0).valid := false.B
      sb.sbComp(0).bits := DontCare
      assert(!disp.matReq.fire, "RVTNGTop received a MAT instruction while MAT is disabled")
  }
  vec match {
    case Some(v) =>
      connectUnit(1, v.instReq, v.instResp, v.sbComp, disp.vecReq, disp.vecResp)
    case None =>
      disp.vecReq.ready := true.B
      disp.vecResp.valid := false.B
      disp.vecResp.bits := DontCare
      sb.sbComp(1).valid := false.B
      sb.sbComp(1).bits := DontCare
      assert(!disp.vecReq.fire, "RVTNGTop received a Vec instruction while Vec is disabled")
  }
  macroUnit match {
    case Some(m) =>
      connectUnit(3, m.instReq, m.instResp, m.sbComp, disp.macroReq, disp.macroResp)
    case None =>
      disp.macroReq.ready := true.B
      disp.macroResp.valid := false.B
      disp.macroResp.bits := DontCare
      sb.sbComp(3).valid := false.B
      sb.sbComp(3).bits := DontCare
      assert(!disp.macroReq.fire, "RVTNGTop received a Macro instruction while Macro is disabled")
  }
  dma match {
    case Some(d) =>
      connectUnit(2, d.instReq, d.instResp, d.sbComp, disp.dmaReq, disp.dmaResp)
      axi4.foreach(topAxi => d.axi <> topAxi)
    case None =>
      disp.dmaReq.ready := true.B
      disp.dmaResp.valid := false.B
      disp.dmaResp.bits := DontCare
      sb.sbComp(2).valid := false.B
      sb.sbComp(2).bits := DontCare
      assert(!disp.dmaReq.fire, "RVTNGTop received an LSU/DMA instruction while LSU is disabled")
  }
  axi4.foreach { bus =>
    RVTPerfPlacer("memoryReadEvent", bus.r.valid && bus.r.ready)
    RVTPerfPlacer("memoryWriteEvent", bus.w.valid && bus.w.ready)
  }
  // Scoreboard Connection
  sb.instReq <> disp.sbReq
  sb.instResp <> disp.sbResp

  private def isLocalProduce(inst: UInt, unitId: Int): Bool =
    inst(31, 23) === 0.U && inst(22, 13) === unitId.U && !inst(12)

  private val produceOutstanding = Module(new ProduceOutstandingTracker)
  produceOutstanding.io.issue := VecInit(Seq(
    disp.matReq.fire && isLocalProduce(disp.matReq.bits.instWord, unitId = 2),
    disp.vecReq.fire && isLocalProduce(disp.vecReq.bits.instWord, unitId = 3),
    disp.dmaReq.fire && isLocalProduce(disp.dmaReq.bits.instWord, unitId = 1),
    disp.macroReq.fire && isLocalProduce(disp.macroReq.bits.instWord, unitId = 4)
  ))
  produceOutstanding.io.response := VecInit(Seq(
    sb.sbComp(0).fire,
    sb.sbComp(1).fire,
    sb.sbComp(2).fire,
    sb.sbComp(3).fire
  ))

  perf := genPipe(RVTPerfPlacer.gen(), 4)(4)
  // MbistPipeline.PlaceMbistPipeline(6, "RVTNGTopMBist", true)
  SramHelper.sramCtrlQueue.enqueue(matRamctl)
  SramHelper.sramCtrlQueue.enqueue(dmaRamctl)
  SramHelper.sramCtrlQueue.enqueue(vecRamctl)
  SramHelper.sramCtrlQueue.enqueue(uramRamctl)

  private val globalCsr = Module(new RVTGlobalControlStatusRegisters)
  globalCsr.instReq <> disp.intReq
  globalCsr.instResp <> disp.intResp
  globalCsr.produceOutstanding := produceOutstanding.io.status
  interrupt := globalCsr.interrupt
}

object RVTNGTop extends App {
  private val config = RVTNGTopConfig.fromSystemProperties()
  private val uramParams = URAMParms()
  private val matParams = MatParams(
    addrWidth = uramParams.addrWidth,
    cM = 16,
    cN = 8,
    cK = 32,
    uramParms = uramParams
  )
  private val dmaParams = NeoDMAParams(uramParams = uramParams)
  private val vecParams = VecParams(uramParms = uramParams)
  private val macroParams = NeoVecParams(uramParms = uramParams)
  private val axi4sParms = AXI4URAMUser.bundleParameters(
    addrBits = dmaParams.addressBits,
    dataBits = dmaParams.dataBits,
    idBits = dmaParams.log2MaxOutStanding
  )
  ChiselStage.emitSystemVerilog(
    new RVTNGTop(matParams, dmaParams, vecParams, macroParams, axi4sParms, uramParams, config),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--emit-separate-always-blocks",
      "-repl-seq-mem",
      "--repl-seq-mem-file=ext_mem.conf",
      "--split-verilog",
      "-o=generated/RVTNGTop"
    )
  )
  RVTIntHandler.exportCsv(
    sys.props.getOrElse("rvtng.interruptCsv", "generated/RVTNGTop.interrupts.csv")
  )
}

abstract class RVTNGDemoTopBase(
  config: RVTNGTopConfig,
  implTarget: String,
  topName: String
) extends Module with RequireAsyncReset {
  private val uramParams = URAMParms(implTarget = implTarget)
  private val matParams = MatParams(
    addrWidth = uramParams.addrWidth,
    cM = 16,
    cN = 8,
    cK = 32,
    uramParms = uramParams,
    implTarget = implTarget
  )
  private val dmaParams = NeoDMAParams(uramParams = uramParams)
  private val vecParams = VecParams(uramParms = uramParams)
  private val macroParams = NeoVecParams(uramParms = uramParams)
  
  private val axi4Parms = AXI4URAMUser.bundleParameters(
    addrBits = dmaParams.addressBits,
    dataBits = dmaParams.dataBits,
    idBits = dmaParams.log2MaxOutStanding
  )
  private val axi4sParms = AXI4URAMUser.bundleParameters(
    addrBits = dmaParams.addressBits,
    dataBits = dmaParams.dataBits,
    idBits = dmaParams.log2MaxOutStanding
  )
  private val core = Module(new RVTNGTop(matParams, dmaParams, vecParams, macroParams, axi4sParms, uramParams, config))

  override def desiredName: String = topName

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val interrupt = IO(Output(Bool()))
  val sharedResource = IO(new ShareResourcePort)
  // val resourceClear = IO(Input(Bool()))
  val axi4s = IO(Flipped(new AXI4Bundle(axi4sParms)))
  // DPI Instance
  private val axi4 = if (config.enableLSU) Some(Module(new DPIAXI4(axi4Parms, 0)).axi) else None
  private val pcu = Module(
    new PerformanceCounterUnit(
      nCores = 1,
      eventType = new RVTNGPerformanceEvent,
      apbParams = APBBundleParameters(addrBits = 16, dataBits = 64)
    )
  )

  core.instReq <> instReq
  core.instResp <> instResp
  interrupt := core.interrupt
  core.sharedResource <> sharedResource
  // core.resourceClear := resourceClear
  core.axi4.foreach { dmaAxi => axi4.foreach(_ <> dmaAxi) }
  core.axi4s <> axi4s
  pcu.io.events(0).core := core.perf
  pcu.io.events(0).axiSlave.read := axi4s.r.fire
  pcu.io.events(0).axiSlave.write := axi4s.w.fire
  pcu.io.apb.psel := false.B
  pcu.io.apb.penable := false.B
  pcu.io.apb.pwrite := false.B
  pcu.io.apb.paddr := 0.U
  pcu.io.apb.pprot := 0.U
  pcu.io.apb.pwdata := 0.U
  pcu.io.apb.pstrb := 0.U
  pcu.io.apb.pauser := DontCare
}

class RVTNGTestTop(config: RVTNGTopConfig)
    extends RVTNGDemoTopBase(config, implTarget = "EMU", topName = "RVTNGTestTop") {
  def this() = this(RVTNGTopConfig.fromSystemProperties())
}

class RVTNGTopDemo(config: RVTNGTopConfig)
    extends RVTNGDemoTopBase(config, implTarget = "ASIC", topName = "RVTNGTopDemo") {
  def this() = this(RVTNGTopConfig.fromSystemProperties())
}

object RVTNGTestTop extends App {
  private val config = RVTNGTopConfig.fromSystemProperties()
  ChiselStage.emitSystemVerilog(
    new RVTNGTestTop(config),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--emit-separate-always-blocks",
      "--split-verilog",
      "-o=generated/RVTNGTestTop"
    )
  )
}
