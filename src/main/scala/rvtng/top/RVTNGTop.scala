package rvtng.top

import chisel3._
import chisel3.util._
import rvtng.bus.{AXI4ToURAM, AXI4URAMUser, DPIAXI4}
import rvtng.flexvec.{FlexVecTop, VecParams}
import rvtng.neomat.{MatParams, MatTop}
import rvtng.neovec.{NeoVecTop, VecParams => NeoVecParams}
import rvtng.neodma.{NeoDMAParams, NeoDMATop}
import rvtng.neouram.{URAMParms, PartialURAM}
import rvtng.utils.{
  genPipe,
  PerformanceCounterUnit,
  RVTNGPerformanceEvent,
  RVTIntHandler,
  RVTIntPlacer,
  RVTIntRequest,
  RVTPerfEvent,
  RVTPerfPlacer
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
  enableMacro: Boolean = true
)

object RVTNGTopConfig {
  def fromSystemProperties(prefix: String = "rvtng."): RVTNGTopConfig = {
    def bool(name: String, default: Boolean): Boolean =
      sys.props.get(prefix + name).map(_.toBoolean).getOrElse(default)

    RVTNGTopConfig(
      enableMat = bool("enableMat", true),
      enableLSU = bool("enableLSU", true),
      enableVec = bool("enableVec", true),
      enableMacro = bool("enableMacro", true)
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
  name: String = "RVTNGTop") extends Module {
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
  private val sb = Module(new RVTNGScoreBoard(8, 4))

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val interrupt = IO(Output(Bool()))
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
  disp.instReq  <> instReq
  disp.instResp <> instResp

  private val matDecodeError = WireDefault(0.U.asTypeOf(new RVTIntRequest))
  private val dmaDecodeError = WireDefault(0.U.asTypeOf(new RVTIntRequest))
  private val flexVecDecodeError = WireDefault(0.U.asTypeOf(new RVTIntRequest))
  private val neoVecDecodeError = WireDefault(0.U.asTypeOf(new RVTIntRequest))
  mat.foreach(m => matDecodeError := m.decodeError)
  dma.foreach(d => dmaDecodeError := d.decodeError)
  vec.foreach(v => flexVecDecodeError := v.decodeError)
  macroUnit.foreach(m => neoVecDecodeError := m.decodeError)

  RVTIntPlacer("instruction_decode_error", disp.decodeError)
  RVTIntPlacer("neomat_decode_error", matDecodeError)
  RVTIntPlacer("neodma_decode_error", dmaDecodeError)
  RVTIntPlacer("flexvec_decode_error", flexVecDecodeError)
  RVTIntPlacer("neovec_decode_error", neoVecDecodeError)
  private val intHandler = Module(new RVTIntHandler)
  intHandler.instReq <> disp.intReq
  intHandler.instResp <> disp.intResp
  interrupt := intHandler.interrupt
  mat match {
    case Some(m) =>
      m.instReq <> disp.matReq
      m.instResp <> disp.matResp
      m.sbComp <> sb.sbComp(0)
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
      v.instReq <> disp.vecReq
      v.instResp <> disp.vecResp
      v.sbComp <> sb.sbComp(1)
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
      m.instReq <> disp.macroReq
      m.instResp <> disp.macroResp
      m.sbComp <> sb.sbComp(3)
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
      d.instReq <> disp.dmaReq
      d.instResp <> disp.dmaResp
      d.sbComp <> sb.sbComp(2)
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

  perf := genPipe(RVTPerfPlacer.gen(), 4)(4)
  // MbistPipeline.PlaceMbistPipeline(6, "RVTNGTopMBist", true)
  SramHelper.sramCtrlQueue.enqueue(matRamctl)
  SramHelper.sramCtrlQueue.enqueue(dmaRamctl)
  SramHelper.sramCtrlQueue.enqueue(vecRamctl)
  SramHelper.sramCtrlQueue.enqueue(uramRamctl)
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
      "-repl-seq-mem",
      "--repl-seq-mem-file=ext_mem.conf",
      "--split-verilog",
      "-o=generated/RVTNGTop"
    )
  )
}

class RVTNGTestTop(config: RVTNGTopConfig) extends Module {
  def this() = this(RVTNGTopConfig.fromSystemProperties())

  private val uramParams = URAMParms(implTarget = "EMU")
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

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val interrupt = IO(Output(Bool()))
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

object RVTNGTestTop extends App {
  private val config = RVTNGTopConfig.fromSystemProperties()
  ChiselStage.emitSystemVerilog(
    new RVTNGTestTop(config),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/RVTNGTestTop"
    )
  )
}
