package rvtng.top

import chisel3._
import chisel3.util._
import rvtng.bus.{TLBundle, TLBundleParameters, AXI4ToURAM, AXI4Bundle, AXI4BundleParameters, DPIAXI4}
import rvtng.neovec.{VecParams, NeoVecTop}
import rvtng.neomat.{MatParams, MatTop}
import rvtng.dma.{DMAParams, DMATop}
import rvtng.neouram.{URAMParms, PartialURAM}
import rvtng.utils.{genPipe, PerformanceCounterUnit, RVTPerfEvent, RVTPerfPlacer}
import freechips.rocketchip.amba.apb.APBBundleParameters
import _root_.circt.stage.ChiselStage

// Full 8-TFlops/GHz/Core Implementation
class RVTNGTop(
  matParams: MatParams, 
  dmaParams: DMAParams,
  vecParams: VecParams,
  axi4Params: AXI4BundleParameters,
  uramParams: URAMParms,
  name: String = "RVTNGTop") extends Module {
  RVTPerfPlacer.clear()

  // 实例化 MAT、Vec、DMA、URAM，并完成顶层指令分发、Scoreboard 实现。
  val mat = Module(new MatTop(matParams)).io
  val dma = Module(new DMATop(dmaParams, true)).io
  val vec = Module(new NeoVecTop(vecParams)).io
  val axi2u = Module(new AXI4ToURAM(axi4Params, uramParams)).io
  val uram = PartialURAM(mat.uramIfs ++ dma.uramIfs ++ vec.uramIfs ++ Seq(axi2u.uramIf))
  // Scoreboard
  private val sb = Module(new RVTNGScoreBoard(8, 3))

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val axi4 = dma.axi4.map(i => IO(i.cloneType))
  val axi4s = IO(Flipped(axi2u.axi4.cloneType))
  val perf = IO(Output(new RVTPerfEvent))
  axi2u.axi4 <> axi4s

  override def desiredName: String = name
  // Instruction Dispatch logic
  private val disp = Module(new RVTNGInstDispatch)
  disp.instReq  <> instReq
  disp.instResp <> instResp
  mat.instReq <> disp.matReq
  mat.instResp <> disp.matResp
  mat.sbComp <> sb.sbComp(0)
  vec.instReq <> disp.macroReq
  vec.instResp <> disp.macroResp
  vec.sbComp <> sb.sbComp(1)
  dma.instReq <> disp.dmaReq
  dma.instResp <> disp.dmaResp
  dma.sbComp <> sb.sbComp(2)
  dma.axi4.foreach{i => axi4.foreach{j => i <> j}}
  axi4.foreach { bus =>
    RVTPerfPlacer("memoryReadEvent", bus.r.valid && bus.r.ready)
    RVTPerfPlacer("memoryWriteEvent", bus.w.valid && bus.w.ready)
  }
  // Scoreboard Connection
  sb.instReq <> disp.sbReq
  sb.instResp <> disp.sbResp

  perf := genPipe(RVTPerfPlacer.gen(), 4)(4)
}

object RVTNGTop extends App {
  private val matParams = MatParams(cM = 16, cN = 8, cK = 32)
  private val dmaParams = DMAParams()
  private val vecParams = VecParams()
  private val axi4sParms = AXI4BundleParameters(
    addressBits = dmaParams.addressBits, dataBits = dmaParams.dataBits, idBits = dmaParams.sourceBits
  )
  private val uramParams = URAMParms()
  ChiselStage.emitSystemVerilog(
    new RVTNGTop(matParams, dmaParams, vecParams, axi4sParms, uramParams),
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

class RVTNGTestTop() extends Module {
  private val uramParams = URAMParms(implTarget = "EMU")
  private val matParams = MatParams(cM = 16, cN = 8, cK = 32, uramParms = uramParams)
  private val dmaParams = DMAParams(uramParams = uramParams)
  private val vecParams = VecParams(uramParms = uramParams)
  
  private val axi4Parms = AXI4BundleParameters(
    addressBits = dmaParams.addressBits, dataBits = dmaParams.dataBits, idBits = dmaParams.sourceBits
  )
  private val axi4sParms = AXI4BundleParameters(
    addressBits = dmaParams.addressBits, dataBits = dmaParams.dataBits, idBits = dmaParams.sourceBits
  )
  private val core = Module(new RVTNGTop(matParams, dmaParams, vecParams, axi4sParms, uramParams))

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val axi4s = IO(Flipped(new AXI4Bundle(axi4sParms)))
  // DPI Instance
  private val axi4 = Module(new DPIAXI4(axi4Parms, 0)).axi
  private val pcu = Module(
    new PerformanceCounterUnit(
      nCores = 1,
      eventType = new RVTPerfEvent,
      apbParams = APBBundleParameters(addrBits = 16, dataBits = 64)
    )
  )

  core.instReq <> instReq
  core.instResp <> instResp
  core.axi4.foreach { dmaAxi => axi4 <> dmaAxi }
  core.axi4s <> axi4s
  pcu.io.events(0) := core.perf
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
  ChiselStage.emitSystemVerilog(
    new RVTNGTestTop(),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/RVTNGTestTop"
    )
  )
}
