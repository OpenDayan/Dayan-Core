package rvtng.top

import chisel3._
import chisel3.util._
import rvtng.bus.{TLBundle, TLBundleParameters, TilelinkUHToURAM, AXI4Bundle, AXI4BundleParameters, DPIAXI4}
import rvtng.neovec.{VecParams, NeoVecTop}
import rvtng.neomat.{MatParams, MatTop}
import rvtng.dma.{DMAParams, DMATop}
import rvtng.neouram.{URAMParms, PartialURAM}
import _root_.circt.stage.ChiselStage

// Full 8-TFlops/GHz/Core Implementation
class RVTNGTop(
  matParams: MatParams, 
  dmaParams: DMAParams,
  vecParams: VecParams,
  tlParams: TLBundleParameters,
  uramParams: URAMParms,
  name: String = "RVTNGTop") extends Module {
  // 实例化 MAT、Vec、DMA、URAM，并完成顶层指令分发、Scoreboard 实现。
  val mat = Module(new MatTop(matParams)).io
  val dma = Module(new DMATop(dmaParams, true)).io
  val vec = Module(new NeoVecTop(vecParams)).io
  val tl2u = Module(new TilelinkUHToURAM(tlParams, uramParams)).io
  val uram = PartialURAM(mat.uramIfs ++ dma.uramIfs ++ vec.uramIfs ++ Seq(tl2u.uramIf))
  // Scoreboard
  private val sb = Module(new RVTNGScoreBoard(8, 3))

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val axi4 = dma.axi4.map(i => IO(i.cloneType))
  val tl = IO(Flipped(tl2u.tl.cloneType))
  tl2u.tl <> tl

  override def desiredName: String = name
  // Instruction Dispatch logic
  private val disp = Module(new RVTNGInstDispatch)
  disp.instReq  <> instReq
  disp.instResp <> instResp
  mat.instReq <> disp.matReq
  mat.instResp <> disp.matResp
  mat.sbComp <> sb.sbComp(0)
  disp.vecReq.ready := 1.B
  disp.vecResp.valid := 0.B
  disp.vecResp.bits := DontCare
  vec.instReq <> disp.vpuReq
  vec.instResp <> disp.vpuResp
  vec.sbComp <> sb.sbComp(1)
  dma.instReq <> disp.dmaReq
  dma.instResp <> disp.dmaResp
  dma.sbComp <> sb.sbComp(2)
  dma.axi4.foreach{i => axi4.foreach{j => i <> j}}
  // Scoreboard Connection
  sb.instReq <> disp.sbReq
  sb.instResp <> disp.sbResp
}

object RVTNGTop extends App {
  private val matParams = MatParams(cM = 16, cN = 8, cK = 32)
  private val dmaParams = DMAParams()
  private val vecParams = VecParams()
  private val tlParms = TLBundleParameters(
    addressBits = dmaParams.addressBits, dataBits = 256, sourceBits = dmaParams.sourceBits, sinkBits = 1,
    sizeBits = log2Ceil(256 / 8) , hasBCE = false
  )
  private val uramParams = URAMParms()
  ChiselStage.emitSystemVerilog(
    new RVTNGTop(matParams, dmaParams, vecParams, tlParms, uramParams),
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
  private val matParams = MatParams(cM = 16, cN = 8, cK = 32)
  private val dmaParams = DMAParams()
  private val vecParams = VecParams()
  private val tlParms = TLBundleParameters(
    addressBits = dmaParams.addressBits, dataBits = 256, sourceBits = dmaParams.sourceBits, sinkBits = 1,
    sizeBits = log2Ceil(256 / 8) , hasBCE = false
  )
  private val uramParams = URAMParms()
  private val core = Module(new RVTNGTop(matParams, dmaParams, vecParams, tlParms, uramParams))
  
  private val axi4Parms = AXI4BundleParameters(
    addressBits = dmaParams.addressBits, dataBits = dmaParams.dataBits, idBits = dmaParams.sourceBits
  )

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val tl = IO(Flipped(new TLBundle(tlParms)))
  // DPI Instance
  private val axi4 = Module(new DPIAXI4(axi4Parms, 0)).axi
  core.instReq <> instReq
  core.instResp <> instResp
  core.axi4.foreach(_ <> axi4)
  core.tl <> tl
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
