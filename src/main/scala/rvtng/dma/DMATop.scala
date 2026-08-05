package rvtng.dma

import chisel3._
import chisel3.util._
import rvtng.bus._
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}
import rvtng.neouram.{URAMParms, PartialURAM}
import _root_.circt.stage.ChiselStage

import freechips.rocketchip.amba.axi4._
import freechips.rocketchip.tilelink._

case class DMAParams(
                      addressBits: Int = 48,
                      dataBits: Int = 512,
                      sourceBits: Int = 9,
                      sinkBits: Int = 4,
                      tcsrBanks: Int = 8,
                      transposeLog2CNSize: Int = 3,
                      byteType: UInt = UInt(8.W),
                      dmaIQSize: Int = 32,
                      maxBurstLen: Int = 8,
                      uramParams: URAMParms = URAMParms()) {
  require(maxBurstLen >= 1 && maxBurstLen <= 256, "AXI4 burst length must be in [1, 256]")
  val log2MaxOutStanding: Int = sourceBits - 1
  val log2N: Int = log2Ceil(dataBits / byteType.getWidth)
  val genD: UInt = byteType
  val N  = 1 << log2N
  val sizeBits = log2Ceil(log2Ceil(dataBits / 8))
  val beatBytes: Int = dataBits / 8
  val burstLenBits: Int = log2Ceil(maxBurstLen + 1).max(1)
}


/*
* 需求：
*    本模块作为 DMA 子系统的顶层，例化 ReorderTransposeBuffer、Ctrl、TLReader、TLWriter、URAMReader、URAMWriter 等单元并完成连线。
* 总线部分无性能开销的兼容 Tilelink / AXI 外部接口，使用两种总线标准的子集。
*
* 端口：
*    TL-A/D 接口：流式接口，用于发出 Tilelink 读 / 写请求
*    URAM R/W 接口：流式接口，用于发出 URAM 读 / 写请求
*    instReq：流式接口，输入指令
*    instResp：流式接口，指令执行结果返回
*    sbComp：流式接口，Scoreboard 完成机制
*
*/
class DMATop(params: DMAParams, useAxi: Boolean) extends Module {

  // Note: Two Independent Tilelink Bus for Read / Write
  // tlWr can be mapped to AXI4 - AW+W+B, with no Burst Transaction, no ID reuse.
  // tlRd can be mapped to AXI4 - AR+R, with no Burst Transaction, no ID reuse.
  private val axi4Parms = AXI4BundleParameters(
    addrBits = params.addressBits, dataBits = params.dataBits, idBits = params.sourceBits - 1
  )
  private val tlParms = TLBundleParameters(addressBits = params.addressBits, dataBits = params.dataBits,
    sourceBits = params.sourceBits, sinkBits = params.sinkBits, sizeBits = log2Ceil(params.dataBits / 8), 
    echoFields = Nil, requestFields = Nil, responseFields = Nil, hasBCE = false)


  // 子模块
  private val issueQueue = Module(new DMAIssueQueue(params))
  private val csr = Module(new DMAControlStatusRegisters(params))
  private val taskGen = Module(new DMATaskGen(params))
  private val uramReader = Module(new DMAURAMReader(params)).io
  private val rotb = Module(new DMAReorderTransposeBuffer(params))
  private val pubWriter = Module(new DMAPublicWriter(params, useAxi))
  private val uramWriter = Module(new DMAURAMWriter(params)).io

  val io = IO(new Bundle {
    // 指令接口
    val instReq  = Flipped(Decoupled(new TensorInst()))
    val instResp = Decoupled(new TensorResp())
    val sbComp   = Decoupled(new ScoreboardComp())

    // URAM 接口
    val uramIfs = MixedVec(Seq(
        uramReader.uramIf.cloneType,
        uramWriter.uramIf.cloneType,
    ))

    // 内存接口
    val axi4 = if(useAxi)  Some(new AXI4Bundle(axi4Parms)) else None
    val tlWr = if(!useAxi) Some(new TLBundle(tlParms))     else None
    val tlRd = if(!useAxi) Some(new TLBundle(tlParms))     else None
  })

  // 连线
  // IssueQueue 连线
  issueQueue.instReq <> io.instReq
  issueQueue.instResp <> io.instResp
  issueQueue.sbComp <> io.sbComp
  issueQueue.csrReq <> csr.io.instReq
  issueQueue.csrResp <> csr.io.instResp
  issueQueue.taskSpiltReq <> taskGen.instReq
  issueQueue.instFinish := pubWriter.instFinish

  // TaskGen 连线
  taskGen.groupCtrlIf <> csr.io.sel
  taskGen.groupReq <> rotb.groupReq
  taskGen.transactionAlloc <> rotb.transactionAlloc

  private val dramReadReq = Wire(Decoupled(new DMAReadReq(params)))
  private val dramReadResp = Wire(Decoupled(new DMAReadComp(params)))
  private val dramWriteReq = Wire(Decoupled(new DMAWriteReq(params)))
  private val dramWriteResp = Wire(Decoupled(UInt(params.log2MaxOutStanding.W)))

  dramReadReq.bits := taskGen.readReq.bits
  dramReadReq.valid := taskGen.readReq.valid & taskGen.readReq.bits.isDRAM
  uramReader.readReq.bits := taskGen.readReq.bits
  uramReader.readReq.valid := taskGen.readReq.valid & !taskGen.readReq.bits.isDRAM
  taskGen.readReq.ready := (uramReader.readReq.ready & !taskGen.readReq.bits.isDRAM) |
                           (dramReadReq.ready        &  taskGen.readReq.bits.isDRAM)

  // Reader Arbiter
  private val reader = Module(new RRArbiter(uramReader.readResp.bits.cloneType, 2, initLastGrant = true)).io
  reader.in(0) <> dramReadResp
  reader.in(1) <> uramReader.readResp

  // ROTB 连线
  rotb.transactionComp <> reader.out
  rotb.outStream <> pubWriter.inReqStream

  // Writer Arbiter
  private val writer = Module(new RRArbiter(uramWriter.writeResp.bits.cloneType, 2, initLastGrant = true)).io
  writer.in(0) <> dramWriteResp
  writer.in(1) <> uramWriter.writeResp

  // pubWriter 连线
  pubWriter.outCompStream <> writer.out
  dramWriteReq.bits := pubWriter.outReqStream.bits
  dramWriteReq.valid := pubWriter.outReqStream.valid & pubWriter.outReqStream.bits.isDRAM
  uramWriter.writeReq.bits := pubWriter.outReqStream.bits
  uramWriter.writeReq.valid := pubWriter.outReqStream.valid & !pubWriter.outReqStream.bits.isDRAM
  pubWriter.outReqStream.ready := (dramWriteReq.ready & pubWriter.outReqStream.bits.isDRAM) |
                                  (uramWriter.writeReq.ready & !pubWriter.outReqStream.bits.isDRAM)

  io.uramIfs(0) <> uramReader.uramIf
  io.uramIfs(1) <> uramWriter.uramIf
  if(useAxi) {
    val axiReader = Module(new DMAAXIReader(params))
    val axiWriter = Module(new DMAAXIWriter(params))
    axiReader.readReq <> dramReadReq
    dramReadResp <> axiReader.readResp
    axiWriter.writeReq <> dramWriteReq
    dramWriteResp <> axiWriter.writeResp
    axiReader.axi.aw.ready := true.B
    axiReader.axi.w.ready := true.B
    axiReader.axi.b.valid := false.B
    axiReader.axi.b.bits := DontCare
    axiWriter.axi.ar.ready := true.B
    axiWriter.axi.r.valid := false.B
    axiWriter.axi.r.bits := DontCare
    io.axi4.foreach { axi =>
      axi.ar <> axiReader.axi.ar
      axi.r  <> axiReader.axi.r
      axi.aw <> axiWriter.axi.aw
      axi.w  <> axiWriter.axi.w
      axi.b  <> axiWriter.axi.b
    }
  } else {
    val tlReader = Module(new DMATLReader(params))
    val tlWriter = Module(new DMATLWriter(params))
    tlReader.readReq <> dramReadReq
    dramReadResp <> tlReader.readResp
    tlWriter.writeReq <> dramWriteReq
    dramWriteResp <> tlWriter.writeResp
    // Reader 连线
    io.tlRd.foreach(_ <> tlReader.tl)
    // Writer 连线
    io.tlWr.foreach(_ <> tlWriter.tl)
  }
}

class DMATestTop(params: DMAParams) extends Module {
  private val axi4Parms = AXI4BundleParameters(
    addrBits = params.addressBits, dataBits = params.dataBits, idBits = params.sourceBits - 1
  )

  // AXI4 Interface
  val axi4 = IO(new AXI4Bundle(axi4Parms))

  // DMA Instance
  private val dma = Module(new DMATop(params, true)).io

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val sbComp  = IO(Decoupled(new ScoreboardComp()))
  dma.axi4.foreach(_ <> axi4)
  dma.instReq <> instReq
  dma.instResp <> instResp
  dma.sbComp <> sbComp

  // URAM Instance
  private val uram = PartialURAM(dma.uramIfs)
}

object DMATop extends App {
  ChiselStage.emitSystemVerilog(
    new DMATop(DMAParams(), true),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/DMATop"
    )
  )
}

object DMATestTop extends App {
  ChiselStage.emitSystemVerilog(
    new DMATestTop(DMAParams(
      addressBits = 48, dataBits = 512, sourceBits = 9,
      sinkBits = 4, tcsrBanks = 8, transposeLog2CNSize = 3,
      byteType = UInt(8.W), dmaIQSize = 32, uramParams = URAMParms()
    )),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/DMATestTop"
    )
  )
}
