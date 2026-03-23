package rvtng.dma

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.top.{TensorInst, TensorResp}
import rvtng.utils.ControlStatusRegistersCore

class DMACSRStorage extends Bundle {
  val Block = UInt(8.W) // < 512 / 2
  val Dim0  = UInt(24.W)
  val Dim1  = UInt(24.W)
  val Dim2  = UInt(24.W)

  val InBlockStride  = UInt(28.W)
  val InDim0Stride   = UInt(28.W)
  val InDim1Stride   = UInt(28.W)
  val InDim2Stride   = UInt(28.W)
  val OutBlockStride = UInt(28.W)
  val OutDim0Stride  = UInt(28.W)
  val OutDim1Stride  = UInt(28.W)
  val OutDim2Stride  = UInt(28.W)

  val BlockTranspose    = UInt(8.W)
  val BlockPadding      = UInt(8.W)
  val RequestPadding    = UInt(8.W)
  val PaddingValue      = UInt(64.W)
  val UramWriteSwizzleMBS = UInt(24.W)
  val UramReadSwizzleMBS  = UInt(24.W)
}

class DMACSRGroupFetchIF(params: DMAParams) extends Bundle {
  val addr = Input(UInt(log2Ceil(params.tcsrBanks).W))
  val ctrl = Output(new DMACSRStorage)
}

/*
* 需求：
*    DMA 模块的 TCSR。向 IssueQueue / TaskSpilt 提供控制信号，同时接收指令直接控制。
*
* 端口：
*    张量指令请求接口：流式接口，用于接收 TCSR 读 / 写请求
*    张量指令返回接口：流式接口，用于返回 TCSR 请求结果（如果有）
*    组配置端口：1R，读取一组张量配置信息，供指令发射逻辑逻辑使用。
* */
class DMAControlStatusRegisters(params: DMAParams) extends Module {
  val io = IO(new Bundle{
      val instReq = Flipped(Decoupled(new TensorInst()))
      val instResp = Decoupled(new TensorResp())
      val sel = new DMACSRGroupFetchIF(params)
  })

  private val csr = Module(new ControlStatusRegistersCore(
    tcsrBanks = params.tcsrBanks,
    csrPrototype = new DMACSRStorage,
    enableCksum = false
  ))

  csr.instReq <> io.instReq
  io.instResp <> csr.instResp

  csr.groupCtrlAddr := io.sel.addr
  io.sel.ctrl := csr.groupCtrlOut
}

object DMAControlStatusRegisters extends App {
  ChiselStage.emitSystemVerilog(
    new DMAControlStatusRegisters(DMAParams(
      addressBits = 48, dataBits = 64, sourceBits = 10, sinkBits = 4, tcsrBanks = 8
    )),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/DMAControlStatusRegisters"
    )
  )
}
