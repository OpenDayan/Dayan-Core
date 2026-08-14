package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.top.{TensorInst, TensorResp}
import rvtng.utils.{Context, ControlStatusRegistersCore, URAMRange}

class VecCSRStorage extends Bundle {
  val Dim0 = UInt(20.W)
  val Dim1 = UInt(20.W)
  val Dim2 = UInt(20.W)
  val Dim3 = UInt(20.W)
  val Src0Dim1Stride = UInt(20.W)
  val Src0Dim2Stride = UInt(20.W)
  val Src0Dim3Stride = UInt(20.W)
  val Src1Dim1Stride = UInt(20.W)
  val Src1Dim2Stride = UInt(20.W)
  val Src1Dim3Stride = UInt(20.W)
  val DstDim1Stride  = UInt(20.W)
  val DstDim2Stride  = UInt(20.W)
  val DstDim3Stride  = UInt(20.W)
  val Src0SwizzleMBS = UInt(24.W)
  val Src1SwizzleMBS = UInt(24.W)
  val DstSwizzleMBS  = UInt(24.W)
  val Wi             = UInt(20.W)
  val Hi             = UInt(20.W)
  val Wp             = UInt(20.W)
  val Hp             = UInt(20.W)
  val padL           = UInt(8.W)
  val padU           = UInt(8.W)
  val dilationW      = UInt(8.W)
  val dilationH      = UInt(8.W)
  val strideW        = UInt(8.W)
  val strideH        = UInt(8.W)
  val strideDilationW = UInt(20.W)
  val strideDilationH = UInt(20.W)
}

class VecCSRGroupFetchIF(params: VecParams) extends Bundle {
  val addr = Input(UInt(log2Ceil(Context.logicalTcsrGroups).W))
  val read = Input(Bool())
  val info = Input(UInt(32.W))
  val ctrl = Output(new VecCSRStorage)
  val uramRange = Output(new URAMRange)
}

/*
* 需求：
*    Vec 模块的 TCSR。向 VecDispatcher 提供控制信号，同时接收指令直接控制。
*
* 端口：
*    张量指令请求接口：流式接口，用于接收 TCSR 读 / 写请求
*    张量指令返回接口：流式接口，用于返回 TCSR 请求结果（如果有）
*    组配置端口：1R，读取一组张量配置信息，供指令发射逻辑逻辑使用。
* */
class VecControlStatusRegisters(params: VecParams) extends Module {
  val io = IO(new Bundle{
      val instReq = Flipped(Decoupled(new TensorInst()))
      val instResp = Decoupled(new TensorResp())
      val sel = new VecCSRGroupFetchIF(params)
      val context = Output(new Context)
  })

  private val csr = Module(new ControlStatusRegistersCore(
    tcsrBanks = params.tcsrBanks,
    csrPrototype = new VecCSRStorage,
    tcsrAccessErrorName = "neovec_tcsr_access_error",
    enableCksum = false
  ))

  csr.instReq <> io.instReq
  io.instResp <> csr.instResp

  csr.groupCtrlAddr := io.sel.addr
  csr.groupCtrlRead.valid := io.sel.read
  csr.groupCtrlRead.bits := io.sel.info
  io.sel.ctrl := csr.groupCtrlOut
  io.sel.uramRange := csr.context.uramRange
  csr.contextTMap := csr.context.macroTMap
  io.context := csr.context
}
