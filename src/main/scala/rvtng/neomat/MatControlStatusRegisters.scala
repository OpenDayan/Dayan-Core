package rvtng.neomat

import rvtng.utils.RF1R1RWAsyncRamGen
import chisel3._
import chisel3.util._
import rvtng.top.{TensorInst, TensorResp}
import rvtng.utils.ControlStatusRegistersCore

class MatCSRStorage extends Bundle {
  val M = UInt(20.W)
  val N = UInt(20.W)
  val K = UInt(20.W)
  val AStride  = UInt(20.W)
  val BStride  = UInt(20.W)
  val CStride  = UInt(20.W)
  val ASwizzleMBS  = UInt(24.W)
  val BSwizzleMBS  = UInt(24.W)
  val CSwizzleMBS  = UInt(24.W)
  val PersistentMode = UInt(2.W)
  val DataType = UInt(8.W)
}

class MatCSRGroupFetchIF(params: MatParams) extends Bundle {
  val addr = Input(UInt(log2Ceil(params.tcsrBanks).W))
  val ctrl = Output(new MatCSRStorage)
}

/*
* 需求：
*    Mat 模块的 TCSR。向 MatCtrlTaskGen 提供控制信号，同时接收指令直接控制。
*
* 端口：
*    张量指令请求接口：流式接口，用于接收 TCSR 读 / 写请求
*    张量指令返回接口：流式接口，用于返回 TCSR 请求结果（如果有）
*    组配置端口：1R，读取一组张量配置信息，供指令发射逻辑逻辑使用。
* */
class MatControlStatusRegisters(params: MatParams) extends Module {
  val io = IO(new Bundle{
      val instReq = Flipped(Decoupled(new TensorInst()))
      val instResp = Decoupled(new TensorResp())
      val sel = new MatCSRGroupFetchIF(params)
  })

  private val csr = Module(new ControlStatusRegistersCore(
    tcsrBanks = params.tcsrBanks,
    csrPrototype = new MatCSRStorage,
    enableCksum = false
  ))

  csr.instReq <> io.instReq
  io.instResp <> csr.instResp

  csr.groupCtrlAddr := io.sel.addr
  io.sel.ctrl := csr.groupCtrlOut

}
