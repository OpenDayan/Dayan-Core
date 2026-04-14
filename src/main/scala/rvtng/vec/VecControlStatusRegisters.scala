package rvtng.vec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.top.{TensorInst, TensorResp}

class VecCSRStorage(params: VecParams) extends Bundle {
  val Block = UInt(8.W)
  val Dim0 = UInt(16.W)
  val Dim1 = UInt(16.W)
  val Dim0VStride0 = UInt(28.W)
  val Dim1VStride0 = UInt(28.W)
  val Dim0SStride0 = UInt(28.W)
  val Dim1SStride0 = UInt(28.W)
  val SwizzleMBS0 = UInt(24.W)
  val Dim0VStride1 = UInt(28.W)
  val Dim1VStride1 = UInt(28.W)
  val Dim0SStride1 = UInt(28.W)
  val Dim1SStride1 = UInt(28.W)
  val SwizzleMBS1 = UInt(24.W)
  val Dim0VStride2 = UInt(28.W)
  val Dim1VStride2 = UInt(28.W)
  val Dim0SStride2 = UInt(28.W)
  val Dim1SStride2 = UInt(28.W)
  val SwizzleMBS2 = UInt(24.W)
  val Dim0VStride3 = UInt(28.W)
  val Dim1VStride3 = UInt(28.W)
  val Dim0SStride3 = UInt(28.W)
  val Dim1SStride3 = UInt(28.W)
  val SwizzleMBS3 = UInt(24.W)
}

/*
* 需求：
*    Vec 模块的 TCSR。向 GlobalScheduler 提供控制信号，同时接收指令直接控制。
*
* 端口：
*    张量指令请求接口：流式接口，用于接收 TCSR 读 / 写请求
*    张量指令返回接口：流式接口，用于返回 TCSR 请求结果（如果有）
*    组配置端口：1R，读取一组张量配置信息，供 GlobalScheduler 逻辑逻辑使用。
*
* */
class VecControlStatusRegisters(params: VecParams) extends Module {
  val instReq = IO(Flipped(Decoupled(new VecInstWSchedule(params))))
  val instResp = IO(Decoupled(new TensorResp()))
  private val instRespRaw = Wire(DecoupledIO(new TensorResp()))
  instResp <> Queue(instRespRaw, 2, false, false)
  val csrInfo = IO(Output(new VecCSRStorage(params)))

}

object VecControlStatusRegisters extends App {
  ChiselStage.emitSystemVerilog(
    new VecControlStatusRegisters(VecParams()),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/VecControlStatusRegisters"
    )
  )
}
