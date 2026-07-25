package rvtng.neodma

import chisel3._
import chisel3.util._
import rvtng.top.TensorInst

class NeoDMATaskDispatcher(params: NeoDMAParams) extends Module {
  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val control = IO(Input(new NeoDMAControl))
  val taskOut = IO(Decoupled(new NeoDMATask(params)))

  // 在指令握手时保存控制快照，后级不再依赖控制寄存器的时序。
  private val taskQueue = Module(new Queue(new NeoDMATask(params), 2, false, false)).io

  taskQueue.enq.valid := instReq.valid
  instReq.ready := taskQueue.enq.ready
  taskQueue.enq.bits.control := control
  taskQueue.enq.bits.src := instReq.bits.rs1Data
  taskQueue.enq.bits.dst := instReq.bits.rdData
  taskQueue.enq.bits.srcIsDram := instReq.bits.instWord(13)
  taskQueue.enq.bits.dstIsDram := instReq.bits.instWord(12)
  taskQueue.enq.bits.notifyCompletion := instReq.bits.instWord(14)

  taskOut <> taskQueue.deq
}
