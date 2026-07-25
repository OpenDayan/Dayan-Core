package rvtng.neodma

import chisel3._
import chisel3.util._
import freechips.rocketchip.amba.axi4._
import rvtng.top.TensorInst

class NeoDMATop(params: NeoDMAParams = NeoDMAParams()) extends Module {
  private val axiParams = AXI4BundleParameters(params.addressBits, params.dataBits, params.log2MaxOutStanding)

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val control = IO(Input(new NeoDMAControl))
  val taskDone = IO(Valid(UInt(1.W)))
  val axi = IO(new AXI4Bundle(axiParams))

  private val dispatcher = Module(new NeoDMATaskDispatcher(params))
  private val taskGen = Module(new NeoDMATaskGen(params))
  private val reader = Module(new NeoDMAReader(params))
  private val rotb = Module(new NeoDMAROTB(params))
  private val writeController = Module(new NeoDMAWriteController(params))
  private val axiWriter = Module(new NeoDMAAXIWriter(params))
  private val uramWriter = Module(new NeoDMAURAMWriter(params))

  val uram = IO(MixedVec(Seq(reader.uram.cloneType, uramWriter.uram.cloneType)))

  // 任务、读事务、方阵数据和写事务依次通过各级流水接口。
  dispatcher.instReq <> instReq
  dispatcher.control := control
  taskGen.taskIn <> dispatcher.taskOut
  taskGen.squareOut <> rotb.squareIn
  taskGen.release <> rotb.release
  reader.readReq <> taskGen.readOut
  rotb.transactionIn <> reader.transactionOut

  writeController.writeIn <> rotb.writeOut
  axiWriter.writeReq.bits := writeController.writeOut.bits
  axiWriter.writeReq.valid := writeController.writeOut.valid && writeController.writeOut.bits.isDram
  uramWriter.writeReq.bits := writeController.writeOut.bits
  uramWriter.writeReq.valid := writeController.writeOut.valid && !writeController.writeOut.bits.isDram
  writeController.writeOut.ready := Mux(
    writeController.writeOut.bits.isDram,
    axiWriter.writeReq.ready,
    uramWriter.writeReq.ready
  )

  private val completionArbiter = Module(new RRArbiter(UInt(params.log2MaxOutStanding.W), 2))
  completionArbiter.io.in(0) <> axiWriter.completion
  completionArbiter.io.in(1) <> uramWriter.completion
  writeController.completion <> completionArbiter.io.out
  taskDone := writeController.taskDone

  uram(0) <> reader.uram
  uram(1) <> uramWriter.uram

  reader.axi.aw.ready := true.B
  reader.axi.w.ready := true.B
  reader.axi.b.valid := false.B
  reader.axi.b.bits := DontCare
  axiWriter.axi.ar.ready := true.B
  axiWriter.axi.r.valid := false.B
  axiWriter.axi.r.bits := DontCare

  axi.ar <> reader.axi.ar
  axi.r <> reader.axi.r
  axi.aw <> axiWriter.axi.aw
  axi.w <> axiWriter.axi.w
  axi.b <> axiWriter.axi.b
}
