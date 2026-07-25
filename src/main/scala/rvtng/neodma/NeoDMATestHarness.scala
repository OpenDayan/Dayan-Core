package rvtng.neodma

import chisel3._
import chisel3.util._
import freechips.rocketchip.amba.axi4._
import rvtng.neouram.PartialURAM
import rvtng.top.TensorInst

class NeoDMATestHarness(params: NeoDMAParams = NeoDMAParams()) extends Module {
  private val axiParams = AXI4BundleParameters(params.addressBits, params.dataBits, params.log2MaxOutStanding)

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val control = IO(Input(new NeoDMAControl))
  val taskDone = IO(Valid(UInt(1.W)))
  val axi = IO(new AXI4Bundle(axiParams))

  private val dma = Module(new NeoDMATop(params))
  private val uram = PartialURAM(dma.uram.toSeq)

  dma.instReq <> instReq
  dma.control := control
  taskDone := dma.taskDone
  axi <> dma.axi
}
