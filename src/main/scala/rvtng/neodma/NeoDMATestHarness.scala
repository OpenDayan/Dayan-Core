package rvtng.neodma

import chisel3._
import chisel3.util._
import freechips.rocketchip.amba.axi4._
import rvtng.bus.AXI4URAMUser
import rvtng.neouram.PartialURAM
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}

class NeoDMATestHarness(params: NeoDMAParams = NeoDMAParams()) extends Module with RequireAsyncReset {
  private val axiParams = AXI4URAMUser.bundleParameters(
    params.addressBits,
    params.dataBits,
    params.log2MaxOutStanding
  )

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val sbComp = IO(Decoupled(new ScoreboardComp))
  val taskDone = IO(Valid(UInt(1.W)))
  val axi = IO(new AXI4Bundle(axiParams))

  private val dma = Module(new NeoDMATop(params))
  private val uram = PartialURAM(dma.uram.toSeq)

  dma.instReq <> instReq
  instResp <> dma.instResp
  sbComp <> dma.sbComp
  taskDone := dma.taskDone
  axi <> dma.axi
}
