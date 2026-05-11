package rvtng.mbist

import chisel3._
import chisel3.util._

import xs.utils.mbist._
import xs.utils.dft._
import xs.utils.sram._
import xs.utils.DFTResetSignals

class SRAMArray extends Module {
  val sram = Module(new SRAMTemplate(
    gen = UInt(128.W),
    set = 2048,
    way = 2,
    singlePort = true,
    holdRead = false,
    hasMbist = true,
    useBitmask = true
  ))

  val io = IO(sram.io.cloneType)

  sram.io <> io

  val mbistPl = MbistPipeline.PlaceMbistPipeline(1, "URAMs", true)

}

class TestSRAMIf extends Module {

  val dft = IO(new Bundle {
    val func = Input(new SramBroadcastBundle)
    val reset = Input(new DFTResetSignals)
  })

  val ramctl = IO(Input(new SramCtrlBundle))

  val sram = Module(new SRAMArray)

  val mbistPlTensor  = MbistPipeline.PlaceMbistPipeline(2, "Tensors", true)
  val mbistPlCluster = MbistPipeline.PlaceMbistPipeline(3, "Clusters", true)
  val mbistPlSoc     = MbistPipeline.PlaceMbistPipeline(4, "Socs", true)

  val io = IO(sram.io.cloneType)

  io <> sram.io

  val mbist_if = MbistInterface("Top", dft.func, true).get

  val mbist_io = IO(mbist_if.mbist.cloneType)
  mbist_io <> mbist_if.mbist

  SramHelper.genBroadCastBundleTop() := dft.func
  SramHelper.genSramCtrlBundleTop()  := ramctl
}
