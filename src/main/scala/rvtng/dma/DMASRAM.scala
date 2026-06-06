package rvtng.dma

import chisel3._
import chisel3.util._
import xs.utils.sram._

class DMA1R1WSRAM[D <: Data](addressWidth: Int, gen: D) extends Module {
  private val set = 1 << addressWidth

  val re = IO(Input(Bool()))
  val raddr = IO(Input(UInt(addressWidth.W)))
  val rdata = IO(Output(gen))
  val we = IO(Input(Bool()))
  val waddr = IO(Input(UInt(addressWidth.W)))
  val wdata = IO(Input(gen))

  private val sram = Module(new SRAMTemplate(
    gen = gen,
    set = set,
    way = 1,
    singlePort = false,
    holdRead = false,
    hasMbist = false
  ))

  sram.io.r.req.valid := re
  sram.io.r.req.bits(raddr)
  sram.io.w.req.valid := we
  sram.io.w.req.bits(wdata, waddr, 1.U)

  rdata := sram.io.r.resp.data(0)
}
