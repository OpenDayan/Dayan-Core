package rvtng.neouram

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

class PartialURAM(params: URAMParms, channels: Seq[URAMChannelParms]) extends Module {
    val io = IO(new Bundle{
        val req = VecInit(channels.map(iter => Flipped(Decoupled(new URAMReq(iter)))))
        val resp = VecInit(channels.map(iter => Decoupled(new URAMResp(iter))))
    })
}

