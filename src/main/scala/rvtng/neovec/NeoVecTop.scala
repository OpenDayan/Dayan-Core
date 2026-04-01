package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}
import rvtng.uram.{AdvURAMReq, AdvURAMResp, AdvURAMWResp, SwizzleAddr}

case class VecParams(
    vecBytes: Int = 32,
    uramAddrBits: Int = 24,
    uramPortPerChannel: Int = 4,
    tcsrBanks: Int = 8,
    genCounts: Int = 4
) {
    val log2VecBytes = log2Ceil(vecBytes)
    val lane32Count = vecBytes / 4
    val log2Lane32Count = log2Ceil(vecBytes / 4)
    val log2GenCounts = log2Ceil(genCounts)
}

class NeoVecTop(params: VecParams) extends Module {
    private val halfPorts = params.vecBytes / 8
    private val uramPorts = 2 * halfPorts
    private val uramChannel = uramPorts / params.uramPortPerChannel
    val io = IO(new Bundle {
        val instReq = Flipped(Decoupled(new TensorInst()))
        val instResp = Decoupled(new TensorResp())
        val sbComp  = Decoupled(new ScoreboardComp())
        // URAM RREQ
        val uramRReq  = Vec(uramPorts, Decoupled(
            new AdvURAMReq(params.uramAddrBits, 2, 64)))
        // URAM RRESP
        val uramRResp = Flipped(Vec(uramChannel, Decoupled(Vec(params.uramPortPerChannel,
        new AdvURAMResp(params.uramAddrBits, 2, 64)))))
        // URAM WREQ
        val uramWReq  = Vec(uramPorts, Decoupled(
            new AdvURAMReq(params.uramAddrBits, 2, 64)))
        val uramWData = Output(Vec(uramPorts, UInt(64.W)))
        // URAM WRESP
        val uramWResp = Flipped(Vec(uramChannel, Decoupled(Vec(params.uramPortPerChannel,
            new AdvURAMWResp(params.uramAddrBits, 2, 64)))))
    })
}
