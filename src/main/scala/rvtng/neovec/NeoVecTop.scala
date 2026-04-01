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

class VecLSUReq(params: VecParams) extends Bundle {
    val addr = UInt(params.uramAddrBits.W)
    val swizzleMBS = UInt(24.W) // 负责配置执行 Swizzle 的参数
    // 注意，这里的 sz 是实际访存尺寸
    val sz = UInt((log2Ceil(params.vecBytes) + 1).W)
}

class VecCmd(params: VecParams) extends Bundle {
    val alu = new VecALUCmd(params)
    val ldA = Valid(new VecLduCmd(params)) // Valid 标记用于说明， alu 中是否会对应等待数据就绪
    val ldB = Valid(new VecLduCmd(params))
    val stC = Valid(new VecStuCmd(params))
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
