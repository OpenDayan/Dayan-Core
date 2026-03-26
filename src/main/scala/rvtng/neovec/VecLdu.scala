package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._

class VecLdu(params: VecParams) extends Module {
    private val uramPort = params.vecBytes / 8
    private val uramPortPerChannel = params.uramPortPerChannel
    private val uramChannel = uramPort / uramPortPerChannel
    val io = IO(new Bundle{
        // URAM 接口
        val uramReq  = Vec(uramPort, Decoupled(new AdvURAMReq(params.uramAddrBits, 0, 64)))
        val uramResp = Flipped(Vec(uramChannel, Decoupled(Vec(uramPortPerChannel,new AdvURAMResp(params.uramAddrBits, 0, 64)))))
        // 指令接口
        val cmdIn = Flipped(Decoupled(new VecLSUCmd(params)))
        // 数据输出接口 (偷偷转为 32b， 反正我们主要数据类型是 fp32，方便测试)
        val data = Decoupled(Vec(params.vecBytes / 4, UInt(32.W)))
        // 数据读入接口 (用于 Reduce 操作)
    })
}

