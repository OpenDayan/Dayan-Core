package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._

class VecReq(params: VecParams) extends Bundle {
    val op = UInt(params.opCodeBites.W)
    val csr = new VecControlStatusRegisters(params)
    val baseA = UInt(params.uramAddrBits.W)
    val baseB = UInt(params.uramAddrBits.W)
    val baseC = UInt(params.uramAddrBits.W)
}

// 这个模块负责接受一条 VEC 请求，并将其拆分为若干向量子操作命令，分派给 AdrGen 处理。
class VecDispatcher(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new VecReq(params)))
        val cmdOut = Decoupled(new VecLaneReq(params))
    })

    // 内部遍历逻辑
    // 当前正在处理任务的信号
    val valid = RegInit(0.B)
    // 下一拍开始可以接受新请求
    val finish = WireDefault(0.B)
    // Valid 维护
    when(io.cmdIn.fire) {
        valid := 1.B
    }.elsewhen(finish) {
        valid := 0.B
    }

    // 不用全速率
    io.cmdIn.ready := !valid

    // 内部状态记录
    

}

