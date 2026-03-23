package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._

// 这个模块负责接受一条 VEC 请求，并将其拆分为若干向量子操作命令，分派给 AdrGen 处理。
class VecDispatcher(params: VecParams) extends Module {
    val io = IO(new Bundle {
        // val reqIn = Flipped(Decoupled(new VecReq(params)))
        val cmdOut = Decoupled(new AdrGenReq(params))
    })

    // Input Buf
    // Note: 我们不需要这个模块有全吞吐。
    // val reqBuf = Queue(io.reqIn, 1, pipe = false, flow = false)
}

