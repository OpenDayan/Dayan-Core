package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._

// 这个模块负责接受一条 VEC 请求，并将其拆分为若干向量子操作命令，分派给 AdrGen 处理。

class AdrGenReq(params: VecParams) extends Bundle {
    val unary = Bool()  // 0: BINARY, 1: UNARY
    val reduce = Bool() // 0: ELEMWISE, 1: REDUCE
    val baseA = UInt(params.uramAddrBits.W)
    val swizzleA = UInt(24.W) // 负责配置执行 Swizzle 的参数
    val baseB = UInt(params.uramAddrBits.W)
    val swizzleB = UInt(24.W) // 负责配置执行 Swizzle 的参数
    val baseC = UInt(params.uramAddrBits.W)
    val swizzleC = UInt(24.W) // 负责配置执行 Swizzle 的参数
    val sz = UInt(20.W) // 元素个数，以 Bytes 为单位，存储 (待处理数据 Bytes - 1)
    val op = UInt(params.opCodeBites.W)   // 5 位操作码，足以支持 32 个操作
}
class VecDispatcher(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val reqIn = Flipped(Decoupled(new VecReq(params)))
        val cmdOut = Decoupled(new AdrGenReq(params))
    })

    // Input Buf
    // Note: 我们不需要这个模块有全吞吐。
    val reqBuf = Queue(io.reqIn, 1, pipe = false, flow = false)
}

