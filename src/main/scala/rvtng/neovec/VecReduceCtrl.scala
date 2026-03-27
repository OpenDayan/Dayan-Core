package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._

// 注意0: Reduce 及 Pool 目前设计中，仅支持 FP32 / INT32 等 32 位数据格式。
class VecReduceReq(params: VecParams) extends Bundle {
    val is_pool = Bool()
    val op = UInt(6.W)
    val dt = UInt(8.W)
    val csr = new VecCSRStorage
    val baseA = UInt(params.uramAddrBits.W)
    val baseC = UInt(params.uramAddrBits.W)
}

class VecSliceReq(params: VecParams) extends Bundle {
    val is_pool = Bool()
    val is_dummy = Bool() // Reduce DUMMY, 用于清除 Slice Ctrl 中未完成的请求
    val op = UInt(6.W)
    val dt = UInt(8.W)
    // 输入基地址
    val baseA = UInt(params.uramAddrBits.W)
    val swizzleA = UInt(24.W) // 负责配置执行 Swizzle 的参数
    // 输出问题规模(Pool 模式)
    val Hp = UInt(8.W)
    val Wp = UInt(8.W)
    val strideH = UInt(20.W) // strideDim2
    val strideW = UInt(20.W) // strideDim1
    // 输出问题坐标(Pool 模式)
    val hi = SInt(21.W)
    val wi = SInt(21.W)
    val dilationH = UInt(8.W)
    val dilationW = UInt(8.W)
    // 输出问题规模(Reduce 模式)
    val reduceCount = UInt(20.W)
    // 输出基地址
    val baseC = UInt(params.uramAddrBits.W)
    val swizzleC = UInt(24.W) // 负责配置执行 Swizzle 的参数
}

// 这个模块负责接受一条 Reduce 或者 Pool 请求
// 本模块将在 Dim3(N)-Dim2(H)-Dim1(W)-Dim0(C) 执行循环，拆分任务为 Reduce Slice Request。
// 其中，对于 Reduce 来说，C === 1
// 对于 Pool 来说，C 来自配置参数 Dim0。
// 对于 Reduce 操作来说，Reduce Slice Request 指定在特定的 Channel 执行 Channel Reduce 操作，输出标量；
// 对于 Pool 操作来说，Reduce Slice Request 指定 Lane 组请求并行执行 Reduce 操作，输出向量组；
// 特别的是，对于 MaxMin 操作，额外输出 Index 信息，标记最大/最小值坐标。
// 在执行 Pool 操作时该坐标为 Cat(hi, wi) 的拼接值;
// 执行 Reduce 操作时该坐标为 dim0 的值；
class VecReduceSlicer(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new VecReduceReq(params)))
        val cmdOut = Decoupled(new VecSliceReq(params))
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

    val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)

    // 当前正在处理 Dummy
    val dummy = RegInit(0.B)
    // 当前需要 Dummy Bubble
    val dummyBubble = Reg(Bool())
    // 剩余几个 Dummy 需要处理
    val dummyLeft = Reg(UInt(params.log2GenCounts.W))
    when(io.cmdIn.fire) {
        dummy := 0.B
        dummyLeft := 0.U
    }.elsewhen(!cmd.is_pool) {
        when(valid & !dummy) {
            when(finish) {
                dummy := 1.B
                when(dummyLeft =/= (params.genCounts-1).U) {
                    dummyBubble := 1.B
                }.otherwise {
                    dummyBubble := 0.B
                }
            }.elsewhen(io.cmdOut.fire) {
                when(dummyLeft =/= (params.genCounts-1).U) {
                    dummyLeft := dummyLeft + 1.U
                }
            }
        }.otherwise {
            dummyBubble := 0.B
            when(io.cmdOut.fire) {
                when(dummyLeft === 0.U) {
                    dummy := 0.B
                }
                dummyLeft := dummyLeft - 1.U
            }
        }
    }

    // 不用全速率
    io.cmdIn.ready := !valid && !dummy

    Queue(io.cmdIn, 2)
    
}

