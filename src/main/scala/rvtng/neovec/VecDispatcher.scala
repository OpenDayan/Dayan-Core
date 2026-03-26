package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._

// OP 共 8 位，高两位表示 Extension，后 6 位为具体 Operation
// 0: Elementwise
// 1: Convert
// 2: SFU
// 3: Reduce
class VecReq(params: VecParams) extends Bundle {
    val inst = UInt(64.W)
    val csr = new VecCSRStorage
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

    val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)

    // 指令解码逻辑
    val is_elementwise = cmd.inst(26, 25) === 0.U
    val is_convert     = cmd.inst(26, 25) === 1.U
    val is_sfu         = cmd.inst(26, 25) === 2.U
    val is_reduce      = cmd.inst(26, 25) === 3.U

    // 当前正在处理 Dummy
    val dummy = RegInit(0.B)
    // 当前需要 Dummy Bubble
    val dummyBubble = Reg(Bool())
    // 剩余几个 Dummy 需要处理
    val dummyLeft = Reg(UInt(params.log2GenCounts.W))
    when(io.cmdIn.fire) {
        dummy := 0.B
        dummyLeft := 0.U
    }.elsewhen(is_reduce) {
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

    // 内部地址计算状态机
    val addr = LoopGenerator(
        io.cmdIn.fire,
        io.cmdOut.fire,
        Seq(io.cmdIn.bits.baseA, io.cmdIn.bits.baseB, io.cmdIn.bits.baseC),
        Seq(cmd.csr.Dim1, cmd.csr.Dim2, cmd.csr.Dim3),
        Seq(
            Seq(cmd.csr.Src0Dim1Stride, cmd.csr.Src0Dim2Stride, cmd.csr.Src0Dim3Stride),
            Seq(cmd.csr.Src0Dim1Stride, cmd.csr.Src1Dim2Stride, cmd.csr.Src1Dim3Stride),
            Seq(cmd.csr.DstDim1Stride, cmd.csr.DstDim2Stride, cmd.csr.DstDim3Stride)
        )
    )
    finish := addr.last & io.cmdOut.ready

    io.cmdOut.valid := valid || (dummy & !dummyBubble)
    io.cmdOut.bits.log2SrcSz := 2.U
    io.cmdOut.bits.sz := Cat(cmd.csr.Dim0, 3.U(2.W))
    io.cmdOut.bits.log2DstSz := 2.U
    when(is_convert) {
        // 6 位 OP，高三位为目标类型，低三位位源类型
        // 0: Float32
        // 1: BFloat16
        when(cmd.inst(34, 32) === 0.U) {
            io.cmdOut.bits.log2SrcSz := 2.U
            io.cmdOut.bits.sz := Cat(cmd.csr.Dim0, 3.U(2.W))
        }.elsewhen(cmd.inst(34, 32) === 1.U) {
            io.cmdOut.bits.log2SrcSz := 1.U
            io.cmdOut.bits.sz := Cat(cmd.csr.Dim0, 1.U(1.W))
        }
        when(cmd.inst(42, 40) === 0.U) {
            io.cmdOut.bits.log2DstSz := 2.U
        }.elsewhen(cmd.inst(42, 40) === 1.U) {
            io.cmdOut.bits.log2DstSz := 1.U
        }
    }
    val dstMinusSrcSz = (io.cmdOut.bits.log2DstSz -& io.cmdOut.bits.log2SrcSz).asSInt
    val srcMinusDstSz = (io.cmdOut.bits.log2SrcSz -& io.cmdOut.bits.log2DstSz).asSInt
    io.cmdOut.bits.dstBeSrc := dstMinusSrcSz >= 0.S
    io.cmdOut.bits.log2Sft := Mux(dstMinusSrcSz >= 0.S, dstMinusSrcSz(1, 0), srcMinusDstSz(1, 0))

    io.cmdOut.bits.unary   := !is_elementwise
    io.cmdOut.bits.broadcast := is_elementwise & cmd.inst(46)
    io.cmdOut.bits.convert := is_convert
    io.cmdOut.bits.sfu     := is_sfu
    io.cmdOut.bits.reduce  := is_reduce
    io.cmdOut.bits.dummy   := dummy
    io.cmdOut.bits.baseA := addr.addrs(0)
    io.cmdOut.bits.baseB := addr.addrs(1)
    io.cmdOut.bits.baseC := addr.addrs(2)
    io.cmdOut.bits.swizzleA := cmd.csr.Src0SwizzleMBS
    io.cmdOut.bits.swizzleB := cmd.csr.Src1SwizzleMBS
    io.cmdOut.bits.swizzleC := cmd.csr.DstSwizzleMBS
    // io.cmdOut.bits.op := cmd.op
    when(is_elementwise) {
        io.cmdOut.bits.op := Cat(cmd.inst(26, 25), cmd.inst(45, 40))
    }.elsewhen(is_convert) {
        io.cmdOut.bits.op := Cat(cmd.inst(26, 25), cmd.inst(42, 40), cmd.inst(34, 32))
    }.elsewhen(is_sfu) {
        io.cmdOut.bits.op := Cat(cmd.inst(26, 25), cmd.inst(37, 32))
    }.otherwise {
        io.cmdOut.bits.op := Cat(cmd.inst(26, 25), cmd.inst(45, 40))
    }
    
}

