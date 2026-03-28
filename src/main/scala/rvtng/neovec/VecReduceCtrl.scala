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

class VecReduceSliceReq(params: VecParams) extends Bundle {
    val is_pool = Bool()
    val is_dummy = Bool() // Reduce DUMMY, 用于清除 Slice Ctrl 中未完成的请求
    val op = UInt(6.W)
    val dt = UInt(8.W)
    // 输入基地址
    val baseA = UInt(params.uramAddrBits.W)
    val swizzleA = UInt(24.W) // 负责配置执行 Swizzle 的参数
    // 输出问题规模(Pool 模式)
    val Hi = UInt(20.W)
    val Wi = UInt(20.W)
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
        val cmdOut = Decoupled(new VecReduceSliceReq(params))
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
    val cDims = RegEnable(
        Mux(io.cmdIn.bits.is_pool, (io.cmdIn.bits.csr.Dim0 + params.lane32Count.U) >> params.log2Lane32Count, 0.U),
    io.cmdIn.fire)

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

    // 内部循环生成机制
    val (dims, iters, last) = LoopGenerator(
        io.cmdIn.fire,
        io.cmdOut.fire,
        // Dims
        // -C------W-------------H-------------N------------
        Seq(cDims, cmd.csr.Dim1, cmd.csr.Dim2, cmd.csr.Dim3),
        // Inits
        Seq(
            // 输入地址
            io.cmdIn.bits.baseA, // 注意，输入地址已预先偏移过 = realBaseA - padU * strideH - padL * strideW
            // 输出地址
            io.cmdIn.bits.baseC,
            // 输入初始化垂直坐标 hi
            0.U - Cat(13.U, io.cmdIn.bits.csr.padU),
            // 输入初始化水平坐标 wi
            0.U - Cat(13.U, io.cmdIn.bits.csr.padL)
        ),
        // Strides
        // 输入地址-输出地址-hi-wi
        Seq(
            // C
            Seq(params.vecBytes.U, params.vecBytes.U, 0.U, 0.U),
            // W == Dim1
            Seq(cmd.csr.Src0Dim1Stride, cmd.csr.DstDim1Stride, 0.U, cmd.csr.strideW),
            // H == Dim2
            Seq(cmd.csr.Src0Dim2Stride, cmd.csr.DstDim2Stride, cmd.csr.strideH, 0.U),
            // N == Dim3
            Seq(cmd.csr.Src0Dim3Stride, cmd.csr.DstDim3Stride, 0.U, 0.U),
        )
    )
    // 提取参数
    io.cmdOut.bits.baseA := iters(0)
    io.cmdOut.bits.baseC := iters(1)
    io.cmdOut.bits.hi := iters(2)
    io.cmdOut.bits.wi := iters(3)

    finish := io.cmdOut.fire && last

    // 填写 Slice Request 信息
    io.cmdOut.bits.is_pool := cmd.is_pool
    io.cmdOut.bits.is_dummy := dummy
    io.cmdOut.bits.op := cmd.op
    io.cmdOut.bits.dt := cmd.dt
    io.cmdOut.bits.swizzleA := cmd.csr.Src0SwizzleMBS
    io.cmdOut.bits.swizzleC := cmd.csr.DstSwizzleMBS
    io.cmdOut.bits.Hi := cmd.csr.Hi
    io.cmdOut.bits.Wi := cmd.csr.Wi
    io.cmdOut.bits.Hp := cmd.csr.Hp
    io.cmdOut.bits.Wp := cmd.csr.Wp
    io.cmdOut.bits.strideH := cmd.csr.strideH
    io.cmdOut.bits.strideW := cmd.csr.strideW
    io.cmdOut.bits.dilationH := cmd.csr.dilationH
    io.cmdOut.bits.dilationW := cmd.csr.dilationW
    io.cmdOut.bits.reduceCount := cmd.csr.Dim0
}

// 本模块接受来自 Ctrl 模块的请求，将连续到达的请求打包成 Batch 送给后续继续处理
class VecReduceBatchGen(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new VecReduceSliceReq(params)))
        val cmdOut = Decoupled(new Bundle {
            val sz = UInt(params.log2GenCounts.W)
            val cmd = Vec(params.genCounts, new VecReduceSliceReq(params))
        })
    })
    // 内部记录指令的存储器
    val cmds = Reg(Vec(params.genCounts, new VecReduceSliceReq(params)))
    // 记录当前 Batch 的尺寸
    val sz = RegInit(0.U(params.log2GenCounts.W))

    // 连续流状态记录
    val streaming = RegInit(0.B)
    val streamLatched = RegInit(0.B)

    io.cmdIn.ready := streaming || (!streamLatched || io.cmdOut.fire)
    io.cmdOut.valid := !streaming && streamLatched
    io.cmdOut.bits.cmd := cmds
    io.cmdOut.bits.sz := sz
    when(io.cmdIn.fire) {
        streamLatched := 1.B
    }.elsewhen(io.cmdOut.fire) {
        streamLatched := 0.B
    }
    when(io.cmdIn.fire) {
        when(!streaming) {
            cmds(0) := io.cmdIn.bits
        }.otherwise {
            cmds(sz + 1.U) := io.cmdIn.bits
        }
    }
    when(!streaming) {
        when(io.cmdIn.fire) {
            streaming := 1.B
            sz := 0.U
        }
    }.otherwise {
        when(!io.cmdIn.fire) {
            streaming := 0.B
        }.otherwise {
            sz := sz + 1.U
            when(sz === (params.genCounts-2).U && !io.cmdOut.fire) {
                streaming := 0.B
            }
        }
    }
}

// 本模块接受来自 Batch Gen 模块的 Batch 请求，循环调度执行
class VecReduceBatchLoop(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new Bundle {
            val sz = UInt(params.log2GenCounts.W)
            val cmd = Vec(params.genCounts, new VecReduceSliceReq(params))
        }))
        val cmdOut = Decoupled(new VecCmd(params))
    })

    // 状态记录
    val valid = RegInit(0.B)  // 开始循环处理 Batch
    val sz = RegInit(0.U(params.log2GenCounts.W))
    val finish = Wire(Bool()) // 当前 Batch 下一周期就要结束了
    val ptr = RegInit(0.U(params.log2GenCounts.W))
    val allLast = Reg(Bool())

    val loopFinish = ptr === sz

    val laneGens = VecInit(Seq.fill(4)(Module(new VecLaneCmdGen(params)).io))
    io.cmdIn.ready := !valid || finish

    val curVld = laneGens(ptr).cmdOut.valid
    val curLast = laneGens(ptr).cmdOut.bits.last

    when(io.cmdIn.fire) {
        valid := 1.B
        sz := io.cmdIn.bits.sz
        ptr := 0.U
        allLast := 1.B
    }.elsewhen(valid & io.cmdOut.ready) {
        when(loopFinish) {
            when(allLast & (curLast || !curVld)) {
                // 结束了
                valid := 0.B
            }
            ptr := 0.U
            allLast := 1.B
        }.otherwise {
            ptr := ptr + 1.U
            allLast := allLast & (curLast || !curVld)
        }
    }

    io.cmdOut.valid := laneGens(ptr).cmdOut.valid
    io.cmdOut.bits  := laneGens(ptr).cmdOut.bits
    finish := io.cmdOut.ready & curLast & loopFinish & allLast
    
    laneGens.zipWithIndex.foreach { case (gen, idx) => {
        gen.cmdIn.valid := io.cmdIn.fire && (idx.U <= io.cmdIn.bits.sz)
        chisel3.assert(!(gen.cmdIn.valid && !gen.cmdIn.ready))
        gen.cmdIn.bits := io.cmdIn.bits.cmd(idx)
        gen.cmdOut.ready := io.cmdOut.ready && idx.U === ptr
    }}

    val realLast = !io.cmdIn.valid & curLast & loopFinish & allLast
    io.cmdOut.bits.last := realLast
    io.cmdOut.bits.ldA.bits.last := realLast
    io.cmdOut.bits.ldB.bits.last := realLast
    io.cmdOut.bits.stC.bits.last := realLast
}

