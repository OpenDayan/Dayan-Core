package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.utils.URAMRange

// 注意0: Reduce 及 Pool 目前设计中，仅支持 FP32 / INT32 等 32 位数据格式。
class VecReduceReq(params: VecParams) extends Bundle {
    val is_pool = Bool()
    val has_index = Bool()
    val op = UInt(6.W)
    val dt = UInt(8.W)
    val rm = UInt(3.W) // Rounding Mode
    val csr = new VecCSRStorage
    val uramRange = new URAMRange
    val baseA = UInt(params.uramAddrBits.W)
    val baseC = UInt(params.uramAddrBits.W)
    val baseE = UInt(params.uramAddrBits.W)
}

class VecReduceSliceReq(params: VecParams) extends Bundle {
    val is_pool = Bool()
    val has_index = Bool()
    val is_dummy = Bool() // Reduce DUMMY, 用于清除 Slice Ctrl 中未完成的请求
    val paddingValue = PaddingType()
    // val op = UInt(6.W)
    // val dt = UInt(8.W)
    val group = UInt(3.W)   // 选择运算器集群
    val groupOp = UInt(7.W) // 运算器集群内运算器类型选择信号
    val rm = UInt(3.W) // Rounding Mode
    val uramRange = new URAMRange
    // 输入基地址
    val baseA = UInt(params.uramAddrBits.W)
    val swizzleA = UInt(24.W) // 负责配置执行 Swizzle 的参数
    // 输出问题规模(Pool 模式)
    // Pool 模式下，Min(Dim0Left - 1, lane32Count - 1)
    // Reduce 模式下，Dim0 mod lane32Count
    val Cb = UInt(params.log2Lane32Count.W)
    // Reduce 模式下， Hi == 0
    val Hi = UInt(20.W)
    // Reduce 模式下， Wi 足够大即可
    val Wi = UInt(20.W)
    // Reduce 模式下， Hp == 0
    val Hp = UInt(8.W)
    // Reduce 模式下， Wp == Ceil(ReduceCount / Lane) - 1
    val Wp = UInt(20.W)
    // Reduce 模式下， strideDilationH 无所谓
    val strideDilationH = UInt(20.W) // strideDim2 * dilationH
    // Reduce 模式下， strideDilationW == Lane * sizeof(T) == 4 * Lane
    val strideDilationW = UInt(20.W) // strideDim1 * dilationW
    // Reduce 模式下， strideH 无所谓
    val strideH = UInt(20.W) // strideDim2
    // Reduce 模式下， strideW == 0
    val strideW = UInt(20.W) // strideDim1
    // 输出问题坐标(Pool 模式)
    // Reduce 模式下， hi == 0
    val hi = SInt(21.W)
    // Reduce 模式下， wi == 0
    val wi = SInt(21.W)
    // Reduce 模式下，dilationH 无所谓
    val dilationH = UInt(8.W)
    // Reduce 模式下，dilationW == 1
    val dilationW = UInt(8.W)
    // 输出基地址
    val baseC = UInt(params.uramAddrBits.W)
    val swizzleC = UInt(24.W) // 负责配置执行 Swizzle 的参数
    // 额外基地址
    val baseE = UInt(params.uramAddrBits.W)
    val swizzleE = UInt(24.W) // 负责配置执行 Swizzle 的参数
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
        val dummyReset = Output(Bool())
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
        Mux(io.cmdIn.bits.is_pool, io.cmdIn.bits.csr.Dim0(19, params.log2Lane32Count), 0.U),
    io.cmdIn.fire)

    // 当前正在处理 Dummy
    val dummy = RegInit(0.B)
    // 当前需要 Dummy Bubble
    val dummyBubble = RegInit(0.B)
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
    val (dims, iters, last, lasts) = LoopGenerator(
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
            // 额外地址 === Src1
            io.cmdIn.bits.baseE,
            // 输入初始化垂直坐标 hi
            0.U - Cat(0.U(13.W), io.cmdIn.bits.csr.padU),
            // 输入初始化水平坐标 wi
            0.U - Cat(0.U(13.W), io.cmdIn.bits.csr.padL)
        ),
        // Strides
        // 输入地址-输出地址-hi-wi
        Seq(
            // C
            Seq(params.vecBytes.U, params.vecBytes.U, params.vecBytes.U, 0.U, 0.U),
            // W == Dim1
            Seq(cmd.csr.Src0Dim1Stride, cmd.csr.DstDim1Stride,
                Mux(cmd.is_pool, cmd.csr.Src1Dim1Stride, cmd.csr.DstDim1Stride), 0.U, cmd.csr.strideW),
            // H == Dim2
            Seq(cmd.csr.Src0Dim2Stride, cmd.csr.DstDim2Stride,
                Mux(cmd.is_pool, cmd.csr.Src1Dim2Stride, cmd.csr.DstDim2Stride), cmd.csr.strideH, 0.U),
            // N == Dim3
            Seq(cmd.csr.Src0Dim3Stride, cmd.csr.DstDim3Stride,
                Mux(cmd.is_pool, cmd.csr.Src1Dim3Stride, cmd.csr.DstDim3Stride), 0.U, 0.U),
        )
    )
    // 最后一个通道
    val lastC = lasts(0)

    // 填写 Slice Request 信息
    val is_reduce = !(cmd.is_pool || dummy)

    // 提取参数
    io.cmdOut.bits.baseA := iters(0)
    io.cmdOut.bits.baseC := iters(1)
    io.cmdOut.bits.baseE := iters(2)
    io.cmdOut.bits.hi := Mux(is_reduce, 0.U, iters(3)).asSInt
    io.cmdOut.bits.wi := Mux(is_reduce, 0.U, iters(4)).asSInt

    finish := io.cmdOut.fire && last
    io.cmdOut.bits.is_pool := cmd.is_pool
    io.cmdOut.bits.has_index := cmd.has_index
    io.cmdOut.bits.is_dummy := dummy
    // Padding Value
    io.cmdOut.bits.paddingValue := Mux(
        cmd.op === VecOPCode.ADD || cmd.op === VecOPCode.SUB, PaddingType.Zero,
            Mux(cmd.op === VecOPCode.MAX,
                Mux(cmd.dt === RVTDataType.FP32, PaddingType.MinFlt32, Mux(cmd.dt === RVTDataType.S32, PaddingType.MinS32, PaddingType.Zero)),
                Mux(cmd.dt === RVTDataType.FP32, PaddingType.MaxFlt32, Mux(cmd.dt === RVTDataType.S32, PaddingType.MaxS32, PaddingType.MaxU32))
            )
    )
    val unitDt = WireDefault(0.U(2.W))
    when(cmd.dt === RVTDataType.FP32) {
        unitDt := 0.U
    }.elsewhen(cmd.dt === RVTDataType.S32) {
        unitDt := 1.U
    }.elsewhen(cmd.dt === RVTDataType.U32) {
        unitDt := 2.U
    }
    io.cmdOut.bits.group := 1.U
    io.cmdOut.bits.groupOp := 0.U
    when(cmd.op === VecOPCode.MAX || cmd.op === VecOPCode.MIN) {
        io.cmdOut.bits.group := 1.U
        io.cmdOut.bits.groupOp := Cat(unitDt, Mux(cmd.op === VecOPCode.MAX, 0.U(1.W), 1.U(1.W)))
    }
    when(cmd.op === VecOPCode.ADD || cmd.op === VecOPCode.SUB) {
        io.cmdOut.bits.group := 2.U
        io.cmdOut.bits.groupOp := Cat(unitDt, Mux(cmd.op === VecOPCode.ADD, 0.U(1.W), 1.U(1.W)))
    }
    io.cmdOut.bits.rm := cmd.rm
    io.cmdOut.bits.uramRange := cmd.uramRange
    io.cmdOut.bits.swizzleA := cmd.csr.Src0SwizzleMBS
    io.cmdOut.bits.swizzleC := cmd.csr.DstSwizzleMBS
    io.cmdOut.bits.swizzleE := Mux(cmd.is_pool, cmd.csr.Src1SwizzleMBS, cmd.csr.DstSwizzleMBS)
    io.cmdOut.bits.Cb := Mux(cmd.is_pool && !lastC, (params.lane32Count - 1).U, cmd.csr.Dim0(params.log2Lane32Count - 1, 0))
    io.cmdOut.bits.Hi := Mux(is_reduce, 0.U, cmd.csr.Hi)
    io.cmdOut.bits.Wi := Mux(is_reduce, cmd.csr.Dim0, cmd.csr.Wi)
    io.cmdOut.bits.Hp := Mux(is_reduce, 0.U, cmd.csr.Hp)
    io.cmdOut.bits.Wp := Mux(is_reduce, cmd.csr.Dim0(19, params.log2Lane32Count), cmd.csr.Wp)
    io.cmdOut.bits.strideDilationH := cmd.csr.strideDilationH
    io.cmdOut.bits.strideDilationW := Mux(is_reduce, params.vecBytes.U, cmd.csr.strideDilationW)
    io.cmdOut.bits.strideH := cmd.csr.strideH
    io.cmdOut.bits.strideW := Mux(is_reduce, 0.U, cmd.csr.strideW)
    io.cmdOut.bits.dilationH := cmd.csr.dilationH
    io.cmdOut.bits.dilationW := Mux(is_reduce, 1.U, cmd.csr.dilationW)

    io.cmdOut.valid := valid || (dummy && !dummyBubble)
    io.dummyReset := dummyBubble
    // io.cmdOut.valid := valid || dummy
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

class VecReduceSliceExec(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new VecReduceSliceReq(params)))
        val cmdOut = Decoupled(new VecCmd(params))
    })

    // 当前正在处理任务的信号
    val valid = RegInit(0.B)
    // 下一拍开始可以接受新请求
    val finish = WireDefault(0.B)
    val realLast = Wire(Bool())
    finish := realLast & io.cmdOut.fire
    // 当前拍的请求是第一拍请求
    val first = Reg(Bool())
    // Valid 维护
    when(io.cmdIn.fire) {
        valid := 1.B
    }.elsewhen(finish) {
        valid := 0.B
    }
    when(io.cmdIn.fire) {
        first := true.B
    }.elsewhen(io.cmdOut.fire) {
        first := false.B
    }

    io.cmdIn.ready := !valid // || finish

    val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)

    // 内部循环生成机制
    /*
     * for h in range(Hp):
     *   for w in range(Wp): # Wp == ReduceCount//Lane
     *     hi = cmd.hi + h * dilationH
     *     wi = cmd.wi + w * dilationW
     *     ldAAdr = baseA + h * strideDilationH + w * strideDilationW
     *     stCAdr = baseC + h * strideH + w * strideW
     *     stEAdr = baseE + h * strideH + w * strideW
     */
    val (dims, iters, last, lasts) = LoopGenerator(
        io.cmdIn.fire,
        io.cmdOut.fire,
        Seq(cmd.Wp, cmd.Hp),
        Seq(io.cmdIn.bits.hi.asUInt, io.cmdIn.bits.wi.asUInt, io.cmdIn.bits.baseA, io.cmdIn.bits.baseC, io.cmdIn.bits.baseE),
        Seq(
            // Wp 维度
            Seq(0.U, cmd.dilationW, cmd.strideDilationW, cmd.strideW, cmd.strideW),
            // Hp 维度
            Seq(cmd.dilationH, 0.U, cmd.strideDilationH, cmd.strideH, cmd.strideH)
        )
    )
    val hi = iters(0).asSInt
    val wi = iters(1).asSInt
    val ldAAdr = iters(2)
    val stCAdr = iters(3)
    val stEAdr = iters(4)

    // 生成输出的请求
    val poolStC = WireDefault(0.U.asTypeOf(Valid(new VecStuCmd(params))))
    val reduceStCDly = WireDefault(0.U.asTypeOf(Valid(new VecStuCmd(params))))
    val cmdOut = WireDefault(0.U.asTypeOf(new VecCmd(params)))
    io.cmdOut.valid := valid
    io.cmdOut.bits := cmdOut

    // 额外的逻辑，跟踪历史发射的 Reduce 指令
    class reduceHstr extends Bundle {
        val valid = Bool()  // 是否是有效的 Reduce 指令
        val writeB = Bool() // 是否写入了 B 寄存器
        val first = Bool()  // 是否是第一条有效的 Reduce 指令
        val last = Bool()   // 是否是 Reduce 指令序列的最后一条
        val adrC = UInt(params.uramAddrBits.W)
        val adrE = UInt(params.uramAddrBits.W)
    }
    val reduceHistory = RegInit(VecInit.fill(params.log2Lane32Count)(0.U.asTypeOf(new reduceHstr)))
    val any_reduce = reduceHistory.slice(0, params.log2Lane32Count - 1).map(_.valid).reduce(_ || _)
    when(io.cmdOut.fire) {
        reduceHistory(0).valid := !(cmd.is_dummy || cmd.is_pool)
        reduceHistory(0).writeB := io.cmdOut.bits.alu.writeB
        reduceHistory(0).first := !(cmd.is_dummy || cmd.is_pool) && first
        reduceHistory(0).last := last
        reduceHistory(0).adrC := stCAdr
        reduceHistory(0).adrE := stEAdr
        for(i <- 1 until params.log2Lane32Count) {
            reduceHistory(i) := reduceHistory(i - 1)
        }
    }

    val lastC = lasts(0)

    // Cb 指示的真实访存尺寸
    val cbSz = Cat(cmd.Cb +& 1.U, 0.U(2.W))

    // ALU 指令
    io.cmdOut.bits.alu.group := cmd.group
    io.cmdOut.bits.alu.groupOp := cmd.groupOp
    io.cmdOut.bits.alu.rm := cmd.rm
    io.cmdOut.bits.alu.is_elemwise := false.B
    io.cmdOut.bits.alu.is_convert := false.B
    io.cmdOut.bits.alu.is_sfu := false.B
    io.cmdOut.bits.alu.is_reduce := !cmd.is_pool
    io.cmdOut.bits.alu.is_pool := cmd.is_pool
    io.cmdOut.bits.alu.last := realLast
    io.cmdOut.bits.alu.writeB := Mux(cmd.is_pool, !last, !cmd.is_dummy || any_reduce)
    io.cmdOut.bits.alu.writeC := io.cmdOut.bits.stC.valid
    io.cmdOut.bits.alu.readA := io.cmdOut.bits.ldA.valid
    io.cmdOut.bits.alu.readB := io.cmdOut.bits.ldB.valid
    io.cmdOut.bits.alu.ignoreB := !reduceHistory(0).writeB
    io.cmdOut.bits.alu.idxBase := Mux(cmd.is_pool, Cat(hi(15, 0), wi(15, 0)), Cat(dims(0), 0.U(params.log2Lane32Count.W)))

    // A 在非 Dummy 模式下始终有效
    io.cmdOut.bits.ldA.valid := !cmd.is_dummy
    io.cmdOut.bits.ldA.bits.is_alu := false.B
    io.cmdOut.bits.ldA.bits.is_broadcast := false.B
    io.cmdOut.bits.ldA.bits.is_data_broadcast := false.B
    io.cmdOut.bits.ldA.bits.paddingValue := cmd.paddingValue
    io.cmdOut.bits.ldA.bits.req.addr := ldAAdr
    io.cmdOut.bits.ldA.bits.req.swizzleMBS := cmd.swizzleA
    io.cmdOut.bits.ldA.bits.req.sz := Mux(cmd.is_pool || lastC, cbSz, params.vecBytes.U)
    io.cmdOut.bits.ldA.bits.uramRange := cmd.uramRange

    // B 始终有效
    io.cmdOut.bits.ldB.valid := 1.B
    io.cmdOut.bits.ldB.bits.is_alu := true.B
    io.cmdOut.bits.ldB.bits.is_broadcast := false.B
    io.cmdOut.bits.ldB.bits.is_data_broadcast := false.B
    io.cmdOut.bits.ldB.bits.paddingValue := cmd.paddingValue
    io.cmdOut.bits.ldB.bits.req.addr := 0.U
    io.cmdOut.bits.ldB.bits.req.swizzleMBS := 0.U
    io.cmdOut.bits.ldB.bits.uramRange := cmd.uramRange
    // 如果前一条指令写入了，则读取有效，否之忽略读取
    io.cmdOut.bits.ldB.bits.req.sz := Mux(reduceHistory(0).writeB,
        Mux(reduceHistory(params.log2Lane32Count - 1).first, (params.vecBytes - 4).U, params.vecBytes.U),
        0.U
    )

    // C 在执行 Pool 时永远有效
    poolStC.valid := 1.B
    poolStC.bits.last := last // 最后一组请求
    poolStC.bits.req0.addr := stCAdr
    poolStC.bits.req0.swizzleMBS := cmd.swizzleC
    poolStC.bits.req0.sz := cbSz
    poolStC.bits.req1.addr := stEAdr
    poolStC.bits.req1.swizzleMBS := cmd.swizzleE
    poolStC.bits.req1.sz := Mux(cmd.has_index, cbSz, 0.U)
    poolStC.bits.uramRange := cmd.uramRange

    // C 在执行 Reduce 时，仅最后一拍有效
    reduceStCDly.valid := reduceHistory(params.log2Lane32Count - 1).last
    reduceStCDly.bits.last := 1.B
    reduceStCDly.bits.req0.addr := reduceHistory(params.log2Lane32Count - 1).adrC
    reduceStCDly.bits.req0.swizzleMBS := cmd.swizzleC
    reduceStCDly.bits.req0.sz := 4.U // 仅写入一个元素
    reduceStCDly.bits.req1.addr := reduceHistory(params.log2Lane32Count - 1).adrE
    reduceStCDly.bits.req1.swizzleMBS := cmd.swizzleE
    reduceStCDly.bits.req1.sz := Mux(cmd.has_index, 4.U, 0.U) // 仅写入一个元素
    reduceStCDly.bits.uramRange := cmd.uramRange

    io.cmdOut.bits.stC := Mux(cmd.is_pool, poolStC, reduceStCDly)
    realLast := Mux(cmd.is_dummy, reduceHistory(params.log2Lane32Count - 1).valid && !any_reduce, last)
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

    val laneGens = VecInit(Seq.fill(4)(Module(new VecReduceSliceExec(params)).io))
    io.cmdIn.ready := !valid || finish

    val curVld = laneGens(ptr).cmdOut.valid
    val curLast = laneGens(ptr).cmdOut.bits.alu.last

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
    finish := io.cmdOut.ready & (curLast || !curVld) & loopFinish & allLast
    
    laneGens.zipWithIndex.foreach { case (gen, idx) => {
        gen.cmdIn.valid := io.cmdIn.fire && (idx.U <= io.cmdIn.bits.sz)
        chisel3.assert(!(gen.cmdIn.valid && !gen.cmdIn.ready))
        gen.cmdIn.bits := io.cmdIn.bits.cmd(idx)
        gen.cmdOut.ready := io.cmdOut.ready && idx.U === ptr
    }}

    val realLast = !io.cmdIn.valid & curLast & loopFinish & allLast
    io.cmdOut.bits.alu.last := realLast
    io.cmdOut.bits.stC.bits.last := realLast
}

// Reduce 及 Pool 控制顶层，接受 Reduce 或者 Pool 指令并执行
class VecReduceCtrl(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new VecReduceReq(params)))
        val cmdOut = Decoupled(new VecCmd(params))
    })

    val slicer = Module(new VecReduceSlicer(params)).io
    val batcher = Module(new VecReduceBatchGen(params)).io
    val looper = Module(new VecReduceBatchLoop(params)).io

    io.cmdIn <> slicer.cmdIn
    slicer.cmdOut <> batcher.cmdIn
    batcher.cmdOut <> looper.cmdIn
    looper.cmdOut <> io.cmdOut
}


object VecReduceCtrl extends App {
  ChiselStage.emitSystemVerilog(
    new VecReduceCtrl(params = VecParams()),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/VecReduceCtrl"
    )
  )
}
