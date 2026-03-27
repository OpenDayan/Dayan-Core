package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._

class VecLaneReq(params: VecParams) extends Bundle {
    val unary = Bool()  // 0: BINARY, 1: UNARY
    val broadcast = Bool()
    val convert = Bool()
    val sfu = Bool()
    val reduce = Bool() // 0: ELEMWISE, 1: REDUCE
    val dummy = Bool() // Reduce DUMMY, 用于清除 lane ctrl 中未完成的请求
    val log2SrcSz = UInt(2.W)
    val log2DstSz = UInt(2.W)
    val dstBeSrc = Bool()
    val log2Sft = UInt(2.W) // 用于对 Dst 的尺寸做移位
    val baseA = UInt(params.uramAddrBits.W)
    val swizzleA = UInt(24.W) // 负责配置执行 Swizzle 的参数
    val baseB = UInt(params.uramAddrBits.W)
    val swizzleB = UInt(24.W) // 负责配置执行 Swizzle 的参数
    val baseC = UInt(params.uramAddrBits.W)
    val swizzleC = UInt(24.W) // 负责配置执行 Swizzle 的参数
    val sz = UInt(20.W) // 元素个数，以 Bytes 为单位，存储 (待处理数据 Bytes - 1)
    val op = UInt(params.opCodeBites.W)
}

class VecALUCmd(params: VecParams) extends Bundle {
    val op = UInt(params.opCodeBites.W)
    val convert = Bool()
    val sfu = Bool()
    val reduce = Bool()
     // 仅在 Reduce 操作中有效，表示是否在计算前清零累加器寄存器
    val clear = Bool()
    // 用于控制 finish 信号，最后一个标记 last 的请求发送后，更新前端处理。
    // 当某一个请求的最后一个 ALU 命令被发射后，VecCtrl 门控更新，开始接受下一条指令分派执行
    val last = Bool()
    val writeB = Bool() // 仅在 Reduce 操作中有效，表示是否将结果直接路由到 LSU 的 B 端口，以供下一轮计算使用
}

class VecLSUCmd(params: VecParams) extends Bundle {
    val addr = UInt(params.uramAddrBits.W)
    val fromAlu = Bool() // 仅在 Load 操作中有效，表示该 Load 是否来自 ALU 的结果（即 Reduce 操作的中间结果）
    val swizzleMBS = UInt(24.W) // 负责配置执行 Swizzle 的参数
    // 注意，这里的 sz 是实际访存尺寸 - 1
    val sz = UInt(log2Ceil(params.vecBytes).W)
    // repeat: 用于处理数据转换时产生的额外访存
    val repeat = UInt(2.W)
    // 用于控制 finish 信号，最后一个标记 last 的请求发送后，更新前端处理。
    val last = Bool()
    // 特殊标志, store 用
    val reduce = Bool()
}

class LaneCmd(params: VecParams) extends Bundle {
    val op = UInt(params.opCodeBites.W)
    val convert = Bool()
    val sfu = Bool()
    val reduce = Bool()
    val last = Bool()   // 之前请求对应的最后一组信号 last
    val dummy = Bool() // Reduce DUMMY, 用于清除 lane ctrl 中未完成的请求
    val clear = Bool()  // 仅在 Reduce 操作中有效，表示是否在计算前清零累加器寄存器
    val writeB = Bool() // 仅在 Reduce 操作中有效，表示是否将结果直接路由到 LSU 的 B 端口，以供下一轮计算使用
    val ldA = Valid(new VecLSUCmd(params))
    val ldB = Valid(new VecLSUCmd(params))
    val stC = Valid(new VecLSUCmd(params))
}

// 这个模块接受一个向量行的请求（Reduce 或者 Elementwise），并发出系列 LDU、ALU、STU 的请求，完成相应向量行的相应计算处理。
class VecLaneCmdGen(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new VecLaneReq(params)))
        val cmdOut = Decoupled(new LaneCmd(params))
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

    // 记录目前处理的 Bytes 数目
    val curFirst = Reg(Bool())
    val curBytes = Reg(UInt(20.W))
    val curAddrA = Reg(UInt(params.uramAddrBits.W))
    val curAddrB = Reg(UInt(params.uramAddrBits.W))
    val curAddrC = Reg(UInt(params.uramAddrBits.W))
    // 下一拍处理的数据数量
    val leftBytesMinus1 = (cmd.sz -& curBytes).asSInt
    val advance = Mux(leftBytesMinus1 >= params.vecBytes.S,
    params.vecBytes.U,
    leftBytesMinus1(19, 0).asUInt + 1.U)
    val advanceMinus1 = Mux(leftBytesMinus1 >= params.vecBytes.S,
    (params.vecBytes-1).U,
    leftBytesMinus1(19, 0).asUInt)
    val last = leftBytesMinus1 < params.vecBytes.S

    // 主要状态及逻辑
    when(io.cmdIn.fire) {
        curFirst := 1.B
        curBytes := 0.U
        curAddrA  := io.cmdIn.bits.baseA
        curAddrB  := io.cmdIn.bits.baseB
        curAddrC  := io.cmdIn.bits.baseC
    }.elsewhen(io.cmdOut.fire) {
        curFirst := 0.B
        curBytes := curBytes + advance
        curAddrA := curAddrA + advance
        // 注意，对于 Broadcast，addr b 不需要更新
        when(!cmd.broadcast) {
            curAddrB := curAddrB + advance
        }
        // 注意，对于 Reduce，addr c 不需要更新
        when(!cmd.reduce) {
            // 处理 Convert 情况下，输入和输出不对齐的情况
            when(cmd.dstBeSrc) {
                curAddrC := curAddrC + (advance << cmd.log2Sft)
            }.otherwise {
                curAddrC := curAddrC + (advance >> cmd.log2Sft)
            }
        }
    }

    // 赋值控制信号
    // io.cmdOut.valid := valid
    io.cmdOut.bits.op := cmd.op
    io.cmdOut.bits.convert := cmd.convert
    io.cmdOut.bits.reduce := cmd.reduce
    io.cmdOut.bits.sfu := cmd.sfu
    io.cmdOut.bits.ldA.valid := valid && !cmd.dummy
    // io.cmdOut.bits.ldB.valid := !cmd.unary
    io.cmdOut.bits.writeB := cmd.reduce && !(cmd.dummy && finish)
    // io.cmdOut.bits.stC.valid := !cmd.reduce

    // 关于 Reduce 操作的处理
    // Clear / Write / ReadA / ReadB 逻辑
    // 使用一个移位寄存器，管理 Reduce 相关的历史操作
    class reduceHstr extends Bundle {
        val valid = Bool()
        val writeB = Bool()
        val first = Bool()
        val last = Bool()
        val curAdrC = UInt(params.uramAddrBits.W)
        val swizzleMBS = UInt(24.W)
    }
    val reduceHistory = RegInit(VecInit.fill(params.log2Level)(0.U.asTypeOf(new reduceHstr)))
    io.cmdOut.bits.clear := reduceHistory(params.log2Level - 1).first
    // io.cmdOut.bits.readB := !cmd.unary || reduceHistory(0).writeB
    io.cmdOut.bits.ldB.valid := !cmd.unary || reduceHistory(0).writeB
    // io.cmdOut.bits.writeC := !cmd.reduce || reduceHistory(params.log2Level).last
    io.cmdOut.bits.stC.valid := !cmd.reduce || reduceHistory(params.log2Level - 1).last
    // 移位寄存器操作
    when(io.cmdOut.fire) {
        reduceHistory(0).valid := cmd.reduce && !cmd.dummy
        reduceHistory(0).writeB := io.cmdOut.bits.writeB
        reduceHistory(0).first := cmd.reduce && curFirst
        reduceHistory(0).last := cmd.reduce && finish
        reduceHistory(0).curAdrC := curAddrC
        reduceHistory(0).swizzleMBS := cmd.swizzleC
        for(i <- 1 until params.log2Level) {
            reduceHistory(i) := reduceHistory(i - 1)
        }
    }
    val any_reduce = reduceHistory.slice(0, params.log2Level - 1).map(_.valid).reduce(_ || _)
    finish := Mux(cmd.dummy, reduceHistory(params.log2Level - 1).valid & !any_reduce, last) & io.cmdOut.ready
    io.cmdOut.bits.ldA.bits.addr := curAddrA
    io.cmdOut.bits.ldA.bits.fromAlu := false.B
    io.cmdOut.bits.ldA.bits.swizzleMBS := cmd.swizzleA
    io.cmdOut.bits.ldA.bits.sz := advanceMinus1
    io.cmdOut.bits.ldA.bits.reduce := false.B
    io.cmdOut.bits.ldB.bits.addr := curAddrB
    io.cmdOut.bits.ldB.bits.fromAlu := reduceHistory(0).writeB
    io.cmdOut.bits.ldB.bits.swizzleMBS := cmd.swizzleB
    io.cmdOut.bits.ldB.bits.sz := advanceMinus1
    io.cmdOut.bits.ldB.bits.reduce := false.B
    io.cmdOut.bits.stC.bits.addr := Mux(cmd.reduce, reduceHistory(params.log2Level - 1).curAdrC, curAddrC)
    io.cmdOut.bits.stC.bits.fromAlu := false.B
    io.cmdOut.bits.stC.bits.swizzleMBS := Mux(cmd.reduce, reduceHistory(params.log2Level - 1).swizzleMBS, cmd.swizzleC)
    io.cmdOut.bits.stC.bits.sz := Mux(cmd.reduce, 4.U, advanceMinus1)
    io.cmdOut.bits.stC.bits.reduce := cmd.reduce
    io.cmdOut.valid := valid
    io.cmdOut.bits.dummy := cmd.dummy
    // Note: This Module use fake handshake for better timing
    io.cmdIn.ready := 1.B
    chisel3.assert(!(io.cmdIn.fire && !(finish || !valid)))
    // TODO: 完成 Convert 和 Reduce 时，存储方 sz 和 repeat 的配置
    io.cmdOut.bits.ldA.bits.repeat := 0.U
    io.cmdOut.bits.ldB.bits.repeat := 0.U
    io.cmdOut.bits.stC.bits.repeat := Mux(cmd.dstBeSrc, (1.U << cmd.log2Sft) - 1.U, 0.U)

    // last 在外部赋值
    // TODO: Dummy 模式下的 last 定义不同
    io.cmdOut.bits.last := Mux(cmd.dummy, reduceHistory(params.log2Level - 1).valid & !any_reduce, last)
    io.cmdOut.bits.ldA.bits.last := 0.B
    io.cmdOut.bits.ldB.bits.last := 0.B
    io.cmdOut.bits.stC.bits.last := 0.B

}

