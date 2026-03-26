package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._
import os.list.stream

// 本模块接受来自 Ctrl 模块的请求，将连续到达的请求打包成 Batch 送给后续继续处理


class VecBatchFormer(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new VecLaneReq(params)))
        val cmdOut = Decoupled(new Bundle {
            val sz = UInt(params.log2GenCounts.W)
            val cmd = Vec(params.genCounts, new VecLaneReq(params))
        })
    })
    // 内部记录指令的存储器
    val cmds = Reg(Vec(params.genCounts, new VecLaneReq(params)))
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

