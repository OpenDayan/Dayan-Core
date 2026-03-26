package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._
import os.list.stream

// 本模块接受来自 Ctrl 模块的请求，将连续到达的请求打包成 Batch 送给后续继续处理

class VecBatchLooper(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new Bundle {
            val sz = UInt((params.log2GenCounts + 1).W)
            val cmd = Vec(params.genCounts, new VecLaneReq(params))
        }))
        val cmdOut = Decoupled(new LaneCmd(params))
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

