package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

class VecReduceBatchLoopV2(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val dummyReset = Input(Bool()) // Dummy 指令需要从头发射
        val cmdFire = Input(Bool()) // 一组新指令到来
        val cmdIn = Flipped(Decoupled(new VecReduceSliceReq(params)))
        val cmdOut = Decoupled(new VecCmd(params))
    })
    val laneGens = VecInit(Seq.fill(4)(Module(new VecReduceSliceExec(params)).io))
    // 分派指针
    val disPtr = RegInit(0.U(params.log2GenCounts.W))
    when(io.cmdFire || io.dummyReset) {
        disPtr := 0.U
    }.elsewhen(io.cmdIn.fire) {
        when(disPtr === (params.genCounts-1).U) {
            disPtr := 0.U
        }.otherwise {
            disPtr := disPtr + 1.U
        }
    }

    // 发射指针
    val issPtr = RegInit(0.U(params.log2GenCounts.W))
    val issPtrP1 = issPtr + 1.U
    when(io.cmdFire) {
        issPtr := 0.U
    }.elsewhen(io.cmdOut.fire) {
        when(issPtr === (params.genCounts-1).U) {
            issPtr := 0.U
        }.otherwise {
            // 如果下一个项目无效则跳转回首项
            when(laneGens(issPtrP1).cmdOut.valid || (io.cmdIn.valid && issPtrP1 === disPtr)) {
                issPtr := issPtrP1
            }.otherwise {
                issPtr := 0.U
            }
        }
    }

    // 输入输出握手
    laneGens.zipWithIndex.map{ case (lane, idx) => {
        lane.cmdIn.bits := io.cmdIn.bits
        lane.cmdIn.valid := io.cmdIn.valid && idx.U === disPtr
        lane.cmdOut.ready := io.cmdOut.ready && idx.U === issPtr
    }}
    io.cmdIn.ready := laneGens(disPtr).cmdIn.ready
    io.cmdOut.valid := laneGens(issPtr).cmdOut.valid
    io.cmdOut.bits := laneGens(issPtr).cmdOut.bits

    // 当前待发射请求的 Lane 是最后一组请求
    val lastRequestLane = !(io.cmdIn.valid || io.dummyReset || laneGens(issPtrP1).cmdOut.valid) &&
        Mux(issPtr === 0.U, 1.B, !laneGens(0).cmdOut.valid)
    io.cmdOut.bits.alu.last := lastRequestLane && laneGens(issPtr).cmdOut.bits.alu.last
    io.cmdOut.bits.stC.bits.last := io.cmdOut.bits.alu.last
}

// Reduce 及 Pool 控制顶层，接受 Reduce 或者 Pool 指令并执行
class VecReduceCtrlV2(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new VecReduceReq(params)))
        val cmdOut = Decoupled(new VecCmd(params))
    })

    val slicer = Module(new VecReduceSlicer(params)).io
    val looper = Module(new VecReduceBatchLoopV2(params)).io

    io.cmdIn <> slicer.cmdIn
    slicer.cmdOut <> looper.cmdIn
    looper.cmdOut <> io.cmdOut

    // 额外连线
    looper.cmdFire := io.cmdIn.fire
    looper.dummyReset := slicer.dummyReset
}

