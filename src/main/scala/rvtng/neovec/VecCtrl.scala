package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._
import scala.annotation.meta.param

/*
* 模块说明：
*     本模块用于管理多个 VecLaneCmdGen，VecLaneCmdGen 处理一个连续的 Dim0，将 Dim0 拆分到物理 Lane 上。
* Dispatcher 拆分宏任务，做 Dim3-Dim2-Dim1 的循环，生成一系列 Dim0 长度的请求发送给 VecLaneCmdGen 进一步拆分。
*     NeoVec 中，统一了 Reduce 和 Elementwise 的处理，针对 Elementwise 处理的软流水问题，实现了单个 Dispatcher 
* 配备多个 VecLaneCmdGen 的设计。目前有四组 VecLaneCmdGen, Dispatcher 会循环向这四个 VecLaneCmdGen 中写入请求，
* VecLaneCmdGen 循环对外输出物理 Lane 的控制命令。
*     在 Reduce 操作中，多个 Lane 指令之间存在相关关系，因此要严格保证执行顺序，不能采用简单的 Arb 在多个 Lane 命令
* 之间仲裁。
*     本模块，负责管理这个顺序问题。
* 
* 概念解释：
*   Batch： Dispatcher 连续发出的若干可以视为并行进入 VecLaneCmdGen 处理的请求，组成一个 Batch。如 Dispatcher
* 连续发射了 3 条请求，分别进入 LaneCmdGen #0/#1/#2，进入 #2 后，若 Dispatcher 没有发送来新的请求，则该 Batch 
* 形成，共 3 条指令。本模块，内置两组 Batch 计数器，支持记录目前正在处理的 Batch 状态和之后待处理的 Batch 尺寸。
*   注意：开始执行 Batch 的条件是，前一条 Batch 已进入执行的最后一轮
* 
*   Dummy Batch： 对于 Reduce 操作，Reduce 操作拥有多级流水。最后一级的流水需要额外几拍用于最后的归并操作输出，使
* 用一个 Dummy Batch 完成这些输出的处理。
*/

class VecCtrl(params: VecParams) extends Module {
    private val log2N = log2Ceil(params.genCounts)
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new VecReq(params)))
        val ldACmd = Decoupled(new VecLSUCmd(params))
        val ldBCmd = Decoupled(new VecLSUCmd(params))
        val stCCmd = Decoupled(new VecLSUCmd(params))
        val aluCmd = Decoupled(new VecALUCmd(params))

        val aluLast = Input(Bool())// Pulse to disable lock
    })

    // 分派逻辑
    val dispatch = Module(new VecDispatcher(params)).io
    // Batch 打包逻辑
    val batchFormer = Module(new VecBatchFormer(params)).io
    // Batch 解包调度逻辑
    val batchLooper = Module(new VecBatchLooper(params)).io

    // 连线逻辑
    dispatch.cmdOut <> batchFormer.cmdIn
    batchFormer.cmdOut <> batchLooper.cmdIn
    val cmdOut = Wire(DecoupledIO(new LaneCmd(params)))
    cmdOut <> batchLooper.cmdOut
  
    // 上锁，暂时不接受后续指令
    val lock = RegInit(0.B)
    dispatch.cmdIn.bits := io.cmdIn.bits
    io.cmdIn.ready := dispatch.cmdIn.ready & !lock
    dispatch.cmdIn.valid := io.cmdIn.valid & !lock
    // 选择逻辑，选择一路 LaneCmdGen 发送信号

    val issAllRdy = io.ldACmd.ready && io.ldBCmd.ready &&
                    io.stCCmd.ready && io.aluCmd.ready
    io.ldACmd.valid := issAllRdy & cmdOut.valid & cmdOut.bits.ldA.valid
    io.ldBCmd.valid := issAllRdy & cmdOut.valid & cmdOut.bits.ldB.valid
    io.stCCmd.valid := issAllRdy & cmdOut.valid & cmdOut.bits.stC.valid
    io.aluCmd.valid := issAllRdy & cmdOut.valid
    // 控制信号传递
    io.ldACmd.bits := cmdOut.bits.ldA.bits
    io.ldBCmd.bits := cmdOut.bits.ldB.bits
    io.stCCmd.bits := cmdOut.bits.stC.bits
    io.aluCmd.bits.op := cmdOut.bits.op
    io.aluCmd.bits.convert := cmdOut.bits.convert
    io.aluCmd.bits.sfu := cmdOut.bits.sfu
    io.aluCmd.bits.reduce := cmdOut.bits.reduce
    io.aluCmd.bits.clear := cmdOut.bits.clear
    io.aluCmd.bits.last := cmdOut.bits.last
    io.aluCmd.bits.writeB := cmdOut.bits.writeB
    cmdOut.ready := issAllRdy

    when(io.cmdIn.fire) {
      lock := 1.B
    }.elsewhen(io.aluLast) {
      lock := 0.B
    }

}
object VecCtrl extends App {
  ChiselStage.emitSystemVerilog(
    new VecCtrl(VecParams()),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/VecCtrl"
    )
  )
}
