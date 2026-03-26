package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._

// 控制顶层，产生所有控制信号
// 内部由一个 Dispatcher 和四个 LaneCmdGen 组成，掩盖执行延迟。

// 注意，外部需要有门控机制，保证上一组向量运算执行结束前
// 不开始新的向量运算请求。
// 这种门控机制，保证了内部实现的一些简化。

class VecCtrl(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new VecReq(params)))
        val ldACmd = Decoupled(new VecLSUCmd(params))
        val ldBCmd = Decoupled(new VecLSUCmd(params))
        val stCCmd = Decoupled(new VecLSUCmd(params))
        val aluCmd = Decoupled(new VecALUCmd(params))
    })
    // 内部拆分机制，及拆分后的任务下发机制
    val dispatcher = Module(new VecDispatcher(params)).io
    val laneCmdGens = Seq.fill(4)(Module(new VecLaneCmdGen(params)).io)

    dispatcher.cmdIn <> io.cmdIn
    dispatcher.cmdOut.ready := laneCmdGens.map(_.cmdIn.ready).reduce(_ || _)
    val select_oh = PriorityEncoderOH(laneCmdGens.map(_.cmdIn.ready))
    laneCmdGens.zipWithIndex.foreach { case (gen, i) =>
        gen.cmdIn.valid := dispatcher.cmdOut.valid && select_oh(i)
        gen.cmdIn.bits := dispatcher.cmdOut.bits
    }

    // laneCmdGen 输出的命令进行仲裁，选择合适输出
    // 注意，这里仲裁逻辑比较特别，有一个隐含的 B Reg Queue，记录先前仲裁出的选项，写入 ldB 队列的情况。
    // 当队列非空时，仅能发射来自队列首项 LaneCmdGen 的命令，或者其它不需要读取 ldB 队列的命令。
    // 每周期仅能发射一个命令，优先发射不来自队列的命令。
    // 如果队列之外没有满足入队条件的，再按照队列的顺序执行发射任务。
    val newVecNoReadB = laneCmdGens.map(iter => {
        iter.cmdOut.valid && iter.cmdOut.bits.ldB.valid
    }) // 当写 B 仲裁队列非空时，可以进入仲裁队列的有效项目
    val newVecNoReadBOH = PriorityEncoderOH(newVecNoReadB)
    val anyNewVecNoReadB = newVecNoReadB.reduce(_ | _)
    val newVec = laneCmdGens.map(iter => {
        iter.cmdOut.valid
    }) // 当写 B 仲裁队列为空时，可以进入仲裁队列的有效项目，固定优先级编码
    val newVecOH = PriorityEncoderOH(newVec)
    val anyNewVec = newVec.reduce(_ | _)

    // 仲裁队列，写了 B 的项目，需要按照写入顺序再次调度
    val wrBArbQueue = Module(new Queue(Vec(4, Bool()), 4, true, false)).io
    chisel3.assert(!(anyNewVecNoReadB && !wrBArbQueue.enq.ready))

    val seqIssue = Wire(Vec(4, Bool()))

    // 最终选择的发射信号
    val selVld = Mux1H(seqIssue, laneCmdGens.map(_.cmdOut.valid))
    val selPld = Mux1H(seqIssue, laneCmdGens.map(_.cmdOut.bits))

    // 发射信号
    val issAllRdy = io.ldACmd.ready && io.ldBCmd.ready &&
                    io.stCCmd.ready && io.aluCmd.ready
    val selFire = issAllRdy & selVld

    wrBArbQueue.deq.ready := 0.B
    when(anyNewVecNoReadB) {
        // 发射 newVecNoReadBOH 项目
        seqIssue := newVecNoReadBOH
    }.elsewhen(wrBArbQueue.deq.valid) {
        // 发射 wrBArbQueue 项目
        seqIssue := wrBArbQueue.deq.bits
        wrBArbQueue.deq.ready := selFire
    }.otherwise {
        // 发射 newVecOH 项目
        seqIssue := newVecOH
    }

    wrBArbQueue.enq.valid := selFire & selPld.writeB
    wrBArbQueue.enq.bits := seqIssue
    chisel3.assert(!(wrBArbQueue.enq.valid & !wrBArbQueue.enq.ready))

    io.ldACmd.valid := issAllRdy & selVld & selPld.ldA.valid
    io.ldBCmd.valid := issAllRdy & selVld & selPld.ldB.valid
    io.stCCmd.valid := issAllRdy & selVld & selPld.stC.valid
    io.aluCmd.valid := issAllRdy & selVld

    laneCmdGens.zipWithIndex.foreach{ case (iter, index) => {
        iter.cmdOut.ready := issAllRdy & seqIssue(index)
    }}

    // 控制信号传递
    io.ldACmd.bits := selPld.ldA.bits
    io.ldBCmd.bits := selPld.ldB.bits
    io.stCCmd.bits := selPld.stC.bits
    io.aluCmd.bits.op := selPld.op
    io.aluCmd.bits.convert := selPld.convert
    io.aluCmd.bits.sfu := selPld.sfu
    io.aluCmd.bits.reduce := selPld.reduce
    io.aluCmd.bits.clear := selPld.clear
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
