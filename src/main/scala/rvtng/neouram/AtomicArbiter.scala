package rvtng.neouram

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

// 注意： 由于 URAM 设计约束，Arbiter 每周期仅内从输入中选择一个有效信号。因此推翻之前的 Multi-stage 设计，转而使用更固定的一种 Multi-stage 方案
// Stage-0: 从输入中选择一个有效项作为仲裁选项
// Stage-1: 根据 Stage-1 的仲裁结果选择输出结果
// Stage-2: Queue2 打断组合逻辑
class AtomicArbiter[T <: Data](gen: T, N: Int) extends Module {
    val io = IO(new Bundle {
        val in = Vec(N, Flipped(Decoupled(gen)))
        // 对输入 Payload 打一拍
        val inDelay = Input(Vec(N, gen))
        val out = Decoupled(gen)
    })

    // Stage-0 决策选择输入
    val arb = Module(new RRArbiter(gen, N)).io
    arb.in <> io.in
    // 流水信号
    class PipedInfo extends Bundle {
        // val in = Vec(N, gen)
        val chosen = UInt(log2Ceil(N).W)
    }

    // Stage-1 输出 Mux
    val s1 = Module(new Queue(new PipedInfo, 1, true, false)).io
    // 任意一个输入有效时，均可以触发
    s1.enq.valid := VecInit(io.in.map(_.valid)).asUInt.orR
    // s1.enq.bits.in := VecInit(io.in.map(_.bits))
    s1.enq.bits.chosen := arb.chosen
    arb.out.ready := s1.enq.ready

    // Stage-2 输出打拍
    val s2 = Module(new Queue(gen, 2, false, false)).io

    s2.enq.bits := io.inDelay(s1.deq.bits.chosen)
    s2.enq.valid := s1.deq.valid
    s1.deq.ready := s2.enq.ready

    io.out <> s2.deq
}

