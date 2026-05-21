package rvtng.neouram

import chisel3._
import chisel3.util._

// 注意： 由于 URAM 设计约束，Arbiter 每周期仅内从输入中选择一个有效信号。因此推翻之前的 Multi-stage 设计，转而使用更固定的一种 Multi-stage 方案
// Stage-1: RRArbiter 选择输入后被延迟一个周期，输出选择结果
// Stage-2: 根据 Stage-1 的选择结果，从inDelay中选择对应数据，延迟一个周期输出
class AtomicArbiter[T <: Data](gen: T, N: Int) extends Module {
    val io = IO(new Bundle {
        val in = Vec(N, Flipped(Decoupled(gen)))
        val inDelay = Input(Vec(N, gen))
        val out = Decoupled(gen)
    })

    val arb = Module(new RRArbiter(gen, N)).io
    arb.in <> io.in
    arb.out.ready := true.B

    val s1 = Wire(Valid(UInt(log2Ceil(N).W)))
    s1.valid := RegNext(arb.out.fire, false.B)
    s1.bits  := RegEnable(arb.chosen, arb.out.fire)

    val s2 = Wire(Valid(gen))
    s2.valid := RegNext(s1.valid, false.B)
    s2.bits  := RegEnable(io.inDelay(s1.bits), s1.valid)

    io.out.valid := s2.valid
    io.out.bits := s2.bits

    assert(!io.out.valid || io.out.ready , "Output must be ready when valid is high")
}

