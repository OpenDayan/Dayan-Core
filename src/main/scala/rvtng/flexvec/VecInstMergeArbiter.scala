package rvtng.flexvec

import chisel3._
import chisel3.util._

class VecInstMergeArbiter(params: VecParams, N: Int) extends Module {
    require(N > 0, "VecInstMergeArbiter needs at least one input")
    require(N <= params.totalThreadCount, "VecInstMergeArbiter input count must fit in VecInstFetchReq.src")

    val io = IO(new Bundle {
        val in = Vec(N, Flipped(Decoupled(new VecInstFetchReq(params))))
        val out = Decoupled(new VecInstMergedFetchReq(params))
    })

    private val selectArb = Module(new RRArbiter(
        UInt(params.log2MaxInstCount.W), N, initLastGrant = true))
    for (i <- 0 until N) {
        selectArb.io.in(i).valid := io.in(i).valid
        selectArb.io.in(i).bits := io.in(i).bits.ptr
    }

    private val selectedPtr = selectArb.io.out.bits
    private val matched = VecInit((0 until N).map { i =>
        io.in(i).valid && io.in(i).bits.ptr === selectedPtr
    })
    private val mergedReq = Wire(Decoupled(new VecInstMergedFetchReq(params)))
    mergedReq.valid := selectArb.io.out.valid
    mergedReq.bits.ptr := selectedPtr
    mergedReq.bits.dst := VecInit((0 until params.totalThreadCount).map { i =>
        if (i < N) matched(i) else false.B
    })
    selectArb.io.out.ready := mergedReq.ready

    for (i <- 0 until N) {
        io.in(i).ready := mergedReq.ready && matched(i)
    }

    io.out <> Queue(mergedReq, 1, pipe = true, flow = false)
}
