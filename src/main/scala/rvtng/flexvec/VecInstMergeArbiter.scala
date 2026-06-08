package rvtng.flexvec

import chisel3._
import chisel3.util._

class VecInstMergeArbiter(params: VecParams, N: Int) extends Module {
    require(N > 0, "VecInstMergeArbiter needs at least one input")
    require(N <= params.totalThreadCount, "VecInstMergeArbiter input count must fit in VecInstFetchReq.src")

    val io = IO(new Bundle {
        val in = Vec(N, Flipped(Decoupled(new VecInstFetchReq(params))))
        val out = Output(ValidIO(new VecInstFetchReq(params)))
    })

    val busy = RegInit(false.B)
    val issued = Reg(Vec(N, Bool()))
    val rawReq = Reg(Vec(N, Valid(new VecInstFetchReq(params))))

    val canIssue = VecInit((0 until N).map(i => rawReq(i).valid && !issued(i)))
    val hasIssue = canIssue.asUInt.orR
    val selOH = PriorityEncoderOH(canIssue)
    val selReq = Mux1H(selOH, rawReq.map(_.bits))
    val matchReq = VecInit(rawReq.map(iter => iter.valid && iter.bits.ptr === selReq.ptr))
    val issueFire = busy && hasIssue
    val nextIssued = VecInit((0 until N).map(i => issued(i) || matchReq(i)))
    val hasRemainingAfterIssue = VecInit((0 until N).map(i => rawReq(i).valid && !nextIssued(i))).asUInt.orR
    val lastIssue = !hasRemainingAfterIssue

    val inputValid = io.in.map(_.valid)
    val hasInput = VecInit(inputValid).asUInt.orR
    val canAccept = !busy || lastIssue
    val inFire = canAccept && hasInput

    for (i <- 0 until N) {
        io.in(i).ready := canAccept
    }

    // 产生输出
    io.out.valid := issueFire
    io.out.bits := selReq
    io.out.bits.src := VecInit((0 until params.totalThreadCount).map { i =>
        if (i < N) matchReq(i) else false.B
    })

    when(inFire) {
        for (i <- 0 until N) {
            rawReq(i).valid := io.in(i).valid
            rawReq(i).bits := io.in(i).bits
            issued(i) := false.B
        }
        busy := true.B
    }.elsewhen(issueFire) {
        issued := nextIssued
        busy := hasRemainingAfterIssue
    }
}
