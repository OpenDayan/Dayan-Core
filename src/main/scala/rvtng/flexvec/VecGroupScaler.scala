package rvtng.flexvec

import chisel3._
import chisel3.util._

class VecGroupScalarReadReq(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val addr = UInt(3.W)
}

class VecGroupScalarReadResp extends Bundle {
    val data = UInt(64.W)
}

class VecGroupScalarWriteReq(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val addr = UInt(3.W)
    val data = UInt(64.W)
}

/*
* Group shared Scaler unit:
*   - 每个 thread 有 8 项 64-bit scaler register。
*   - 整个 group 共享一个 3R1W register file。
*   - 标量指令统一两拍流水返回。
*/
class VecGroupScaler(params: VecParams) extends Module {
    private val pcWidth = params.log2MaxInstCount + 1

    val io = IO(new Bundle {
        val req = Flipped(Decoupled(new VecGroupScalarIssueReq(params)))
        val resp = Decoupled(new VecGroupScalarIssueResp(params))
        val readReq = Flipped(Valid(new VecGroupScalarReadReq(params)))
        val readResp = Valid(new VecGroupScalarReadResp)
        val writeReq = Flipped(Valid(new VecGroupScalarWriteReq(params)))
    })

    private val regs = Reg(Vec(params.maxThreadCount, Vec(8, UInt(64.W))))

    private val raw = io.req.bits.inst.raw
    private val thread = io.req.bits.threadId
    private val sd = raw(25, 23)
    private val func8 = raw(22, 15)
    private val s2 = raw(14, 12)
    private val func2 = raw(11, 10)
    private val s1 = raw(9, 7)

    private val src1 = regs(thread)(s1)
    private val src2 = regs(thread)(s2)
    private val src1Lo = src1(31, 0)
    private val src2Lo = src2(31, 0)
    private val shamt = src2Lo(4, 0)

    private val isBranch = raw(31).asBool && raw(30, 26) === "b11111".U
    private val scalarResult32 = WireDefault(0.U(32.W))
    switch(func8) {
        is(0x00.U) { scalarResult32 := src1Lo + src2Lo }
        is(0x01.U) { scalarResult32 := src1Lo - src2Lo }
        is(0x03.U) { scalarResult32 := ((src1Lo << shamt)(31, 0)) | (src1Lo >> (32.U - shamt)) }
        is(0x04.U) { scalarResult32 := (src1Lo << shamt)(31, 0) }
        is(0x05.U) { scalarResult32 := (src1Lo.asSInt >> shamt).asUInt }
        is(0x06.U) { scalarResult32 := src1Lo >> shamt }
        is(0x07.U) { scalarResult32 := src1Lo & src2Lo }
        is(0x08.U) { scalarResult32 := src1Lo | src2Lo }
        is(0x09.U) { scalarResult32 := src1Lo ^ src2Lo }
    }
    private val mulResult32 = (src1Lo * src2Lo)(31, 0)

    private val coordResult = WireDefault(0.U(64.W))
    switch(func2) {
        is(0.U) { coordResult := io.req.bits.task.coord.d2 }
        is(1.U) { coordResult := io.req.bits.task.coord.d3 }
        is(2.U) { coordResult := io.req.bits.task.coord.d4 }
        is(3.U) { coordResult := io.req.bits.task.coord.d5 }
    }

    private val sIter = io.req.bits.task.csr.s(func2)
    private val vIter = io.req.bits.task.csr.v(func2)
    private val sIterResult =
        sIter.base + io.req.bits.d0 * sIter.dim0Stride + io.req.bits.d1 * sIter.dim1Stride
    private val vIterResult =
        vIter.base + io.req.bits.d0 * vIter.dim0Stride + io.req.bits.d1 * vIter.dim1Stride

    private val writeData = WireDefault(scalarResult32.pad(64))
    when(func8 === 0x02.U) {
        writeData := mulResult32.pad(64)
    }.elsewhen(func8 === 0x10.U) {
        writeData := coordResult
    }.elsewhen(func8 === 0x11.U) {
        writeData := sIterResult.pad(64)
    }.elsewhen(func8 === 0x12.U) {
        writeData := vIterResult.pad(64)
    }

    private val branchEq = Mux(func2 === 0.U, src1 === src2, src1 =/= src2)
    private val branchCmp = Mux(func2 === 0.U, src1Lo.asSInt < src2Lo.asSInt, src1Lo.asSInt >= src2Lo.asSInt)
    private val branchTaken = Mux(raw(25, 23) === 0.U, branchEq, branchCmp)
    private val branchOffset = raw(22, 15).asSInt
    private val branchTargetS = io.req.bits.pc.asSInt + branchOffset
    private val branchTargetInRange =
        branchTargetS >= 0.S && branchTargetS < io.req.bits.task.instCount.asSInt
    private val branchTargetRaw = branchTargetS.asUInt
    private val branchTarget = branchTargetRaw(pcWidth - 1, 0)

    private val reqResp = WireDefault(0.U.asTypeOf(new VecGroupScalarIssueResp(params)))
    reqResp.threadId := thread
    reqResp.branchTaken := isBranch && branchTaken && branchTargetInRange
    reqResp.branchTarget := branchTarget

    private val pipeValid = RegInit(VecInit(Seq.fill(2)(false.B)))
    private val pipeBranch = RegInit(VecInit(Seq.fill(2)(false.B)))
    private val pipeResp = Reg(Vec(2, new VecGroupScalarIssueResp(params)))
    private val pipeWriteValid = Reg(Vec(2, Bool()))
    private val pipeWriteAddr = Reg(Vec(2, UInt(3.W)))
    private val pipeWriteData = Reg(Vec(2, UInt(64.W)))
    private val pipe1Ready = !pipeValid(1) || !pipeBranch(1) || io.resp.ready
    private val pipe0Ready = !pipeValid(0) || pipe1Ready

    io.req.ready := pipe0Ready
    io.resp.valid := pipeValid(1) && pipeBranch(1)
    io.resp.bits := pipeResp(1)

    private val readThread = RegEnable(io.readReq.bits.threadId, io.readReq.valid)
    private val readAddr = RegEnable(io.readReq.bits.addr, io.readReq.valid)
    io.readResp.valid := RegNext(io.readReq.valid, false.B)
    io.readResp.bits.data := regs(readThread)(readAddr)

    when(pipeValid(1) && !pipeBranch(1) && pipeWriteValid(1)) {
        regs(pipeResp(1).threadId)(pipeWriteAddr(1)) := pipeWriteData(1)
    }
    when(io.writeReq.valid) {
        regs(io.writeReq.bits.threadId)(io.writeReq.bits.addr) := io.writeReq.bits.data
    }

    when(pipe1Ready) {
        pipeValid(1) := pipeValid(0)
        pipeBranch(1) := pipeBranch(0)
        pipeResp(1) := pipeResp(0)
        pipeWriteValid(1) := pipeWriteValid(0)
        pipeWriteAddr(1) := pipeWriteAddr(0)
        pipeWriteData(1) := pipeWriteData(0)
    }
    when(pipe0Ready) {
        pipeValid(0) := io.req.fire
        pipeBranch(0) := isBranch
        pipeResp(0) := reqResp
        pipeWriteValid(0) := !isBranch
        pipeWriteAddr(0) := sd
        pipeWriteData(0) := writeData
    }
}
