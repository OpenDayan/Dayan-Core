package rvtng.flexvec

import chisel3._
import chisel3.util._

class VecGroupScalarReadReq(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val addr = UInt(3.W)
    val secondValid = Bool()
    val secondAddr = UInt(3.W)
}

class VecGroupScalarReadResp extends Bundle {
    val data = UInt(64.W)
    val secondData = UInt(64.W)
}

class VecGroupScalarWriteReq(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val addr = UInt(3.W)
    val data = UInt(64.W)
}

private class VecGroupScalerStage0(params: VecParams) extends Bundle {
    val req = new VecGroupScalarIssueReq(params)
    val src1 = UInt(64.W)
    val src2 = UInt(64.W)
}

private class VecGroupScalerStage1(params: VecParams) extends Bundle {
    val resp = new VecGroupScalarIssueResp(params)
    val writeValid = Bool()
    val writeAddr = UInt(3.W)
    val nonIterWriteData = UInt(64.W)
    val iterBase = UInt(64.W)
    val iterDelta = UInt(64.W)
    val isIterator = Bool()
}

/*
* Group shared Scaler unit:
*   - 每个 thread 有 8 项 64-bit scaler register。
*   - 整个 group 共享一个 scalar register file；辅助读取可同时取得两个 LSU 元数据操作数。
*   - 标量指令统一经过三级弹性流水返回。
*/
class VecGroupScaler(params: VecParams) extends Module {
    private val pcWidth = params.log2MaxInstCount + 1
    private val threadIdWidth = math.max(1, log2Ceil(params.maxThreadCount))

    val io = IO(new Bundle {
        val req = Flipped(Decoupled(new VecGroupScalarIssueReq(params)))
        val resp = Decoupled(new VecGroupScalarIssueResp(params))
        val readReq = Flipped(Valid(new VecGroupScalarReadReq(params)))
        val readResp = Valid(new VecGroupScalarReadResp)
        val writeReq = Flipped(Valid(new VecGroupScalarWriteReq(params)))
        val clear = Flipped(Valid(UInt(threadIdWidth.W)))
    })

    private val regs = Reg(Vec(params.maxThreadCount, Vec(8, UInt(64.W))))
    private val regValid = RegInit(VecInit(Seq.fill(params.maxThreadCount)(0.U(8.W))))

    private def readScalar(thread: UInt, addr: UInt): UInt =
        Mux(regValid(thread)(addr), regs(thread)(addr), 0.U)

    private val pipe0Valid = RegInit(false.B)
    private val pipe0 = Reg(new VecGroupScalerStage0(params))
    private val pipe1Valid = RegInit(false.B)
    private val pipe1 = Reg(new VecGroupScalerStage1(params))
    private val pipe2Valid = RegInit(false.B)
    private val pipe2Resp = Reg(new VecGroupScalarIssueResp(params))
    private val pipe2WriteValid = RegInit(false.B)
    private val pipe2WriteAddr = Reg(UInt(3.W))
    private val pipe2WriteData = Reg(UInt(64.W))
    private val pipe2Ready = !pipe2Valid || io.resp.ready
    private val pipe1Ready = !pipe1Valid || pipe2Ready
    private val pipe0Ready = !pipe0Valid || pipe1Ready

    io.req.ready := pipe0Ready
    io.resp.valid := pipe2Valid
    io.resp.bits := pipe2Resp

    private val readThread = RegEnable(io.readReq.bits.threadId, io.readReq.valid)
    private val readAddr = RegEnable(io.readReq.bits.addr, io.readReq.valid)
    private val readSecondValid = RegEnable(io.readReq.bits.secondValid, io.readReq.valid)
    private val readSecondAddr = RegEnable(io.readReq.bits.secondAddr, io.readReq.valid)
    io.readResp.valid := RegNext(io.readReq.valid, false.B)
    io.readResp.bits.data := readScalar(readThread, readAddr)
    io.readResp.bits.secondData := Mux(readSecondValid,
        readScalar(readThread, readSecondAddr), 0.U)

    private val src1Lo = pipe0.src1(31, 0)
    private val src2Lo = pipe0.src2(31, 0)
    private val shamt = src2Lo(4, 0)
    private val scalarResult32 = WireDefault(0.U(32.W))
    switch(pipe0.req.op) {
        is(VecGroupScalarOp.rol) {
            scalarResult32 := (src1Lo << shamt)(31, 0) | (src1Lo >> (32.U - shamt))
        }
        is(VecGroupScalarOp.sll) { scalarResult32 := (src1Lo << shamt)(31, 0) }
        is(VecGroupScalarOp.sra) { scalarResult32 := (src1Lo.asSInt >> shamt).asUInt }
        is(VecGroupScalarOp.srl) { scalarResult32 := src1Lo >> shamt }
        is(VecGroupScalarOp.add) { scalarResult32 := src1Lo + src2Lo }
        is(VecGroupScalarOp.sub) { scalarResult32 := src1Lo - src2Lo }
        is(VecGroupScalarOp.mul) { scalarResult32 := (src1Lo * src2Lo)(31, 0) }
    }

    private val logicData = VecInit((0 until 64).map { bit =>
        pipe0.req.logicLut(Cat(pipe0.src1(bit), pipe0.src2(bit)))
    }).asUInt
    private val dim0Product = (pipe0.req.d0 * pipe0.req.iterDim0Stride).pad(64)
    private val dim1Product = (pipe0.req.d1 * pipe0.req.iterDim1Stride).pad(64)
    private val iterDelta = (dim0Product +& dim1Product)(63, 0)
    private val nonIterWriteData = MuxLookup(pipe0.req.op, scalarResult32.pad(64))(Seq(
        VecGroupScalarOp.getDim -> pipe0.req.coord.pad(64),
        VecGroupScalarOp.bitwise -> logicData
    ))
    private val isIterator = pipe0.req.op === VecGroupScalarOp.getS ||
        pipe0.req.op === VecGroupScalarOp.getV

    private val isBranch = pipe0.req.op >= VecGroupScalarOp.beq && pipe0.req.op <= VecGroupScalarOp.bge
    private val branchCond = MuxLookup(pipe0.req.op, false.B)(Seq(
        VecGroupScalarOp.beq -> (pipe0.src1 === pipe0.src2),
        VecGroupScalarOp.bne -> (pipe0.src1 =/= pipe0.src2),
        VecGroupScalarOp.blt -> (src1Lo.asSInt < src2Lo.asSInt),
        VecGroupScalarOp.bge -> (src1Lo.asSInt >= src2Lo.asSInt)
    ))
    private val branchMathWidth = pcWidth + 2
    private val branchPc = pipe0.req.pc.pad(branchMathWidth).asSInt
    private val branchOffset = pipe0.req.branchOffset.asSInt.pad(branchMathWidth)
    private val branchTargetSigned = branchPc + branchOffset
    private val branchTargetUInt = branchTargetSigned.asUInt
    private val branchTargetInRange = !branchTargetSigned(branchMathWidth - 1) &&
        branchTargetUInt < pipe0.req.instCount.pad(branchMathWidth)
    private val branchTarget = branchTargetUInt(pcWidth - 1, 0)

    private val nextResp = WireDefault(0.U.asTypeOf(new VecGroupScalarIssueResp(params)))
    nextResp.threadId := pipe0.req.threadId
    nextResp.branchTaken := isBranch && branchCond && branchTargetInRange
    nextResp.branchExit := isBranch && branchCond && !branchTargetInRange
    nextResp.branchTarget := branchTarget

    private val iterWriteData = (pipe1.iterBase +& pipe1.iterDelta)(63, 0)
    private val pipe1WriteData = Mux(pipe1.isIterator, iterWriteData, pipe1.nonIterWriteData)

    when(pipe2Ready) {
        pipe2Valid := pipe1Valid
        when(pipe1Valid) {
            pipe2Resp := pipe1.resp
            pipe2WriteValid := pipe1.writeValid
            pipe2WriteAddr := pipe1.writeAddr
            pipe2WriteData := pipe1WriteData
        }
    }
    when(pipe1Ready) {
        pipe1Valid := pipe0Valid
        when(pipe0Valid) {
            pipe1.resp := nextResp
            pipe1.writeValid := pipe0.req.op =/= VecGroupScalarOp.invalid && !isBranch
            pipe1.writeAddr := pipe0.req.dstAddr
            pipe1.nonIterWriteData := nonIterWriteData
            pipe1.iterBase := pipe0.req.iterBase
            pipe1.iterDelta := iterDelta
            pipe1.isIterator := isIterator
        }
    }
    when(pipe0Ready) {
        pipe0Valid := io.req.fire
        when(io.req.fire) {
            pipe0.req := io.req.bits
            pipe0.src1 := readScalar(io.req.bits.threadId, io.req.bits.src1Addr)
            pipe0.src2 := readScalar(io.req.bits.threadId, io.req.bits.src2Addr)
        }
    }

    private val scalarPipeWrite = io.resp.fire && pipe2WriteValid
    private val pendingPipeWriteCollidesWithExternal =
        pipe2Valid && pipe2WriteValid && io.writeReq.valid &&
            pipe2Resp.threadId === io.writeReq.bits.threadId &&
            pipe2WriteAddr === io.writeReq.bits.addr
    assert(!pendingPipeWriteCollidesWithExternal,
        "VecGroupScaler cannot overlap pending scalar-pipeline and vector writes")

    private val reqUsesSources =
        io.req.bits.op <= VecGroupScalarOp.mul ||
            io.req.bits.op === VecGroupScalarOp.bitwise ||
            (io.req.bits.op >= VecGroupScalarOp.beq && io.req.bits.op <= VecGroupScalarOp.bge)
    private val reqReadsPipeWrite =
        io.req.fire && reqUsesSources && scalarPipeWrite &&
            io.req.bits.threadId === pipe2Resp.threadId &&
            (io.req.bits.src1Addr === pipe2WriteAddr || io.req.bits.src2Addr === pipe2WriteAddr)
    private val reqReadsExternalWrite =
        io.req.fire && reqUsesSources && io.writeReq.valid &&
            io.req.bits.threadId === io.writeReq.bits.threadId &&
            (io.req.bits.src1Addr === io.writeReq.bits.addr ||
                io.req.bits.src2Addr === io.writeReq.bits.addr)
    assert(!reqReadsPipeWrite && !reqReadsExternalWrite,
        "VecGroupScaler does not bypass a same-cycle scalar RAW dependency")

    for (thread <- 0 until params.maxThreadCount) {
        val pipeThreadHit = scalarPipeWrite && pipe2Resp.threadId === thread.U
        val extThreadHit = io.writeReq.valid && io.writeReq.bits.threadId === thread.U
        val validAfterPipe = Mux(pipeThreadHit,
            regValid(thread).bitSet(pipe2WriteAddr, true.B), regValid(thread))
        val validAfterExt = Mux(extThreadHit,
            validAfterPipe.bitSet(io.writeReq.bits.addr, true.B), validAfterPipe)
        when(io.clear.valid && io.clear.bits === thread.U) {
            regValid(thread) := 0.U
        }.otherwise {
            regValid(thread) := validAfterExt
        }
        for (addr <- 0 until 8) {
            val pipeHit = pipeThreadHit && pipe2WriteAddr === addr.U
            val extHit = extThreadHit &&
                io.writeReq.bits.addr === addr.U
            when(pipeHit) {
                regs(thread)(addr) := pipe2WriteData
            }
            when(extHit) {
                regs(thread)(addr) := io.writeReq.bits.data
            }
        }
    }

    when(io.clear.valid) {
        assert(!io.req.valid || io.req.bits.threadId =/= io.clear.bits,
            "VecGroupScaler cannot retain a scalar request across its thread clear")
        assert(!pipe0Valid || pipe0.req.threadId =/= io.clear.bits,
            "VecGroupScaler cannot clear a thread with a stage-0 request")
        assert(!pipe1Valid || pipe1.resp.threadId =/= io.clear.bits,
            "VecGroupScaler cannot clear a thread with a stage-1 request")
        assert(!pipe2Valid || pipe2Resp.threadId =/= io.clear.bits,
            "VecGroupScaler cannot clear a thread with a pending response")
        assert(!io.writeReq.valid || io.writeReq.bits.threadId =/= io.clear.bits,
            "VecGroupScaler cannot clear a thread while a vector compare writes it")
        assert(!io.readReq.valid || io.readReq.bits.threadId =/= io.clear.bits,
            "VecGroupScaler cannot clear a thread while accepting its auxiliary read")
    }
}
