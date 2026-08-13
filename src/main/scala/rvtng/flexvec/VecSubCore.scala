package rvtng.flexvec

import chisel3._
import chisel3.experimental.hierarchy.{Definition, Instance, instantiable, public}
import chisel3.util._
import xs.utils.mbist.{MbistBus, MbistPipeline}
import xs.utils.sram.{SramCtrlBundle, SramHelper}

private class VecSubCoreIssueMeta(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val unit = UInt(2.W)
    val aluGroup = UInt(3.W)
    val aluOp = UInt(4.W)
    val rm = UInt(3.W)
    val imm = UInt(5.W)
    val scalarMask = UInt(params.subRegLaneWidth.W)
    val writeAddr = UInt((params.log2MaxThreadCount + params.log2VecRegCount).W)
    val writesScalar = Bool()
    val scalarWriteAddr = UInt(3.W)
}

@instantiable
class VecSubCore(params: VecParams, groupId: Int) extends Module {
    @public val io = IO(new Bundle {
        val issueReq = Flipped(Decoupled(new VecGroupIssueReq(params)))
        //LSU 写 RF：load 返回数据写回 RF
        val lsuWrite = Flipped(Decoupled(new SubRegfileWriteReq(params)))
        val shuffleWrite = Input(Valid(new SubRegfileWriteReq(params)))
        //SubCore 读 RF 后，把数据返回给 VecGroup，用于 LSU和shuffle
        val extReadResp = Valid(new SubRegfileReadResp(params))
        val scalarWrite = Valid(new VecGroupScalarWriteReq(params))
    })
    private val issuePipeDepth = 8
    private val rf = Module(new SubRegisterFile(params))
    private val mbistPipeline = MbistPipeline.PlaceMbistPipeline(1, s"G${groupId}_SubCore", true, instance = true).get
    @public val mbistNode = mbistPipeline.myNode
    @public val mbistIO = IO(new MbistBus(mbistPipeline.nodeParams))
    mbistPipeline.mbist <> mbistIO
    @public val ramctl = IO(Input(new SramCtrlBundle))

    private val aluDef = Definition(new VecALU(params))
    private val alu = Instance(aluDef)
    private val issuePipe = Module(new Queue(new VecSubCoreIssueMeta(params), issuePipeDepth, pipe = true, flow = false))
    private val issueNeedsRfRead =
        io.issueReq.bits.unit === VecGroupIssueUnit.subCore ||
        io.issueReq.bits.unit === VecGroupIssueUnit.lsu ||
        io.issueReq.bits.unit === VecGroupIssueUnit.shuffle

    issuePipe.io.enq.valid := io.issueReq.valid && issueNeedsRfRead
    issuePipe.io.enq.bits.threadId := io.issueReq.bits.threadId
    issuePipe.io.enq.bits.unit := io.issueReq.bits.unit
    issuePipe.io.enq.bits.aluGroup := io.issueReq.bits.aluGroup
    issuePipe.io.enq.bits.aluOp := io.issueReq.bits.aluOp
    issuePipe.io.enq.bits.rm := io.issueReq.bits.rm
    issuePipe.io.enq.bits.imm := io.issueReq.bits.imm
    issuePipe.io.enq.bits.scalarMask := io.issueReq.bits.scalarMask
    issuePipe.io.enq.bits.writeAddr := io.issueReq.bits.writeAddr
    issuePipe.io.enq.bits.writesScalar := io.issueReq.bits.writesScalar
    issuePipe.io.enq.bits.scalarWriteAddr := io.issueReq.bits.inst.s2
    io.issueReq.ready      := Mux(issueNeedsRfRead, issuePipe.io.enq.ready, false.B)

    rf.readReq.valid := issuePipe.io.enq.fire
    rf.readReq.bits.vrs1Addr := io.issueReq.bits.src1Addr
    rf.readReq.bits.vrs1Valid := io.issueReq.bits.src1Valid
    rf.readReq.bits.vrs2Addr := io.issueReq.bits.src2Addr
    rf.readReq.bits.vrs2Valid := io.issueReq.bits.src2Valid

    private val deqIsAlu = issuePipe.io.deq.bits.unit === VecGroupIssueUnit.subCore
    private val deqIsExt = issuePipe.io.deq.bits.unit === VecGroupIssueUnit.lsu ||
                            issuePipe.io.deq.bits.unit === VecGroupIssueUnit.shuffle
    when(io.issueReq.fire) {
        assert(issueNeedsRfRead, "VecSubCore received unsupported issue unit")
    }

    when(rf.readResp.valid && issuePipe.io.deq.valid) {
        assert(deqIsAlu || deqIsExt, "VecSubCore RF response has unsupported owner")
    }
    issuePipe.io.deq.ready := rf.readResp.valid

    alu.io.req.valid := issuePipe.io.deq.valid && rf.readResp.valid && deqIsAlu
    alu.io.req.bits.cmd.group := issuePipe.io.deq.bits.aluGroup
    alu.io.req.bits.cmd.groupOp := issuePipe.io.deq.bits.aluOp
    alu.io.req.bits.cmd.rm := issuePipe.io.deq.bits.rm
    alu.io.req.bits.cmd.imm := issuePipe.io.deq.bits.imm
    alu.io.req.bits.cmd.dstAddr := issuePipe.io.deq.bits.writeAddr

    alu.io.req.bits.vrs1Data := rf.readResp.bits.vrs1Data
    alu.io.req.bits.vrs2Data := rf.readResp.bits.vrs2Data
    alu.io.req.bits.scalarMask := issuePipe.io.deq.bits.scalarMask

    private val scalarWriteMetaQ = Module(new Queue(new VecGroupScalarWriteReq(params), issuePipeDepth, pipe = true, flow = false))
    scalarWriteMetaQ.io.enq.valid := alu.io.req.valid && issuePipe.io.deq.bits.writesScalar
    scalarWriteMetaQ.io.enq.bits.threadId := issuePipe.io.deq.bits.threadId
    scalarWriteMetaQ.io.enq.bits.addr := issuePipe.io.deq.bits.scalarWriteAddr
    scalarWriteMetaQ.io.enq.bits.data := 0.U
    scalarWriteMetaQ.io.deq.ready := alu.io.scalarResult.valid

    when(scalarWriteMetaQ.io.enq.valid) {
        assert(scalarWriteMetaQ.io.enq.ready, "VecSubCore scalar write metadata queue is full")
    }
    when(alu.io.scalarResult.valid) {
        assert(scalarWriteMetaQ.io.deq.valid, "VecSubCore scalar result has no metadata")
    }

    io.scalarWrite.valid := alu.io.scalarResult.valid && scalarWriteMetaQ.io.deq.valid
    io.scalarWrite.bits := scalarWriteMetaQ.io.deq.bits
    io.scalarWrite.bits.data := alu.io.scalarResult.bits

    io.extReadResp.valid := issuePipe.io.deq.valid && rf.readResp.valid && deqIsExt
    io.extReadResp.bits := rf.readResp.bits

    for (i <- 0 until params.aluGroupCount) {
        rf.nbWriteReq(i) := alu.io.writeData(i)
    }
    rf.nbWriteReq(params.aluGroupCount) := io.shuffleWrite

    rf.blockWriteReq <> io.lsuWrite

    SramHelper.genSramCtrlBundleTop() := ramctl
}
