package rvtng.flexvec

import chisel3._
import chisel3.experimental.hierarchy.{Instantiate, instantiable, public}
import chisel3.util._

@instantiable
class VecSubCore(params: VecParams) extends Module {
    @public val io = IO(new Bundle {
        val issueReq = Flipped(Decoupled(new VecGroupIssueReq(params)))
        val extReadReq = Flipped(Decoupled(new VecSubCoreReadReq(params)))
        val extReadResp = Decoupled(new VecSubCoreReadResp(params))
        val lsuWrite = Flipped(Decoupled(new SubRegfileWriteReq(params)))
    })

    private val issuePipeDepth = 8
    private val rf = Module(new SubRegisterFile(params))
    private val alu = Instantiate(new VecALU(params))
    private val issuePipe = Module(new Queue(new VecGroupIssueReq(params), issuePipeDepth, pipe = true, flow = false))
    private val extMeta = Module(new Queue(new VecSubCoreReadReq(params), issuePipeDepth, pipe = true, flow = false))

    private val subCoreIssue = io.issueReq.bits.unit === VecGroupIssueUnit.subCore
    private val canAcceptAluRead = issuePipe.io.enq.ready && extMeta.io.enq.ready
    private val canAcceptExtRead = extMeta.io.enq.ready && !io.issueReq.valid

    rf.readReq.valid := issuePipe.io.enq.fire || io.extReadReq.fire
    rf.readReq.bits.vrs1Addr := Mux(io.extReadReq.fire, io.extReadReq.bits.vrs1Addr, io.issueReq.bits.src1Addr)
    rf.readReq.bits.vrs1Valid := Mux(io.extReadReq.fire, io.extReadReq.bits.vrs1Valid, io.issueReq.bits.src1Valid)
    rf.readReq.bits.vrs2Addr := Mux(io.extReadReq.fire, io.extReadReq.bits.vrs2Addr, io.issueReq.bits.src2Addr)
    rf.readReq.bits.vrs2Valid := Mux(io.extReadReq.fire, io.extReadReq.bits.vrs2Valid, io.issueReq.bits.src2Valid)
    rf.nbWriteReq := alu.io.writeData
    rf.blockWriteReq <> io.lsuWrite

    issuePipe.io.enq.valid := io.issueReq.valid && subCoreIssue && extMeta.io.enq.ready
    issuePipe.io.enq.bits := io.issueReq.bits
    extMeta.io.enq.valid :=
        (io.issueReq.valid && subCoreIssue && issuePipe.io.enq.ready) ||
        (io.extReadReq.valid && canAcceptExtRead)
    extMeta.io.enq.bits := Mux(canAcceptExtRead, io.extReadReq.bits, 0.U.asTypeOf(new VecSubCoreReadReq(params)))

    io.issueReq.ready := !subCoreIssue || canAcceptAluRead
    io.extReadReq.ready := canAcceptExtRead

    private val inst = issuePipe.io.deq.bits.inst
    private val isVectorShift = inst.op6 === "b100000".U
    private val isVectorInt = inst.op6 === "b100001".U
    private val isVectorFp = inst.op6 === "b100010".U
    private val isMuxCmp = inst.op6 === "b100011".U
    private val intMultiply = isVectorInt && inst.func8 === 0x06.U
    private val fpMultiply = isVectorFp && inst.func8(5, 3) === 2.U

    private val aluGroup = Wire(UInt(3.W))
    aluGroup := VecGroupAluGroup.muxMinMaxCompare
    when(isVectorShift || (isVectorInt && !intMultiply)) {
        aluGroup := VecGroupAluGroup.integer
    }.elsewhen(intMultiply || fpMultiply) {
        aluGroup := VecGroupAluGroup.multiply
    }.elsewhen(isVectorFp) {
        aluGroup := VecGroupAluGroup.fpAddSub
    }

    private val aluGroupOp = Wire(UInt(4.W))
    aluGroupOp := MuxLookup(inst.shift_op, IntegerGroupOp.VSll)(Seq(
        1.U -> IntegerGroupOp.VSll,
        2.U -> IntegerGroupOp.VSra,
        3.U -> IntegerGroupOp.VSrl
    ))
    when(isVectorInt) {
        aluGroupOp := Mux(intMultiply, MultiplyGroupOp.UIntMul24, inst.func8(3, 0))
    }.elsewhen(isVectorFp) {
        aluGroupOp := Mux(fpMultiply, MultiplyGroupOp.FP32Mul,
            Mux(inst.func8(5, 3) === 1.U, FPAddSubGroupOp.Sub, FPAddSubGroupOp.Add))
    }.elsewhen(isMuxCmp) {
        aluGroupOp := MuxLookup(inst.mux_cmp_kind, MuxMinMaxCompareOp.Mux2)(Seq(
            0.U -> MuxMinMaxCompareOp.Mux2,
            1.U -> MuxMinMaxCompareOp.IntCmp,
            2.U -> MuxMinMaxCompareOp.FloatCmp
        ))
    }

    private val extResp = extMeta.io.deq.bits
    private val respForExternal = extResp.hasAddr || extResp.hasData
    issuePipe.io.deq.ready := rf.readResp.valid && !respForExternal
    extMeta.io.deq.ready := rf.readResp.valid && Mux(respForExternal, io.extReadResp.ready, issuePipe.io.deq.valid)

    alu.io.req.valid := rf.readResp.valid && issuePipe.io.deq.valid && !respForExternal
    alu.io.req.bits.cmd.group := aluGroup
    alu.io.req.bits.cmd.groupOp := aluGroupOp
    alu.io.req.bits.cmd.rm := issuePipe.io.deq.bits.inst.raw(17, 15)
    alu.io.req.bits.cmd.imm := issuePipe.io.deq.bits.inst.raw(14, 10)
    alu.io.req.bits.cmd.dstAddr := issuePipe.io.deq.bits.writeAddr
    alu.io.req.bits.vrs1Data := rf.readResp.bits.vrs1Data
    alu.io.req.bits.vrs2Data := rf.readResp.bits.vrs2Data
    alu.io.req.bits.scalarMask := issuePipe.io.deq.bits.inst.data(params.subRegLaneWidth - 1, 0)

    io.extReadResp.valid := rf.readResp.valid && respForExternal
    io.extReadResp.bits.hasAddr := extResp.hasAddr
    io.extReadResp.bits.addr := Mux(extResp.addrFromVrs2, rf.readResp.bits.vrs2Data, rf.readResp.bits.vrs1Data)
    io.extReadResp.bits.hasData := extResp.hasData
    io.extReadResp.bits.data := Mux(extResp.dataFromVrs2, rf.readResp.bits.vrs2Data, rf.readResp.bits.vrs1Data)

    assert(!(io.issueReq.fire && io.issueReq.bits.unit =/= VecGroupIssueUnit.subCore),
        "VecSubCore received non-subCore issue")
    assert(!rf.readResp.valid || extMeta.io.deq.valid,
        "VecSubCore RF response has no matching issue metadata")
    assert(!rf.readResp.valid || respForExternal || issuePipe.io.deq.valid,
        "VecSubCore ALU RF response has no matching issue")
}
