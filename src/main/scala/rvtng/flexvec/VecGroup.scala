package rvtng.flexvec

import chisel3._
import chisel3.experimental.hierarchy.{Instantiate, instantiable, public}
import chisel3.util._

@instantiable
class VecGroup(params: VecParams) extends Module {
    require(params.maxVecSubCore == 4, "VecGroup currently supports four VecSubCore modules")

    @public val io = IO(new Bundle {
        val groupId = Input(UInt(math.max(1, log2Ceil(params.maxVecGroup)).W))
        val taskIn = Flipped(Decoupled(new VecVForkTaskReq(params)))
        val taskResp = Decoupled(new VecVForkTaskResp(params))

        val instReq = Vec(params.maxThreadCount, Decoupled(new VecInstFetchReq(params)))
        val instResp = Input(Vec(params.instQueueBank, new VecInstFetchResp(params)))

        val issueReq = Decoupled(new VecGroupIssueReq(params))
        val issueResp = Flipped(Valid(new VecGroupIssueResp(params)))

        val uramReq = Decoupled(new VecLSUUramReq(params))
        val uramResp = Flipped(Decoupled(new VecLSUUramResp(params)))
        val sparseReq = Decoupled(new VecLSUSparseReq(params))
        val sparseResp = Flipped(Decoupled(new VecLSUSparseResp(params)))
    })

    private val ctrl = Module(new VecGroupCtrl(params))
    private val scaler = Module(new VecGroupScaler(params))
    private val lsu = Module(new VecLSU(params))
    private val subCores = Seq.fill(params.maxVecSubCore)(Instantiate(new VecSubCore(params)))
    private val ctrlIssueToSubCore = ctrl.io.issueReq.bits.unit === VecGroupIssueUnit.subCore
    private val ctrlIssueToLSU = ctrl.io.issueReq.bits.unit === VecGroupIssueUnit.lsu

    ctrl.io.groupId := io.groupId
    ctrl.io.taskIn <> io.taskIn
    io.taskResp <> ctrl.io.taskResp
    io.instReq <> ctrl.io.instReq
    ctrl.io.instResp := io.instResp

    private def isLsuRegularStore(req: VecGroupIssueReq): Bool =
        req.subOp === VecGroupSubOp.lsuRegularStore
    private def isLsuSparse(req: VecGroupIssueReq): Bool =
        req.subOp === VecGroupSubOp.lsuSparseIndexed || req.subOp === VecGroupSubOp.lsuSparseDyn
    private def lsuNeedsAddr(req: VecGroupIssueReq): Bool =
        req.src1Valid && !isLsuRegularStore(req)
    private def lsuNeedsData(req: VecGroupIssueReq): Bool =
        isLsuRegularStore(req) || (isLsuSparse(req) && req.src2Valid)
    private def sparseOp(req: VecGroupIssueReq): UInt = {
        val op = Wire(UInt(6.W))
        op := SparseMemOp.sm2v
        when(!req.writesVec) {
            op := SparseMemOp.v2sm
        }.elsewhen(req.inst.op6 === "b010011".U) {
            op := SparseMemOp.intAdd
        }.elsewhen(req.inst.op6 === "b010100".U) {
            op := SparseMemOp.intAnd
        }.elsewhen(req.inst.op6 === "b010101".U) {
            op := SparseMemOp.intOr
        }.elsewhen(req.inst.op6 === "b010110".U) {
            op := SparseMemOp.intXor
        }
        op
    }
    private def lsuMask(req: VecGroupIssueReq): UInt = {
        val mask = Wire(UInt(params.laneWidth.W))
        val fullSubRegMask = Fill(params.subRegLaneWidth, true.B)
        val instMask = req.inst.data(params.laneWidth - 1, 0)
        mask := instMask
        when(req.subOp === VecGroupSubOp.lsuRegularLoad) {
            mask := fullSubRegMask
        }.elsewhen(req.subOp === VecGroupSubOp.lsuRegularStore && !req.inst.raw(22)) {
            mask := fullSubRegMask
        }
        mask
    }

    private val lsuReadReq = Wire(new VecSubCoreReadReq(params))
    lsuReadReq.vrs1Addr := ctrl.io.issueReq.bits.src1Addr
    lsuReadReq.vrs1Valid := ctrl.io.issueReq.bits.src1Valid
    lsuReadReq.vrs2Addr := ctrl.io.issueReq.bits.src2Addr
    lsuReadReq.vrs2Valid := ctrl.io.issueReq.bits.src2Valid
    lsuReadReq.hasAddr := lsuNeedsAddr(ctrl.io.issueReq.bits)
    lsuReadReq.addrFromVrs2 := false.B
    lsuReadReq.hasData := lsuNeedsData(ctrl.io.issueReq.bits)
    lsuReadReq.dataFromVrs2 := isLsuSparse(ctrl.io.issueReq.bits)

    private val lsuCmd = Wire(new VecLSUCmd(params))
    lsuCmd.threadId := ctrl.io.issueReq.bits.threadId
    lsuCmd.variableId := ctrl.io.issueReq.bits.variableId
    lsuCmd.subCore := ctrl.io.issueReq.bits.subCore
    lsuCmd.writeAddr := ctrl.io.issueReq.bits.writeAddr
    lsuCmd.baseAddr := ctrl.io.issueReq.bits.inst.data(params.sparsememAddrBits - 1, 0)
    lsuCmd.mask := lsuMask(ctrl.io.issueReq.bits)
    lsuCmd.sparseOp := sparseOp(ctrl.io.issueReq.bits)
    lsuCmd.needsAddr := lsuReadReq.hasAddr
    lsuCmd.needsData := lsuReadReq.hasData
    lsuCmd.writesVec := ctrl.io.issueReq.bits.writesVec
    lsuCmd.toSparse := isLsuSparse(ctrl.io.issueReq.bits)

    private val lsuHasCredits =
        (!lsuCmd.needsData || lsu.io.hasDataCredit) &&
        (!lsuCmd.needsAddr || lsu.io.hasAddrCredit)

    for (i <- 0 until params.maxVecSubCore) {
        val selected = ctrl.io.issueReq.bits.subCore === i.U
        val subCoreSelected = ctrlIssueToSubCore && selected
        val lsuSelected = ctrlIssueToLSU && selected && (lsuCmd.needsAddr || lsuCmd.needsData)
        subCores(i).io.issueReq.valid := ctrl.io.issueReq.valid && subCoreSelected
        subCores(i).io.issueReq.bits := ctrl.io.issueReq.bits
        subCores(i).io.extReadReq.valid := ctrl.io.issueReq.valid && lsuSelected && lsu.io.cmd.ready && lsuHasCredits
        subCores(i).io.extReadReq.bits := lsuReadReq
        lsu.io.rfReadResp(i) <> subCores(i).io.extReadResp
        subCores(i).io.lsuWrite.valid := lsu.io.rfWrite.valid && lsu.io.rfWrite.bits.subCore === i.U
        subCores(i).io.lsuWrite.bits := lsu.io.rfWrite.bits.write
    }
    io.issueReq.bits := ctrl.io.issueReq.bits
    private val lsuRfReadReady = Mux(lsuCmd.needsAddr || lsuCmd.needsData,
        Mux1H((0 until params.maxVecSubCore).map(i => (ctrl.io.issueReq.bits.subCore === i.U) -> subCores(i).io.extReadReq.ready)),
        true.B
    )
    lsu.io.cmd.valid := ctrl.io.issueReq.valid && ctrlIssueToLSU && lsuRfReadReady && lsuHasCredits
    lsu.io.cmd.bits := lsuCmd
    ctrl.io.issueReq.ready := Mux(ctrlIssueToSubCore,
        Mux1H((0 until params.maxVecSubCore).map(i => (ctrl.io.issueReq.bits.subCore === i.U) -> subCores(i).io.issueReq.ready)),
        Mux(ctrlIssueToLSU,
            lsu.io.cmd.ready && lsuRfReadReady && lsuHasCredits,
            io.issueReq.ready
        )
    )
    io.issueReq.valid := ctrl.io.issueReq.valid && !ctrlIssueToSubCore && !ctrlIssueToLSU

    lsu.io.rfWrite.ready := Mux1H((0 until params.maxVecSubCore).map(i =>
        (lsu.io.rfWrite.bits.subCore === i.U) -> subCores(i).io.lsuWrite.ready
    ))
    io.uramReq <> lsu.io.uramReq
    lsu.io.uramResp <> io.uramResp
    io.sparseReq <> lsu.io.sparseReq
    lsu.io.sparseResp <> io.sparseResp
    ctrl.io.issueResp.valid := lsu.io.issueResp.valid || io.issueResp.valid
    ctrl.io.issueResp.bits := Mux(lsu.io.issueResp.valid, lsu.io.issueResp.bits, io.issueResp.bits)

    scaler.io.req <> ctrl.io.scalarIssueReq
    ctrl.io.scalarIssueResp.valid := scaler.io.resp.valid
    ctrl.io.scalarIssueResp.bits := scaler.io.resp.bits
    scaler.io.resp.ready := true.B
}
