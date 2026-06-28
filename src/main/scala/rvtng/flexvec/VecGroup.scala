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

    private def isLsuSparse(req: VecGroupIssueReq): Bool =
        req.subOp === VecGroupSubOp.lsuSparseIndexed || req.subOp === VecGroupSubOp.lsuSparseDyn

    private def lsuOp(req: VecGroupIssueReq): VecLSUOp.Type = {
        val op = Wire(VecLSUOp())
        op := VecLSUOp.uramLoad
        when(req.subOp === VecGroupSubOp.lsuRegularStore) {
            op := VecLSUOp.uramStore
        }.elsewhen(isLsuSparse(req)) {
            op := VecLSUOp.sparseLoad
            when(!req.writesVec) {
                op := VecLSUOp.sparseStore
            }.elsewhen(req.inst.op6 === "b010011".U) {
                op := VecLSUOp.sparseIntAdd
            }.elsewhen(req.inst.op6 === "b010100".U) {
                op := VecLSUOp.sparseIntAnd
            }.elsewhen(req.inst.op6 === "b010101".U) {
                op := VecLSUOp.sparseIntOr
            }.elsewhen(req.inst.op6 === "b010110".U) {
                op := VecLSUOp.sparseIntXor
            }
        }
        op
    }

    private def lsuMask(req: VecGroupIssueReq): UInt = {
        val mask = Wire(UInt(params.laneWidth.W))
        val fullMask = Fill(params.laneWidth, true.B)
        val instMask = req.inst.data(params.laneWidth - 1, 0)
        mask := instMask
        when(req.subOp === VecGroupSubOp.lsuRegularLoad) {
            mask := fullMask
        }.elsewhen(req.subOp === VecGroupSubOp.lsuRegularStore && !req.inst.raw(22)) {
            mask := fullMask
        }
        mask
    }

    private val lsuInput = Wire(new VecLSUInput(params))
    lsuInput.cmd.threadId := ctrl.io.issueReq.bits.threadId
    lsuInput.cmd.variableId := ctrl.io.issueReq.bits.variableId
    lsuInput.cmd.op := lsuOp(ctrl.io.issueReq.bits)
    lsuInput.cmd.rfWriteAddr := ctrl.io.issueReq.bits.writeAddr
    lsuInput.cmd.scalar := ctrl.io.issueReq.bits.inst.data
    lsuInput.cmd.mask := lsuMask(ctrl.io.issueReq.bits)
    lsuInput.rfData := 0.U.asTypeOf(lsuInput.rfData)

    private val lsuCanAccept = lsu.io.cmdCredit =/= 0.U

    for (i <- 0 until params.maxVecSubCore) {
        subCores(i).io.issueReq.valid := ctrl.io.issueReq.valid && ctrlIssueToSubCore
        subCores(i).io.issueReq.bits := ctrl.io.issueReq.bits
        subCores(i).io.lsuWrite <> lsu.io.rfWriteReq(i)
    }

    io.issueReq.bits := ctrl.io.issueReq.bits
    io.issueReq.valid := ctrl.io.issueReq.valid && !ctrlIssueToSubCore && !ctrlIssueToLSU

    lsu.io.cmd.valid := ctrl.io.issueReq.valid && ctrlIssueToLSU && lsuCanAccept
    lsu.io.cmd.bits := lsuInput

    private val subCoreReadyAll = VecInit(subCores.map(_.io.issueReq.ready)).asUInt.andR
    ctrl.io.issueReq.ready := Mux(ctrlIssueToSubCore,
        subCoreReadyAll,
        Mux(ctrlIssueToLSU, lsuCanAccept, io.issueReq.ready)
    )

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
