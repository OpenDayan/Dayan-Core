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
    private val subCoreCount = params.maxVecSubCore
    private val subCoreIdxWidth = params.log2MaxVecSubCore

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

    private val lsuBusy = RegInit(false.B)
    private val lsuWaitingResp = RegInit(false.B)
    private val lsuBeat = RegInit(0.U(subCoreIdxWidth.W))
    private val lsuReqReg = Reg(new VecGroupIssueReq(params))
    private val lsuReq = Mux(lsuBusy, lsuReqReg, ctrl.io.issueReq.bits)
    private val lsuReqIsSparse = isLsuSparse(lsuReq)
    private val lsuReqMask = lsuMask(lsuReq)
    private val lsuBeatMask = (lsuReqMask >> (lsuBeat * params.subRegLaneWidth.U))(params.subRegLaneWidth - 1, 0)
    private val lsuBeatOffset = Wire(UInt(params.sparsememAddrBits.W))
    lsuBeatOffset := lsuBeat * params.lsuPortBytes.U

    private val lsuReadReq = Wire(new VecSubCoreReadReq(params))
    lsuReadReq.vrs1Addr := lsuReq.src1Addr
    lsuReadReq.vrs1Valid := lsuReq.src1Valid
    lsuReadReq.vrs2Addr := lsuReq.src2Addr
    lsuReadReq.vrs2Valid := lsuReq.src2Valid
    lsuReadReq.hasAddr := lsuNeedsAddr(lsuReq)
    lsuReadReq.addrFromVrs2 := false.B
    lsuReadReq.hasData := lsuNeedsData(lsuReq)
    lsuReadReq.dataFromVrs2 := lsuReqIsSparse

    private val lsuCmd = Wire(new VecLSUCmd(params))
    lsuCmd.threadId := lsuReq.threadId
    lsuCmd.variableId := lsuReq.variableId
    lsuCmd.subCore := lsuBeat
    lsuCmd.writeAddr := lsuReq.writeAddr
    lsuCmd.baseAddr := Mux(
        lsuReqIsSparse,
        lsuReq.inst.data(params.sparsememAddrBits - 1, 0),
        lsuReq.inst.data(params.sparsememAddrBits - 1, 0) + lsuBeatOffset
    )
    lsuCmd.mask := Mux(lsuReqIsSparse, lsuReqMask, lsuBeatMask)
    lsuCmd.sparseOp := sparseOp(lsuReq)
    lsuCmd.needsAddr := lsuReadReq.hasAddr
    lsuCmd.needsData := lsuReadReq.hasData
    lsuCmd.writesVec := lsuReq.writesVec
    lsuCmd.toSparse := lsuReqIsSparse

    private val lsuCanLaunch = (lsuBusy || (ctrl.io.issueReq.valid && ctrlIssueToLSU)) && !lsuWaitingResp
    private val lsuHasCredits =
        (!lsuCmd.needsData || lsu.io.hasDataCredit) &&
        (!lsuCmd.needsAddr || lsu.io.hasAddrCredit)

    for (i <- 0 until params.maxVecSubCore) {
        val selected = lsuBeat === i.U
        val subCoreSelected = ctrlIssueToSubCore
        val lsuSelected = lsuCanLaunch && selected && (lsuCmd.needsAddr || lsuCmd.needsData)
        subCores(i).io.issueReq.valid := ctrl.io.issueReq.valid && subCoreSelected
        subCores(i).io.issueReq.bits := ctrl.io.issueReq.bits
        subCores(i).io.extReadReq.valid := lsuSelected && lsu.io.cmd.ready && lsuHasCredits
        subCores(i).io.extReadReq.bits := lsuReadReq
        lsu.io.rfReadResp(i) <> subCores(i).io.extReadResp
        subCores(i).io.lsuWrite.valid := lsu.io.rfWrite.valid && lsu.io.rfWrite.bits.subCore === i.U
        subCores(i).io.lsuWrite.bits := lsu.io.rfWrite.bits.write
    }
    io.issueReq.bits := ctrl.io.issueReq.bits
    private val lsuRfReadReady = Mux(lsuCmd.needsAddr || lsuCmd.needsData,
        Mux1H((0 until params.maxVecSubCore).map(i => (lsuBeat === i.U) -> subCores(i).io.extReadReq.ready)),
        true.B
    )
    lsu.io.cmd.valid := lsuCanLaunch && lsuRfReadReady && lsuHasCredits
    lsu.io.cmd.bits := lsuCmd
    private val lsuBeatFire = lsu.io.cmd.fire
    private val lsuLastBeat = lsuReqIsSparse || lsuBeat === (subCoreCount - 1).U
    private val subCoreReadyAll = VecInit(subCores.map(_.io.issueReq.ready)).asUInt.andR
    ctrl.io.issueReq.ready := Mux(ctrlIssueToSubCore,
        subCoreReadyAll,
        Mux(ctrlIssueToLSU,
            !lsuBusy && lsuBeatFire,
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
    private val lsuLogicalRespValid = lsu.io.issueResp.valid && (!lsuBusy || lsuLastBeat)
    ctrl.io.issueResp.valid := lsuLogicalRespValid || io.issueResp.valid
    ctrl.io.issueResp.bits := Mux(lsuLogicalRespValid, lsu.io.issueResp.bits, io.issueResp.bits)

    when(!lsuBusy && ctrl.io.issueReq.fire && ctrlIssueToLSU) {
        lsuReqReg := ctrl.io.issueReq.bits
        lsuBusy := !lsuLastBeat
        lsuWaitingResp := !lsuLastBeat
        lsuBeat := 0.U
    }.elsewhen(lsuBusy && lsuBeatFire) {
        lsuWaitingResp := true.B
    }

    when(lsu.io.issueResp.valid && lsuBusy) {
        lsuWaitingResp := false.B
        when(lsuLastBeat) {
            lsuBusy := false.B
            lsuBeat := 0.U
        }.otherwise {
            lsuBeat := lsuBeat + 1.U
        }
    }

    scaler.io.req <> ctrl.io.scalarIssueReq
    ctrl.io.scalarIssueResp.valid := scaler.io.resp.valid
    ctrl.io.scalarIssueResp.bits := scaler.io.resp.bits
    scaler.io.resp.ready := true.B
}
