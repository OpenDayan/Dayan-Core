package rvtng.flexvec

import chisel3._
import chisel3.util._

class VecGroup(params: VecParams, groupId: Int) extends Module {
    require(params.maxVecSubCore == 4, "VecGroup currently instantiates exactly four VecSubCore modules")

    val io = IO(new Bundle {
        val taskIn = Flipped(Decoupled(new VecVForkTaskReq(params)))
        val taskResp = Decoupled(new VecVForkTaskResp(params))

        val instReq = Vec(params.maxThreadCount, Decoupled(new VecInstFetchReq(params)))
        val instResp = Input(Vec(params.instQueueBank, new VecInstFetchResp(params)))

        val issueReq = Decoupled(new VecGroupIssueReq(params))
        val issueResp = Flipped(Valid(new VecGroupIssueResp(params)))
    })

    private val ctrl = Module(new VecGroupCtrl(params, groupId))
    private val scaler = Module(new VecGroupScaler(params))
    private val subCores = Seq.fill(4)(Module(new VecSubCore(params)))
    private val ctrlIssueToSubCore = ctrl.io.issueReq.bits.unit === VecGroupIssueUnit.subCore

    ctrl.io.taskIn <> io.taskIn
    io.taskResp <> ctrl.io.taskResp
    io.instReq <> ctrl.io.instReq
    ctrl.io.instResp := io.instResp

    for (i <- 0 until 4) {
        val selected = ctrlIssueToSubCore && ctrl.io.issueReq.bits.subCore === i.U
        subCores(i).io.issueReq.valid := ctrl.io.issueReq.valid && selected
        subCores(i).io.issueReq.bits := ctrl.io.issueReq.bits
    }
    io.issueReq.valid := ctrl.io.issueReq.valid && !ctrlIssueToSubCore
    io.issueReq.bits := ctrl.io.issueReq.bits
    ctrl.io.issueReq.ready := Mux(ctrlIssueToSubCore,
        Mux1H((0 until 4).map(i => (ctrl.io.issueReq.bits.subCore === i.U) -> subCores(i).io.issueReq.ready)),
        io.issueReq.ready
    )
    ctrl.io.issueResp := io.issueResp

    scaler.io.req <> ctrl.io.scalarIssueReq
    ctrl.io.scalarIssueResp.valid := scaler.io.resp.valid
    ctrl.io.scalarIssueResp.bits := scaler.io.resp.bits
    scaler.io.resp.ready := true.B
}
