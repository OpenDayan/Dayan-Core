package rvtng.flexvec

import chisel3._
import chisel3.util._

class VecGroupCtrl(params: VecParams, groupId: Int) extends Module {
    require(groupId >= 0 && groupId < params.maxVecSubCore)
    require(params.subRegBankCount == 4)

    val io = IO(new Bundle {
        val taskIn = Flipped(Decoupled(new VecVForkTaskReq(params)))
        val taskResp = Decoupled(new VecVForkTaskResp(params))

        val instReq = Vec(params.maxThreadCount, Decoupled(new VecInstFetchReq(params)))
        val instResp = Input(Vec(params.instQueueBank, new VecInstFetchResp(params)))

        val issueReq = Decoupled(new VecGroupIssueReq(params))
        val issueResp = Flipped(Valid(new VecGroupIssueResp(params)))
        val scalarIssueReq = Decoupled(new VecGroupScalarIssueReq(params))
        val scalarIssueResp = Flipped(Valid(new VecGroupScalarIssueResp(params)))
    })

    private val threads = Seq.tabulate(params.maxThreadCount) { t =>
        Module(new VecGroupThreadController(params, groupId, t))
    }
    private val rfBankCount = params.subRegBankCount
    private val maxFixedLatency = Seq(
        params.vecShuffleLatency,
        params.vecIntLatency,
        params.vecFpLatency,
        params.vecMuxLatency,
        params.vecCmpLatency
    ).max
    private val rfReserveDepth = maxFixedLatency + 3
    private val aluReserveDepth = maxFixedLatency
    private val aluGroupCount = 7
    private val rfReserveIdxWidth = math.max(1, log2Ceil(rfReserveDepth))
    private val rfReserved = RegInit(VecInit(Seq.fill(rfReserveDepth)(0.U(rfBankCount.W))))
    private val aluReserved = RegInit(VecInit(Seq.fill(aluReserveDepth)(0.U(aluGroupCount.W))))

    private val threadReady = VecInit(threads.map(_.io.taskIn.ready))
    io.taskIn.ready := threadReady.asUInt.orR
    for (t <- 0 until params.maxThreadCount) {
        val earlierReady = if (t == 0) false.B else VecInit(threadReady.take(t)).asUInt.orR
        threads(t).io.taskIn.valid := io.taskIn.valid && threadReady(t) && !earlierReady
        threads(t).io.taskIn.bits := io.taskIn.bits

        io.instReq(t) <> threads(t).io.instReq
        threads(t).io.instResp := io.instResp
        threads(t).io.issueResp := io.issueResp
        threads(t).io.scalarIssueResp := io.scalarIssueResp
    }

    private def bankMask(bank: UInt): UInt = UIntToOH(bank, rfBankCount)

    private def issueHasStructuralConflict(req: VecGroupIssueReq): Bool = {
        val src1Conflict = req.src1Valid && rfReserved(0)(req.src1Bank)
        val src2Conflict = req.src2Valid && rfReserved(1)(req.src2Bank)
        val writeOffset = (req.fixedLatency + 2.U)(rfReserveIdxWidth - 1, 0)
        val writeConflict =
            req.writesVec && !req.variableLatency && rfReserved(writeOffset)(req.writeBank)
        val fixedAlu = !req.variableLatency && req.fixedLatency =/= 0.U && req.aluGroup =/= VecGroupAluGroup.none
        val aluConflict = fixedAlu && aluReserved(0)(req.aluGroup)
        src1Conflict || src2Conflict || writeConflict || aluConflict
    }

    private val issueArb = Module(new RRArbiter(new VecGroupIssueReq(params), params.maxThreadCount))
    private val scalarIssueArb = Module(new RRArbiter(new VecGroupScalarIssueReq(params), params.maxThreadCount))
    private val respArb = Module(new Arbiter(new VecVForkTaskResp(params), params.maxThreadCount))
    for (t <- 0 until params.maxThreadCount) {
        val structuralReady = !issueHasStructuralConflict(threads(t).io.issueReq.bits)
        issueArb.io.in(t).valid := threads(t).io.issueReq.valid && structuralReady
        issueArb.io.in(t).bits := threads(t).io.issueReq.bits
        threads(t).io.issueReq.ready := issueArb.io.in(t).ready && structuralReady
        scalarIssueArb.io.in(t) <> threads(t).io.scalarIssueReq
        respArb.io.in(t) <> threads(t).io.taskResp
    }
    io.issueReq <> issueArb.io.out
    io.scalarIssueReq <> scalarIssueArb.io.out
    io.taskResp <> respArb.io.out

    private val shiftedRfReserved = Wire(Vec(rfReserveDepth, UInt(rfBankCount.W)))
    for (i <- 0 until rfReserveDepth - 1) {
        shiftedRfReserved(i) := rfReserved(i + 1)
    }
    shiftedRfReserved(rfReserveDepth - 1) := 0.U

    private val shiftedAluReserved = Wire(Vec(aluReserveDepth, UInt(aluGroupCount.W)))
    for (i <- 0 until aluReserveDepth - 1) {
        shiftedAluReserved(i) := aluReserved(i + 1)
    }
    shiftedAluReserved(aluReserveDepth - 1) := 0.U

    private val rfReserveAdd = WireDefault(VecInit(Seq.fill(rfReserveDepth)(0.U(rfBankCount.W))))
    private val aluReserveAdd = WireDefault(VecInit(Seq.fill(aluReserveDepth)(0.U(aluGroupCount.W))))

    when(io.issueReq.fire) {
        when(io.issueReq.bits.src2Valid) {
            rfReserveAdd(0) := bankMask(io.issueReq.bits.src2Bank)
        }
        when(io.issueReq.bits.writesVec && !io.issueReq.bits.variableLatency) {
            val writeOffsetAfterShift = (io.issueReq.bits.fixedLatency + 1.U)(rfReserveIdxWidth - 1, 0)
            for (i <- 0 until rfReserveDepth) {
                when(writeOffsetAfterShift === i.U) {
                    rfReserveAdd(i) := bankMask(io.issueReq.bits.writeBank)
                }
            }
        }

        when(!io.issueReq.bits.variableLatency && io.issueReq.bits.fixedLatency =/= 0.U &&
            io.issueReq.bits.aluGroup =/= VecGroupAluGroup.none) {
            val groupMask = UIntToOH(io.issueReq.bits.aluGroup, aluGroupCount)
            for (i <- 0 until aluReserveDepth - 1) {
                when(i.U < io.issueReq.bits.fixedLatency - 1.U) {
                    aluReserveAdd(i) := groupMask
                }
            }
        }
    }
    for (i <- 0 until rfReserveDepth) {
        rfReserved(i) := shiftedRfReserved(i) | rfReserveAdd(i)
    }
    for (i <- 0 until aluReserveDepth) {
        aluReserved(i) := shiftedAluReserved(i) | aluReserveAdd(i)
    }
}

/*
* Vec Group shell. Execution units are intentionally left as external placeholder
* interfaces for the next implementation step.
*/
class VecGroup(params: VecParams, groupId: Int) extends Module {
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
    ctrl.io.taskIn <> io.taskIn
    io.taskResp <> ctrl.io.taskResp
    io.instReq <> ctrl.io.instReq
    ctrl.io.instResp := io.instResp
    io.issueReq <> ctrl.io.issueReq
    ctrl.io.issueResp := io.issueResp
    scaler.io.req <> ctrl.io.scalarIssueReq
    ctrl.io.scalarIssueResp.valid := scaler.io.resp.valid
    ctrl.io.scalarIssueResp.bits := scaler.io.resp.bits
    scaler.io.resp.ready := true.B
}
