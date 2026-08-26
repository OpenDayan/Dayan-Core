package rvtng.flexvec

import chisel3._
import chisel3.experimental.hierarchy.{Definition, Instance}
import chisel3.util._

class VecGroupCtrl(params: VecParams) extends Module {
    require(params.subRegBankCount == 4)
    FlexVecTiming.requireSchedulerCompatible(params)

    val io = IO(new Bundle {
        val groupId = Input(UInt(math.max(1, log2Ceil(params.maxVecGroup)).W))
        val taskIn = Flipped(Decoupled(new VecVForkTaskReq(params)))
        val taskResp = Decoupled(new VecVForkTaskResp(params))

        val instReq = Vec(params.maxThreadCount, Decoupled(new VecInstFetchReq(params)))
        val instResp = Input(Vec(params.instQueueBank, new VecInstFetchResp(params)))

        val issueReq = Decoupled(new VecGroupIssueReq(params))
        val issueResp = Flipped(Valid(new VecGroupIssueResp(params)))
        val scalarIssueReq = Decoupled(new VecGroupScalarIssueReq(params))
        val scalarIssueResp = Flipped(Valid(new VecGroupScalarIssueResp(params)))
        val vectorScalarResp = Flipped(Valid(UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)))
        val taskAlloc = Valid(UInt(math.max(1, log2Ceil(params.maxThreadCount)).W))
    })

    private val threadDef = Definition(new VecGroupThreadController(params))
    private val threads = Seq.tabulate(params.maxThreadCount) { t =>
        val thread = Instance(threadDef)
        thread.suggestName(s"thread_$t")
        thread
    }
    private val rfBankCount = params.subRegBankCount
    private val maxFixedLatency = FlexVecTiming.schedulerFixedLatencies(params).max
    private val subCoreRfReadLatency = FlexVecTiming.subCoreRfReadLatency
    private val maxIssueDelay = FlexVecTiming.maxVectorIssueDelay
    private val rfReserveDepth = maxFixedLatency + subCoreRfReadLatency + maxIssueDelay + 1
    private val aluGroupRatios = Seq(
        params.muxMinMaxRatio,
        params.fpAddSubRatio,
        params.multiplyRatio,
        params.integerRatio,
        params.sfuRatio,
        params.convertRatio
    )
    private val maxAluGroupRatio = aluGroupRatios.max
    private val aluGroupReserveWidth = math.max(1, log2Ceil(maxAluGroupRatio))
    private val rfReserveIdxWidth = math.max(1, log2Ceil(rfReserveDepth))
    private val rfReserved = RegInit(VecInit(Seq.fill(rfReserveDepth)(0.U(rfBankCount.W))))
    private val aluGroupReserved = RegInit(VecInit(Seq.fill(params.aluGroupCount)(0.U(aluGroupReserveWidth.W))))

    private val threadReady = VecInit(threads.map(_.io.taskIn.ready))
    io.taskIn.ready := threadReady.asUInt.orR
    io.taskAlloc.valid := io.taskIn.fire
    io.taskAlloc.bits := PriorityEncoder(threadReady)
    for (t <- 0 until params.maxThreadCount) {
        val earlierReady = if (t == 0) false.B else VecInit(threadReady.take(t)).asUInt.orR
        threads(t).io.taskIn.valid := io.taskIn.valid && threadReady(t) && !earlierReady
        threads(t).io.taskIn.bits := io.taskIn.bits
        threads(t).io.groupId := io.groupId
        threads(t).io.threadId := t.U

        io.instReq(t) <> threads(t).io.instReq
        threads(t).io.instResp := io.instResp
        threads(t).io.issueResp := io.issueResp
        threads(t).io.scalarIssueResp := io.scalarIssueResp
        threads(t).io.vectorScalarResp := io.vectorScalarResp
    }

    private def bankMask(bank: UInt): UInt = UIntToOH(bank, rfBankCount)
    private def src2NeedsRfRead(req: VecGroupIssueReq): Bool =
        req.src2Valid && !(req.src1Valid && req.src1Addr === req.src2Addr)

    private def issueHasStructuralConflict(req: VecGroupIssueReq): Bool = {
        val issueDelayExt = req.issueDelay.pad(rfReserveIdxWidth)
        val src1Offset = issueDelayExt + 1.U(rfReserveIdxWidth.W)
        val src2Offset = issueDelayExt + 2.U(rfReserveIdxWidth.W)
        val src1Conflict = req.src1Valid && rfReserved(src1Offset)(req.src1Bank)
        val src2Conflict = src2NeedsRfRead(req) && rfReserved(src2Offset)(req.src2Bank)
        val writeOffset =
            (req.fixedLatency + subCoreRfReadLatency.U + req.issueDelay)(rfReserveIdxWidth - 1, 0)
        val writeConflict =
            req.writesVec && !req.variableLatency && rfReserved(writeOffset)(req.writeBank)
        val fixedAlu =
            !req.variableLatency && req.fixedLatency =/= 0.U &&
            req.aluGroup =/= VecGroupAluGroup.none && req.aluGroup < params.aluGroupCount.U
        val groupReserved = MuxLookup(req.aluGroup, 0.U)(
            Seq.tabulate(params.aluGroupCount)(g => g.U -> aluGroupReserved(g))
        )
        val aluConflict = fixedAlu && groupReserved =/= 0.U
        src1Conflict || src2Conflict || writeConflict || aluConflict
    }

    private val issueArb = Module(new RRArbiter(new VecGroupIssueReq(params), params.maxThreadCount, initLastGrant = true))
    private val scalarIssueArb = Module(new RRArbiter(new VecGroupScalarIssueReq(params), params.maxThreadCount, initLastGrant = true))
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

    private val rfReserveAdd = Wire(Vec(rfReserveDepth, UInt(rfBankCount.W)))
    for (i <- 0 until rfReserveDepth) {
        rfReserveAdd(i) := 0.U
    }
    private val nextAluGroupReserved = Wire(Vec(params.aluGroupCount, UInt(aluGroupReserveWidth.W)))
    for (g <- 0 until params.aluGroupCount) {
        nextAluGroupReserved(g) := Mux(aluGroupReserved(g) === 0.U, 0.U, aluGroupReserved(g) - 1.U)
    }

    when(io.issueReq.fire) {
        when(io.issueReq.bits.src1Valid) {
            for (i <- 0 until rfReserveDepth) {
                when(io.issueReq.bits.issueDelay === i.U) {
                    rfReserveAdd(i) := bankMask(io.issueReq.bits.src1Bank)
                }
            }
        }
        when(src2NeedsRfRead(io.issueReq.bits)) {
            val src2OffsetAfterShift = io.issueReq.bits.issueDelay + 1.U
            for (i <- 0 until rfReserveDepth) {
                when(src2OffsetAfterShift === i.U) {
                    rfReserveAdd(i) := bankMask(io.issueReq.bits.src2Bank)
                }
            }
        }
        when(io.issueReq.bits.writesVec && !io.issueReq.bits.variableLatency) {
            val writeOffsetAfterShift =
                (io.issueReq.bits.fixedLatency + (subCoreRfReadLatency - 1).U +
                    io.issueReq.bits.issueDelay)(rfReserveIdxWidth - 1, 0)
            for (i <- 0 until rfReserveDepth) {
                when(writeOffsetAfterShift === i.U) {
                    rfReserveAdd(i) := bankMask(io.issueReq.bits.writeBank)
                }
            }
        }

        when(!io.issueReq.bits.variableLatency && io.issueReq.bits.fixedLatency =/= 0.U &&
            io.issueReq.bits.aluGroup =/= VecGroupAluGroup.none &&
            io.issueReq.bits.aluGroup < params.aluGroupCount.U) {
            val reserveCycles = MuxLookup(io.issueReq.bits.aluGroup, 0.U(aluGroupReserveWidth.W))(
                Seq.tabulate(params.aluGroupCount) { g =>
                    g.U -> (aluGroupRatios(g) - 1).U(aluGroupReserveWidth.W)
                }
            )
            for (g <- 0 until params.aluGroupCount) {
                when(io.issueReq.bits.aluGroup === g.U) {
                    nextAluGroupReserved(g) := reserveCycles
                }
            }
        }
    }
    for (i <- 0 until rfReserveDepth) {
        rfReserved(i) := shiftedRfReserved(i) | rfReserveAdd(i)
    }
    for (g <- 0 until params.aluGroupCount) {
        aluGroupReserved(g) := nextAluGroupReserved(g)
    }
}
