package rvtng.flexvec

import chisel3._
import chisel3.experimental.hierarchy.{Definition, Instance}
import chisel3.util._

class VecGroupCtrlScheduleStatus(params: VecParams) extends Bundle {
    val active = Bool()
    val issueCandidate = Bool()
    val fetchWait = Bool()
    val sourceDependency = Bool()
    val destinationQueue = Bool()
    val variableId = Bool()
    val rfConflict = Bool()
    val lsuWriteConflict = Bool()
    val aluConflict = Bool()
    val aluConflictMask = UInt(params.aluGroupCount.W)
    val scalar = Bool()
    val drain = Bool()
}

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
        val lsuWriteReq = Flipped(Valid(new VecLSURfWriteInfo(params)))
        val lsuWriteFire = Input(Bool())
        val lsuWriteGrant = Output(Bool())
        val scheduleStatus = Output(new VecGroupCtrlScheduleStatus(params))
    })

    private val threadDef = Definition(new VecGroupThreadController(params, issueAckDelay = 1))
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
        params.convertRatio,
        params.eruRatio
    )
    private val maxAluGroupRatio = aluGroupRatios.max
    private val aluGroupReserveWidth = math.max(1, log2Ceil(maxAluGroupRatio))
    private val rfReserveIdxWidth = math.max(1, log2Ceil(rfReserveDepth))
    private val rfReserved = RegInit(VecInit(Seq.fill(rfReserveDepth)(0.U(rfBankCount.W))))
    private val aluGroupReserved = RegInit(VecInit(Seq.fill(params.aluGroupCount)(0.U(aluGroupReserveWidth.W))))
    private val lsuReserveValid = RegInit(false.B)
    private val lsuReserveRemaining = RegInit(0.U(rfReserveIdxWidth.W))
    private val lsuWriteReserveOHByBank = RegInit(VecInit(Seq.fill(rfBankCount)(
        1.U(rfReserveDepth.W))))
    private val lsuWriteReserveOffsetByBank = RegInit(VecInit(Seq.fill(rfBankCount)(
        0.U(rfReserveIdxWidth.W))))
    private val lsuWriteHasFreeSlotByBank = RegInit(VecInit(Seq.fill(rfBankCount)(true.B)))
    private val lsuWriteBank = io.lsuWriteReq.bits.addr(log2Ceil(rfBankCount) - 1, 0)
    private val lsuWriteReserveOH = lsuWriteReserveOHByBank(lsuWriteBank)
    private val lsuWriteReserveOffset = lsuWriteReserveOffsetByBank(lsuWriteBank)
    private val lsuWriteHasFreeSlot = lsuWriteHasFreeSlotByBank(lsuWriteBank)
    private val lsuReserve = io.lsuWriteReq.valid && !lsuReserveValid
    private val lsuReservedSlotDue = lsuReserveValid && lsuReserveRemaining === 0.U
    private val lsuNewSlotDue = lsuReserve && lsuWriteReserveOH(0)
    io.lsuWriteGrant := io.lsuWriteReq.valid && (lsuReservedSlotDue || lsuNewSlotDue)

    when(lsuReserve) {
        assert(lsuWriteHasFreeSlot,
            "VecGroup scheduler has no RF slot for a pending LSU write")
    }
    when(lsuReserveValid) {
        assert(io.lsuWriteReq.valid,
            "VecGroup LSU write request disappeared before its reserved slot")
    }
    when(io.lsuWriteGrant) {
        assert(io.lsuWriteFire,
            "VecGroup LSU write did not fire in its reserved RF slot")
    }
    when(io.lsuWriteFire) {
        assert(io.lsuWriteGrant,
            "VecGroup LSU write fired outside its reserved RF slot")
    }

    when(lsuReserve && !lsuNewSlotDue) {
        lsuReserveValid := true.B
        lsuReserveRemaining := lsuWriteReserveOffset - 1.U
    }.elsewhen(lsuReserveValid && lsuReserveRemaining =/= 0.U) {
        lsuReserveRemaining := lsuReserveRemaining - 1.U
    }
    when(io.lsuWriteFire) {
        lsuReserveValid := false.B
    }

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
        threads(t).io.writeSchedule.valid := lsuReserve
        threads(t).io.writeSchedule.bits.threadId := io.lsuWriteReq.bits.threadId
        threads(t).io.writeSchedule.bits.variableId := io.lsuWriteReq.bits.variableId
        threads(t).io.writeSchedule.bits.remaining := lsuWriteReserveOffset
        threads(t).io.scalarIssueResp := io.scalarIssueResp
        threads(t).io.vectorScalarResp := io.vectorScalarResp
    }

    private def bankMask(bank: UInt): UInt = UIntToOH(bank, rfBankCount)
    private def src2NeedsRfRead(req: VecGroupIssueReq): Bool =
        req.src2Valid && !(req.src1Valid && req.src1Addr === req.src2Addr)

    private def issueHasRfConflict(req: VecGroupIssueReq): Bool = {
        val issueDelayExt = req.issueDelay.pad(rfReserveIdxWidth)
        val src1Offset = issueDelayExt + 1.U(rfReserveIdxWidth.W)
        val src2Offset = issueDelayExt + 2.U(rfReserveIdxWidth.W)
        val src1Conflict = req.src1Valid && rfReserved(src1Offset)(req.src1Bank)
        val src2Conflict = src2NeedsRfRead(req) && rfReserved(src2Offset)(req.src2Bank)
        val writeOffset =
            (req.fixedLatency + subCoreRfReadLatency.U + req.issueDelay)(rfReserveIdxWidth - 1, 0)
        val writeConflict =
            req.writesVec && !req.variableLatency && rfReserved(writeOffset)(req.writeBank)
        src1Conflict || src2Conflict || writeConflict
    }

    private def issueHasAluConflict(req: VecGroupIssueReq): Bool = {
        val fixedAlu =
            !req.variableLatency && req.fixedLatency =/= 0.U &&
            req.aluGroup =/= VecGroupAluGroup.none && req.aluGroup < params.aluGroupCount.U
        val groupReserved = MuxLookup(req.aluGroup, 0.U)(
            Seq.tabulate(params.aluGroupCount)(g => g.U -> aluGroupReserved(g))
        )
        fixedAlu && groupReserved =/= 0.U
    }

    private def issueHasLsuWriteConflict(req: VecGroupIssueReq): Bool = {
        val issueDelayExt = req.issueDelay.pad(rfReserveIdxWidth)
        val src1Offset = issueDelayExt + 1.U(rfReserveIdxWidth.W)
        val src2Offset = issueDelayExt + 2.U(rfReserveIdxWidth.W)
        val src1Conflict =
            req.src1Valid && req.src1Bank === lsuWriteBank &&
                lsuWriteReserveOH(src1Offset)
        val src2Conflict =
            src2NeedsRfRead(req) && req.src2Bank === lsuWriteBank &&
                lsuWriteReserveOH(src2Offset)
        val writeOffset =
            (req.fixedLatency + subCoreRfReadLatency.U + req.issueDelay)(rfReserveIdxWidth - 1, 0)
        val fixedWriteConflict =
            req.writesVec && !req.variableLatency && req.writeBank === lsuWriteBank &&
                lsuWriteReserveOH(writeOffset)
        lsuReserve && (src1Conflict || src2Conflict || fixedWriteConflict)
    }

    private val issueArb = Module(new RRArbiter(new VecGroupIssueReq(params), params.maxThreadCount, initLastGrant = true))
    private val scalarIssueArb = Module(new RRArbiter(new VecGroupScalarIssueReq(params), params.maxThreadCount, initLastGrant = true))
    private val respArb = Module(new Arbiter(new VecVForkTaskResp(params), params.maxThreadCount))
    // Dispatch commits at the group boundary. The selected thread retires its
    // request from this registered acknowledgment on the following cycle.
    private val issueAckOH = RegInit(0.U(params.maxThreadCount.W))
    private val issueRfConflict = Wire(Vec(params.maxThreadCount, Bool()))
    private val issueLsuWriteConflict = Wire(Vec(params.maxThreadCount, Bool()))
    private val issueAluConflict = Wire(Vec(params.maxThreadCount, Bool()))
    for (t <- 0 until params.maxThreadCount) {
        issueRfConflict(t) := issueHasRfConflict(threads(t).io.issueReq.bits)
        issueLsuWriteConflict(t) :=
            issueHasLsuWriteConflict(threads(t).io.issueReq.bits)
        issueAluConflict(t) := issueHasAluConflict(threads(t).io.issueReq.bits)
        val structuralReady =
            !issueRfConflict(t) && !issueLsuWriteConflict(t) && !issueAluConflict(t)
        issueArb.io.in(t).valid :=
            threads(t).io.issueReq.valid && structuralReady && !issueAckOH(t)
        issueArb.io.in(t).bits := threads(t).io.issueReq.bits
        threads(t).io.issueReq.ready := issueAckOH(t)
        when(issueAckOH(t)) {
            assert(threads(t).io.issueReq.valid,
                "VecGroup issue acknowledgment lost its pending thread request")
        }
        scalarIssueArb.io.in(t) <> threads(t).io.scalarIssueReq
        respArb.io.in(t) <> threads(t).io.taskResp
    }
    io.issueReq <> issueArb.io.out
    issueAckOH := Mux(io.issueReq.fire,
        UIntToOH(io.issueReq.bits.threadId, params.maxThreadCount), 0.U)
    assert(PopCount(issueAckOH) <= 1.U)
    when(io.issueReq.fire) {
        assert(!issueAckOH(io.issueReq.bits.threadId),
            "VecGroup issued a thread request twice before acknowledgment")
    }
    io.scalarIssueReq <> scalarIssueArb.io.out
    io.taskResp <> respArb.io.out

    private def anyThreadStatus(select: VecThreadScheduleStatus => Bool): Bool =
        VecInit(threads.map(thread => select(thread.io.scheduleStatus))).asUInt.orR

    io.scheduleStatus.active := anyThreadStatus(_.active)
    io.scheduleStatus.issueCandidate := anyThreadStatus(_.issueCandidate)
    io.scheduleStatus.fetchWait := anyThreadStatus(_.fetchWait)
    io.scheduleStatus.sourceDependency := anyThreadStatus(_.sourceDependency)
    io.scheduleStatus.destinationQueue := anyThreadStatus(_.destinationQueue)
    io.scheduleStatus.variableId := anyThreadStatus(_.variableId)
    io.scheduleStatus.rfConflict := VecInit((0 until params.maxThreadCount).map { t =>
        threads(t).io.issueReq.valid && issueRfConflict(t)
    }).asUInt.orR
    io.scheduleStatus.lsuWriteConflict := VecInit((0 until params.maxThreadCount).map { t =>
        threads(t).io.issueReq.valid && issueLsuWriteConflict(t)
    }).asUInt.orR
    private val aluConflictByGroup = VecInit.tabulate(params.aluGroupCount) { group =>
        VecInit((0 until params.maxThreadCount).map { t =>
            threads(t).io.issueReq.valid && issueAluConflict(t) &&
                threads(t).io.issueReq.bits.aluGroup === group.U
        }).asUInt.orR
    }
    io.scheduleStatus.aluConflictMask := aluConflictByGroup.asUInt
    io.scheduleStatus.aluConflict := aluConflictByGroup.asUInt.orR
    io.scheduleStatus.scalar := anyThreadStatus(_.scalar)
    io.scheduleStatus.drain := anyThreadStatus(_.drain)

    private val shiftedRfReserved = Wire(Vec(rfReserveDepth, UInt(rfBankCount.W)))
    for (i <- 0 until rfReserveDepth - 1) {
        shiftedRfReserved(i) := rfReserved(i + 1)
    }
    shiftedRfReserved(rfReserveDepth - 1) := 0.U

    private val rfReserveAdd = Wire(Vec(rfReserveDepth, UInt(rfBankCount.W)))
    private val lsuRfReserveAdd = Wire(Vec(rfReserveDepth, UInt(rfBankCount.W)))
    for (i <- 0 until rfReserveDepth) {
        rfReserveAdd(i) := 0.U
        lsuRfReserveAdd(i) := Mux(
            lsuReserve && !lsuNewSlotDue && lsuWriteReserveOffset === (i + 1).U,
            bankMask(lsuWriteBank), 0.U)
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
    private val nextRfReserved = Wire(Vec(rfReserveDepth, UInt(rfBankCount.W)))
    for (i <- 0 until rfReserveDepth) {
        nextRfReserved(i) := shiftedRfReserved(i) | rfReserveAdd(i) | lsuRfReserveAdd(i)
        rfReserved(i) := nextRfReserved(i)
    }
    for (bank <- 0 until rfBankCount) {
        val nextFreeSlots = VecInit((0 until rfReserveDepth).map { cycle =>
            !nextRfReserved(cycle)(bank)
        }).asUInt
        lsuWriteReserveOHByBank(bank) := PriorityEncoderOH(nextFreeSlots)
        lsuWriteReserveOffsetByBank(bank) := PriorityEncoder(nextFreeSlots)
        lsuWriteHasFreeSlotByBank(bank) := nextFreeSlots.orR
    }
    for (g <- 0 until params.aluGroupCount) {
        aluGroupReserved(g) := nextAluGroupReserved(g)
    }
}
