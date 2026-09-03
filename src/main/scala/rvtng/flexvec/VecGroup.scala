package rvtng.flexvec

import chisel3._
import chisel3.experimental.hierarchy.{Definition, Instance, instantiable, public}
import chisel3.util._
import rvtng.uram.{SparseMemReq, SparseMemResp}
import xs.utils.mbist.{Mbist, MbistBus, MbistPipeline}
import xs.utils.sram.{SramCtrlBundle, SramHelper}

class VecGroupSchedulePerf extends Bundle {
    val issue = Bool()
    val idle = Bool()
    val fetchWait = Bool()
    val sourceDependency = Bool()
    val destinationQueue = Bool()
    val variableId = Bool()
    val rfWait = Bool()
    val aluConflict = Bool()
    val lsuCredit = Bool()
    val lsuData = Bool()
    val shuffleData = Bool()
    val scalar = Bool()
    val writeback = Bool()
    val other = Bool()

    def namedEvents: Seq[(String, Bool)] = Seq(
        "Issue" -> issue,
        "Idle" -> idle,
        "FetchWait" -> fetchWait,
        "SourceDependency" -> sourceDependency,
        "DestinationQueue" -> destinationQueue,
        "VariableId" -> variableId,
        "RfWait" -> rfWait,
        "AluConflict" -> aluConflict,
        "LsuCredit" -> lsuCredit,
        "LsuData" -> lsuData,
        "ShuffleData" -> shuffleData,
        "Scalar" -> scalar,
        "Writeback" -> writeback,
        "Other" -> other
    )
}

class VecGroupAluConflictPerf extends Bundle {
    val muxMinMax = Bool()
    val fpAddSub = Bool()
    val multiply = Bool()
    val integer = Bool()
    val sfu = Bool()
    val convert = Bool()
    val eru = Bool()

    def namedEvents: Seq[(String, Bool)] = Seq(
        "AluConflictMuxMinMax" -> muxMinMax,
        "AluConflictFpAddSub" -> fpAddSub,
        "AluConflictMultiply" -> multiply,
        "AluConflictInteger" -> integer,
        "AluConflictSfu" -> sfu,
        "AluConflictConvert" -> convert,
        "AluConflictEru" -> eru
    )
}

private class VecGroupExtReadMeta(params: VecParams) extends Bundle {
    val req = new VecGroupIssueReq(params)
    val scalar = UInt(64.W)
    val scalarMask = UInt(params.laneWidth.W)
}

private class VecGroupExtScalarMeta(params: VecParams) extends Bundle {
    val scalar = UInt(64.W)
    val scalarMask = UInt(params.laneWidth.W)
}

private class VecGroupLsuWriteback(params: VecParams) extends Bundle {
    val info = new VecLSURfWriteInfo(params)
    val writes = Vec(params.maxVecSubCore, new SubRegfileWriteReq(params))
}

class VecGroup(params: VecParams, groupId: Int) extends Module {
    require(params.maxVecSubCore == 4, "VecGroup currently supports four VecSubCore modules")

    @public val io = IO(new Bundle {
        // val groupId = Input(UInt(math.max(1, log2Ceil(params.maxVecGroup)).W))
        val taskIn = Flipped(Decoupled(new VecVForkTaskReq(params)))
        val taskResp = Decoupled(new VecVForkTaskResp(params))

        val instReq = Vec(params.maxThreadCount, Decoupled(new VecInstFetchReq(params)))
        val instResp = Input(Vec(params.instQueueBank, new VecInstFetchResp(params)))

        val issueReq = Decoupled(new VecGroupIssueReq(params))
        val issueResp = Flipped(Valid(new VecGroupIssueResp(params)))

        val uramReq = Decoupled(new VecLSUUramReq(params))
        val uramResp = Flipped(Decoupled(new VecLSUUramResp(params)))
        val sparseReq = Decoupled(
          new SparseMemReq(params.sparseMemChannelParms))
        val sparseResp = Flipped(Decoupled(
          new SparseMemResp(params.sparseMemChannelParms)))

        val schedulePerf = Output(new VecGroupSchedulePerf)
        val aluConflictPerf = Output(new VecGroupAluConflictPerf)
    })

    private val ctrl = Module(new VecGroupCtrl(params))
    private val scaler = Module(new VecGroupScaler(params))
    private val lsu = Module(new VecLSU(params))
    private val shuffleParams = rvtng.vec.VecParams(laneWidth = params.laneWidth)
    private val shuffle = Module(new rvtng.network.Shuffle(UInt(32.W), shuffleParams, "FlexVecShuffle"))
    private val subCoreDef = Definition(new VecSubCore(params, groupId))
    private val subCores = Seq.tabulate(params.maxVecSubCore) { i =>
        val subCore = Instance(subCoreDef)
        subCore.suggestName(s"subCore_$i")
        subCore
    }
    private def connectInstanceMbist(child: MbistBus, parent: MbistBus): Unit = {
        child.array := parent.array
        child.all := parent.all
        child.req := parent.req
        parent.ack := child.ack
        child.writeen := parent.writeen
        child.be := parent.be
        child.addr := parent.addr
        child.indata := parent.indata
        child.readen := parent.readen
        child.addr_rd := parent.addr_rd
        parent.outdata := child.outdata
        child.broadcast := parent.broadcast
    }
    private val subCoreMbists = subCores.zipWithIndex.map { case (subCore, i) =>
        val mbist = Wire(new MbistBus(subCoreDef.mbistNode.bd.params))
        connectInstanceMbist(subCore.mbistIO, mbist)
        Mbist.addInstance(mbist, subCoreDef.mbistNode, this, s"subCore_$i")
        mbist
    }
    MbistPipeline.PlaceMbistPipeline(2, "Group", true)

    subCores.foreach{c =>
        val ramctl = Wire(new SramCtrlBundle)
        ramctl := DontCare
        c.ramctl := ramctl
        SramHelper.sramCtrlQueue.enqueue(ramctl)
    }

    private val ctrlIssueToSubCore = ctrl.io.issueReq.bits.unit === VecGroupIssueUnit.subCore
    private val ctrlIssueToLSU = ctrl.io.issueReq.bits.unit === VecGroupIssueUnit.lsu
    private val ctrlIssueToShuffle = ctrl.io.issueReq.bits.unit === VecGroupIssueUnit.shuffle
    private val ctrlIssueIsDirectLocalBroadcast =
        ctrlIssueToShuffle && VecRegularLoadDecode.isLocalUnmaskedBroadcast(ctrl.io.issueReq.bits.inst)
    private val sIdle :: sWaitLsuRf :: sWaitShuffleRf :: sWaitMuxScalar :: sWaitLsuMeta :: Nil =
        Enum(5)
    private val shuffleAmountWidth = math.max(1, log2Ceil(params.laneWidth))
    private val state = RegInit(sIdle)
    private val activeLsuReq = Reg(new VecGroupIssueReq(params))
    private val activeLsuScalar = Reg(UInt(64.W))
    private val activeLsuMask = Reg(UInt(params.laneWidth.W))
    private val activeShuffleReq = Reg(new VecGroupIssueReq(params))
    private val activeMuxReq = Reg(new VecGroupIssueReq(params))
    private val activeShuffleAmount = Reg(UInt(shuffleAmountWidth.W))
    private val activeShuffleAmountValid = RegInit(false.B)
    private val localBroadcastPipeDepth = FlexVecTiming.subCoreRfReadLatency
    require(localBroadcastPipeDepth >= 2)
    // Match the SubCore RF operand latency so local and regular Shuffle writes
    // use the same fixed-latency reservation contract.
    private val localBroadcastValid = RegInit(VecInit(Seq.fill(localBroadcastPipeDepth)(false.B)))
    private val localBroadcastWriteAddr = Reg(Vec(localBroadcastPipeDepth,
        UInt((params.log2MaxThreadCount + params.log2VecRegCount).W)))
    private val localBroadcastFromScalar = Reg(Vec(localBroadcastPipeDepth, Bool()))
    private val localBroadcastScalar = Reg(Vec(localBroadcastPipeDepth, UInt(32.W)))
    private val shuffleWriteAddrQ = Module(new Queue(
        UInt((params.log2MaxThreadCount + params.log2VecRegCount).W),
        params.vecShuffleLatency + 2,
        pipe = true,
        flow = false
    ))
    private val extReadMetaQ = Module(new Queue(
        new VecGroupExtReadMeta(params),
        8,
        pipe = true,
        flow = false
    ))
    private val extScalarMetaQ = Module(new Queue(
        new VecGroupExtScalarMeta(params),
        8,
        pipe = true,
        flow = false
    ))
    private val lsuRfReserved = RegInit(0.U(lsu.io.cmdCredit.getWidth.W))
    private val shuffleReserveWidth =
        log2Ceil(params.vecShuffleLatency + 3)
    private val shuffleReserved = RegInit(0.U(shuffleReserveWidth.W))

    // ctrl.io.groupId := io.groupId
    ctrl.io.groupId := groupId.U
    ctrl.io.taskIn <> io.taskIn
    io.taskResp <> ctrl.io.taskResp
    io.instReq <> ctrl.io.instReq
    ctrl.io.instResp := io.instResp

    private def isLsuSparse(req: VecGroupIssueReq): Bool =
        req.subOp === VecGroupSubOp.lsuSparseIndexed || req.subOp === VecGroupSubOp.lsuSparseDyn

    private def lsuOp(req: VecGroupIssueReq): VecLSUOp.Type = {
        val op = Wire(VecLSUOp())
        op := VecLSUOp.uramLoad
        when(req.subOp === VecGroupSubOp.lsuRegularLoad) {
            when(VecRegularLoadDecode.isToScalar(req.inst)) {
                when(VecRegularLoadDecode.fromSparse(req.inst)) {
                    op := VecLSUOp.sparseScalarLoad
                }.otherwise {
                    op := VecLSUOp.uramScalarLoad
                }
            }.elsewhen(VecRegularLoadDecode.isBroadcast(req.inst)) {
                when(VecRegularLoadDecode.fromUram(req.inst)) {
                    op := VecLSUOp.uramBroadcast
                }.elsewhen(VecRegularLoadDecode.fromSparse(req.inst)) {
                    op := VecLSUOp.sparseBroadcast
                }.elsewhen(req.unit === VecGroupIssueUnit.lsu) {
                    assert(false.B, "local broadcast must be routed through Shuffle")
                }
            }.elsewhen(VecRegularLoadDecode.fromSparse(req.inst)) {
                op := VecLSUOp.sparseLinearLoad
            }.otherwise {
                op := VecLSUOp.uramLoad
            }
        }.elsewhen(req.subOp === VecGroupSubOp.lsuRegularStore) {
            when(VecRegularStoreDecode.toSparse(req.inst)) {
                op := Mux(VecRegularStoreDecode.fromScalar(req.inst),
                    VecLSUOp.sparseScalarStore, VecLSUOp.sparseLinearStore)
            }.otherwise {
                op := Mux(VecRegularStoreDecode.fromScalar(req.inst),
                    VecLSUOp.uramScalarStore, VecLSUOp.uramStore)
            }
        }.elsewhen(req.subOp === VecGroupSubOp.lsuSparseIndexed) {
            op := VecLSUOp.sparseLoad
            when(req.inst.op6 === "b010100".U) {
                op := VecLSUOp.sparseIntAdd
            }.elsewhen(req.inst.op6 === "b010101".U) {
                op := VecLSUOp.sparseIntAnd
            }.elsewhen(req.inst.op6 === "b010110".U) {
                op := VecLSUOp.sparseIntOr
            }.elsewhen(req.inst.op6 === "b010111".U) {
                op := VecLSUOp.sparseIntXor
            }.elsewhen(!req.writesVec) {
                op := VecLSUOp.sparseStore
            }
        }.elsewhen(req.subOp === VecGroupSubOp.lsuSparseDyn) {
            op := VecLSUOp.sparseLoad
            when(req.inst.op6 === "b011000".U && req.inst.raw(11, 10) === 2.U) {
                op := VecLSUOp.sparseIntAdd
            }.elsewhen(req.inst.op6 === "b011000".U && req.inst.raw(11, 10) === 3.U) {
                op := VecLSUOp.sparseIntAnd
            }.elsewhen(req.inst.op6 === "b011001".U && req.inst.raw(11, 10) === 0.U) {
                op := VecLSUOp.sparseIntOr
            }.elsewhen(req.inst.op6 === "b011001".U && req.inst.raw(11, 10) === 1.U) {
                op := VecLSUOp.sparseIntXor
            }.elsewhen(!req.writesVec) {
                op := VecLSUOp.sparseStore
            }
        }
        op
    }

    private def lsuMask(req: VecGroupIssueReq, scalarMask: UInt): UInt = {
        val mask = Wire(UInt(params.laneWidth.W))
        val fullMask = Fill(params.laneWidth, true.B)
        val instMask = req.inst.data(params.laneWidth - 1, 0)
        mask := instMask
        when(isLsuSparse(req)) {
            mask := Mux(
                VecSparseDecode.isUnmaskedAtomic(req.inst), fullMask, scalarMask)
        }.elsewhen(req.subOp === VecGroupSubOp.lsuRegularLoad) {
            mask := Mux(VecRegularLoadDecode.isMasked(req.inst), scalarMask, fullMask)
        }.elsewhen(req.subOp === VecGroupSubOp.lsuRegularStore) {
            mask := Mux(VecRegularStoreDecode.isMasked(req.inst), scalarMask, fullMask)
        }
        mask
    }
    private def lsuNeedsRfData(req: VecGroupIssueReq): Bool =
        req.unit === VecGroupIssueUnit.lsu && (req.src1Valid || req.src2Valid)
    private def lsuNeedsScalarValue(req: VecGroupIssueReq): Bool =
        req.subOp === VecGroupSubOp.lsuSparseDyn ||
            (req.subOp === VecGroupSubOp.lsuRegularStore &&
                VecRegularStoreDecode.fromScalar(req.inst))
    private def lsuNeedsScalarMask(req: VecGroupIssueReq): Bool =
        (isLsuSparse(req) && !VecSparseDecode.isUnmaskedAtomic(req.inst)) ||
            (req.subOp === VecGroupSubOp.lsuRegularLoad &&
                VecRegularLoadDecode.isMasked(req.inst)) ||
            (req.subOp === VecGroupSubOp.lsuRegularStore &&
                VecRegularStoreDecode.isMasked(req.inst))
    private def lsuScalarValueAddr(req: VecGroupIssueReq): UInt =
        Mux(req.subOp === VecGroupSubOp.lsuRegularStore,
            req.inst.vrs1(2, 0), req.inst.s1)

    private val selectedLsuReq = Wire(new VecGroupIssueReq(params))
    selectedLsuReq := Mux(state === sWaitLsuRf || state === sWaitLsuMeta,
        activeLsuReq, ctrl.io.issueReq.bits)
    private val lsuMetaResp = state === sWaitLsuMeta && scaler.io.readResp.valid
    private val selectedLsuScalar = Mux(
        lsuMetaResp && lsuNeedsScalarValue(activeLsuReq),
        scaler.io.readResp.bits.data,
        activeLsuScalar
    )
    private val selectedLsuMask = Mux(
        lsuMetaResp && lsuNeedsScalarMask(activeLsuReq),
        Mux(lsuNeedsScalarValue(activeLsuReq),
            scaler.io.readResp.bits.secondData,
            scaler.io.readResp.bits.data),
        activeLsuMask
    )
    private val extReadReq = extReadMetaQ.io.deq.bits.req
    private val extReadNeedsScalarValue = Mux(
        extReadReq.unit === VecGroupIssueUnit.lsu,
        lsuNeedsScalarValue(extReadReq),
        VecRegularLoadDecode.isLocalMaskedBroadcast(extReadReq.inst) &&
            VecRegularLoadDecode.fromScalar(extReadReq.inst)
    )
    private val extReadNeedsScalarMask = Mux(
        extReadReq.unit === VecGroupIssueUnit.lsu,
        lsuNeedsScalarMask(extReadReq),
        VecRegularLoadDecode.isLocalMaskedBroadcast(extReadReq.inst)
    )
    private val extReadNeedsScalarMetadata = extReadMetaQ.io.deq.valid &&
        (extReadNeedsScalarValue || extReadNeedsScalarMask)
    private val extReadScalar = Mux(
        extReadNeedsScalarMetadata,
        extScalarMetaQ.io.deq.bits.scalar,
        extReadMetaQ.io.deq.bits.scalar)
    private val extReadScalarMask = Mux(
        extReadNeedsScalarMetadata,
        extScalarMetaQ.io.deq.bits.scalarMask,
        extReadMetaQ.io.deq.bits.scalarMask)
    private def makeLsuInput(
        req: VecGroupIssueReq,
        scalar: UInt,
        scalarMask: UInt
    ): VecLSUInput = {
        val input = Wire(new VecLSUInput(params))
        input.cmd.threadId := req.threadId
        input.cmd.variableId := req.variableId
        input.cmd.op := lsuOp(req)
        input.cmd.rfWriteAddr := req.writeAddr
        input.cmd.scalarWriteAddr := req.inst.raw(25, 23)
        input.cmd.base := Mux(req.subOp === VecGroupSubOp.lsuSparseDyn,
            scalar, req.inst.data)
        input.cmd.scalar := Mux(
            (req.subOp === VecGroupSubOp.lsuRegularLoad &&
                VecRegularLoadDecode.fromScalar(req.inst)) ||
                (req.subOp === VecGroupSubOp.lsuRegularStore &&
                    VecRegularStoreDecode.fromScalar(req.inst)),
            scalar,
            req.inst.data)
        input.cmd.uramChannelStride := req.uramChannelStride
        input.cmd.mask := lsuMask(req, scalarMask)
        input.cmd.uramRange := req.uramRange
        input.rfData := 0.U.asTypeOf(input.rfData)
        input
    }

    private val lsuInput = makeLsuInput(
        selectedLsuReq, selectedLsuScalar, selectedLsuMask)
    private val extLsuInput = makeLsuInput(
        extReadReq, extReadScalar, extReadScalarMask)

    private val lsuCanAccept = lsu.io.cmdCredit =/= 0.U
    private val lsuHasUnreservedCredit = lsu.io.cmdCredit > lsuRfReserved
    private val lsuWritebackQ = Module(new Queue(
        new VecGroupLsuWriteback(params), 1, pipe = true, flow = false))
    private val lsuRfWriteValids = VecInit(lsu.io.rfWriteReq.map(_.valid))
    private val lsuRfWriteValidAny = lsuRfWriteValids.asUInt.orR
    private val lsuRfWriteValidAll = lsuRfWriteValids.asUInt.andR
    private val lsuWritebackSourceValid = lsu.io.rfWriteInfo.valid && lsuRfWriteValidAll
    lsuWritebackQ.io.enq.valid := lsuWritebackSourceValid
    lsuWritebackQ.io.enq.bits.info := lsu.io.rfWriteInfo.bits
    for (i <- 0 until params.maxVecSubCore) {
        lsuWritebackQ.io.enq.bits.writes(i) := lsu.io.rfWriteReq(i).bits
        lsu.io.rfWriteReq(i).ready := lsuWritebackQ.io.enq.ready && lsuWritebackSourceValid
    }
    ctrl.io.lsuWriteReq.valid := lsuWritebackQ.io.deq.valid
    ctrl.io.lsuWriteReq.bits := lsuWritebackQ.io.deq.bits.info
    private val ctrlLsuNeedsRf = ctrlIssueToLSU && lsuNeedsRfData(ctrl.io.issueReq.bits)
    private val ctrlLsuNeedsScalarValue = ctrlIssueToLSU && lsuNeedsScalarValue(ctrl.io.issueReq.bits)
    private val ctrlLsuNeedsScalarMask = ctrlIssueToLSU && lsuNeedsScalarMask(ctrl.io.issueReq.bits)
    private val ctrlLsuNeedsMetadata = ctrlLsuNeedsScalarValue || ctrlLsuNeedsScalarMask
    private val ctrlShuffleNeedsScalarValue = ctrlIssueToShuffle &&
        VecRegularLoadDecode.isLocalMaskedBroadcast(ctrl.io.issueReq.bits.inst) &&
        VecRegularLoadDecode.fromScalar(ctrl.io.issueReq.bits.inst)
    private val ctrlShuffleNeedsScalarMask = ctrlIssueToShuffle &&
        VecRegularLoadDecode.isLocalMaskedBroadcast(ctrl.io.issueReq.bits.inst)
    private val ctrlShuffleNeedsMetadata =
        ctrlShuffleNeedsScalarValue || ctrlShuffleNeedsScalarMask
    private val ctrlLsuDirect = ctrlIssueToLSU && !ctrlLsuNeedsRf && !ctrlLsuNeedsMetadata
    private val extReadAllValid = VecInit(subCores.map(_.io.extReadResp.valid)).asUInt.andR
    private val extReadResponse = extReadAllValid && extReadMetaQ.io.deq.valid
    private val extReadResponseIsLsu =
        extReadResponse && extReadMetaQ.io.deq.bits.req.unit === VecGroupIssueUnit.lsu
    private val extReadResponseIsShuffle =
        extReadResponse && extReadMetaQ.io.deq.bits.req.unit === VecGroupIssueUnit.shuffle

    for (subCore <- 0 until params.maxVecSubCore) {
        extLsuInput.rfData(subCore).vrs1Data :=
            subCores(subCore).io.extReadResp.bits.vrs1Data
        extLsuInput.rfData(subCore).vrs2Data :=
            subCores(subCore).io.extReadResp.bits.vrs2Data
    }

    when(state === sWaitLsuRf) {
        for (i <- 0 until params.maxVecSubCore) {
            lsuInput.rfData(i).vrs1Data := subCores(i).io.extReadResp.bits.vrs1Data
            lsuInput.rfData(i).vrs2Data := subCores(i).io.extReadResp.bits.vrs2Data
        }
    }

    private val subCoreReadyAll = VecInit(subCores.map(_.io.issueReq.ready)).asUInt.andR
    private val shuffleOccupied = shuffleWriteAddrQ.io.count +& shuffleReserved
    private val shuffleSlotAvailable =
        shuffleOccupied < (params.vecShuffleLatency + 2).U
    private val ctrlIssueNeedsScalarMask =
        ctrlIssueToSubCore && ctrl.io.issueReq.bits.subOp(5, 3) === VecGroupSubOp.muxBase(5, 3)
    private val issueMuxScalar =
        state === sWaitMuxScalar && scaler.io.readResp.valid && subCoreReadyAll
    private val issueSubCore =
        state === sIdle && ctrl.io.issueReq.valid &&
            ctrlIssueToSubCore && !ctrlIssueNeedsScalarMask && subCoreReadyAll
    private val issueLsuRfRead =
        state === sIdle && ctrl.io.issueReq.valid && ctrlLsuNeedsRf &&
            lsuHasUnreservedCredit && subCoreReadyAll && extReadMetaQ.io.enq.ready
    private val issueLsuRfAfterMeta =
        lsuMetaResp && lsuNeedsRfData(activeLsuReq) && subCoreReadyAll
    private val issueLsuDirectAfterMeta =
        lsuMetaResp && !lsuNeedsRfData(activeLsuReq) && lsuCanAccept
    private val issueShuffleRfRead =
        state === sIdle && ctrl.io.issueReq.valid && ctrlIssueToShuffle &&
            !ctrlIssueIsDirectLocalBroadcast && subCoreReadyAll && shuffleSlotAvailable &&
            Mux(ctrl.io.issueReq.bits.subOp(0),
                !extReadMetaQ.io.deq.valid, extReadMetaQ.io.enq.ready)
    private val issueShuffleDyn = ctrl.io.issueReq.bits.subOp(0)
    private val issuePipelinedShuffleRfRead = issueShuffleRfRead && !issueShuffleDyn
    for (i <- 0 until params.maxVecSubCore) {
        val coreIssueBits = Wire(new VecGroupIssueReq(params))
        coreIssueBits := Mux(
            state === sWaitMuxScalar,
            activeMuxReq,
            Mux(state === sWaitLsuMeta || state === sWaitLsuRf,
                activeLsuReq, ctrl.io.issueReq.bits)
        )
        when(issueMuxScalar) {
            coreIssueBits.scalarMask :=
                scaler.io.readResp.bits.data((i + 1) * params.subRegLaneWidth - 1,
                    i * params.subRegLaneWidth)
        }
        subCores(i).io.issueReq.valid :=
            issueSubCore || issueMuxScalar || issueLsuRfRead || issueLsuRfAfterMeta || issueShuffleRfRead
        subCores(i).io.issueReq.bits := coreIssueBits
        subCores(i).io.lsuWrite.valid :=
            lsuWritebackQ.io.deq.valid && ctrl.io.lsuWriteGrant
        subCores(i).io.lsuWrite.bits := lsuWritebackQ.io.deq.bits.writes(i)
    }
    private val lsuRfWriteReadyAll = VecInit(subCores.map(_.io.lsuWrite.ready)).asUInt.andR
    lsuWritebackQ.io.deq.ready := ctrl.io.lsuWriteGrant && lsuRfWriteReadyAll
    private val lsuRfWriteFire = lsuWritebackQ.io.deq.fire
    ctrl.io.lsuWriteFire := lsuRfWriteFire
    when(lsuRfWriteValidAny) {
        assert(lsu.io.rfWriteInfo.valid,
            "VecGroup LSU RF write is missing scheduling metadata")
        assert(lsuRfWriteValidAll,
            "VecGroup LSU RF write must become valid on all SubCores together")
    }

    extReadMetaQ.io.enq.valid := issueLsuRfRead || issuePipelinedShuffleRfRead
    extReadMetaQ.io.enq.bits.req := ctrl.io.issueReq.bits
    extReadMetaQ.io.enq.bits.scalar := selectedLsuScalar
    extReadMetaQ.io.enq.bits.scalarMask := selectedLsuMask
    extReadMetaQ.io.deq.ready := extReadAllValid

    when(extReadAllValid) {
        assert(extReadMetaQ.io.deq.valid || state === sWaitLsuRf || state === sWaitShuffleRf,
            "VecGroup external RF response has no ordered route metadata")
    }
    when(extReadResponse) {
        assert(state =/= sWaitLsuRf && state =/= sWaitShuffleRf,
            "VecGroup pipelined and legacy external RF reads overlapped")
    }

    private val issueToExternal =
        state === sIdle && ctrl.io.issueReq.valid &&
            !ctrlIssueToSubCore && !ctrlIssueToLSU && !ctrlIssueToShuffle
    io.issueReq.bits := 0.U.asTypeOf(new VecGroupIssueReq(params))
    io.issueReq.valid := issueToExternal
    when(issueToExternal) {
        io.issueReq.bits := ctrl.io.issueReq.bits
    }

    lsu.io.cmd.valid :=
        (state === sIdle && ctrl.io.issueReq.valid && ctrlLsuDirect &&
            lsuHasUnreservedCredit && !extReadResponseIsLsu) ||
        (state === sWaitLsuRf && extReadAllValid) ||
        issueLsuDirectAfterMeta || extReadResponseIsLsu
    lsu.io.cmd.bits := Mux(extReadResponseIsLsu, extLsuInput, lsuInput)

    when(issueLsuRfRead =/= extReadResponseIsLsu) {
        lsuRfReserved := Mux(issueLsuRfRead,
            lsuRfReserved + 1.U, lsuRfReserved - 1.U)
    }
    when(extReadResponseIsLsu) {
        assert(lsuRfReserved =/= 0.U && lsuCanAccept,
            "VecGroup pipelined LSU response lost its reserved command credit")
    }

    ctrl.io.issueReq.ready := Mux(state === sIdle,
        Mux(ctrlIssueToSubCore,
            subCoreReadyAll,
            Mux(ctrlIssueToLSU,
                Mux(ctrlLsuNeedsRf,
                    lsuHasUnreservedCredit && subCoreReadyAll &&
                        extReadMetaQ.io.enq.ready,
                    lsuHasUnreservedCredit &&
                        (!ctrlLsuNeedsMetadata || !extReadMetaQ.io.deq.valid) &&
                        !extReadResponseIsLsu),
                Mux(ctrlIssueToShuffle,
                    shuffleSlotAvailable &&
                        (ctrlIssueIsDirectLocalBroadcast ||
                            (subCoreReadyAll &&
                                Mux(issueShuffleDyn,
                                    !extReadMetaQ.io.deq.valid,
                                    extReadMetaQ.io.enq.ready))),
                    io.issueReq.ready)
            )
        ),
        false.B
    )

    io.schedulePerf := 0.U.asTypeOf(io.schedulePerf)
    when(ctrl.io.issueReq.fire) {
        io.schedulePerf.issue := true.B
    }.elsewhen(!ctrl.io.scheduleStatus.active) {
        io.schedulePerf.idle := true.B
    }.elsewhen(state === sWaitLsuRf) {
        io.schedulePerf.lsuData := true.B
    }.elsewhen(state === sWaitShuffleRf) {
        io.schedulePerf.shuffleData := true.B
    }.elsewhen(state === sWaitMuxScalar || state === sWaitLsuMeta) {
        io.schedulePerf.scalar := true.B
    }.elsewhen(ctrl.io.issueReq.valid) {
        when(ctrlIssueToLSU && !lsuHasUnreservedCredit) {
            io.schedulePerf.lsuCredit := true.B
        }.elsewhen(ctrlIssueToShuffle && !ctrlIssueIsDirectLocalBroadcast &&
            !shuffleSlotAvailable) {
            io.schedulePerf.shuffleData := true.B
        }.elsewhen(!subCoreReadyAll) {
            io.schedulePerf.rfWait := true.B
        }.otherwise {
            io.schedulePerf.other := true.B
        }
    }.elsewhen(ctrl.io.scheduleStatus.issueCandidate &&
        ctrl.io.scheduleStatus.lsuWriteConflict) {
        io.schedulePerf.writeback := true.B
    }.elsewhen(ctrl.io.scheduleStatus.issueCandidate &&
        ctrl.io.scheduleStatus.rfConflict) {
        io.schedulePerf.rfWait := true.B
    }.elsewhen(ctrl.io.scheduleStatus.issueCandidate &&
        ctrl.io.scheduleStatus.aluConflict) {
        io.schedulePerf.aluConflict := true.B
    }.elsewhen(ctrl.io.scheduleStatus.sourceDependency) {
        io.schedulePerf.sourceDependency := true.B
    }.elsewhen(ctrl.io.scheduleStatus.destinationQueue) {
        io.schedulePerf.destinationQueue := true.B
    }.elsewhen(ctrl.io.scheduleStatus.variableId) {
        io.schedulePerf.variableId := true.B
    }.elsewhen(ctrl.io.scheduleStatus.fetchWait) {
        io.schedulePerf.fetchWait := true.B
    }.elsewhen(ctrl.io.scheduleStatus.scalar) {
        io.schedulePerf.scalar := true.B
    }.elsewhen(ctrl.io.scheduleStatus.drain) {
        io.schedulePerf.writeback := true.B
    }.otherwise {
        io.schedulePerf.other := true.B
    }
    assert(PopCount(io.schedulePerf.asUInt) === 1.U,
        "VecGroup schedule performance reasons must be one-hot")

    io.aluConflictPerf := 0.U.asTypeOf(io.aluConflictPerf)
    when(io.schedulePerf.aluConflict) {
        io.aluConflictPerf.muxMinMax :=
            ctrl.io.scheduleStatus.aluConflictMask(VecGroupAluGroup.muxMinMaxCompare)
        io.aluConflictPerf.fpAddSub :=
            ctrl.io.scheduleStatus.aluConflictMask(VecGroupAluGroup.fpAddSub)
        io.aluConflictPerf.multiply :=
            ctrl.io.scheduleStatus.aluConflictMask(VecGroupAluGroup.multiply)
        io.aluConflictPerf.integer :=
            ctrl.io.scheduleStatus.aluConflictMask(VecGroupAluGroup.integer)
        io.aluConflictPerf.sfu :=
            ctrl.io.scheduleStatus.aluConflictMask(VecGroupAluGroup.sfu)
        io.aluConflictPerf.convert :=
            ctrl.io.scheduleStatus.aluConflictMask(VecGroupAluGroup.convert)
        io.aluConflictPerf.eru :=
            ctrl.io.scheduleStatus.aluConflictMask(VecGroupAluGroup.eru)
        assert(io.aluConflictPerf.asUInt.orR,
            "VecGroup ALU conflict cycle has no blocked ALU group")
    }

    when(state === sIdle && ctrl.io.issueReq.fire && ctrlIssueNeedsScalarMask) {
        activeMuxReq := ctrl.io.issueReq.bits
        state := sWaitMuxScalar
    }.elsewhen(state === sIdle && ctrl.io.issueReq.fire &&
        ctrlLsuNeedsMetadata && !ctrlLsuNeedsRf) {
        activeLsuReq := ctrl.io.issueReq.bits
        state := sWaitLsuMeta
    }.elsewhen(state === sIdle && ctrl.io.issueReq.fire && ctrlIssueToShuffle &&
        !ctrlIssueIsDirectLocalBroadcast && issueShuffleDyn) {
        activeShuffleReq := ctrl.io.issueReq.bits
        activeShuffleAmount := ctrl.io.issueReq.bits.inst.data(shuffleAmountWidth - 1, 0)
        activeShuffleAmountValid := !issueShuffleDyn
        state := sWaitShuffleRf
    }.elsewhen(state === sWaitLsuRf && extReadAllValid) {
        assert(lsuCanAccept, "VecGroup reserved LSU credit but LSU cannot accept command")
        state := sIdle
    }.elsewhen(state === sWaitShuffleRf && extReadAllValid && activeShuffleAmountValid) {
        assert(shuffleWriteAddrQ.io.enq.ready, "VecGroup shuffle metadata queue is full")
        state := sIdle
    }.elsewhen(lsuMetaResp) {
        when(lsuNeedsScalarValue(activeLsuReq)) {
            activeLsuScalar := scaler.io.readResp.bits.data
        }
        when(lsuNeedsScalarMask(activeLsuReq)) {
            activeLsuMask := selectedLsuMask
        }
        when(lsuNeedsRfData(activeLsuReq)) {
            assert(subCoreReadyAll,
                "VecGroup lost reserved SubCore ingress while preparing LSU metadata")
            state := sWaitLsuRf
        }.otherwise {
            assert(lsuCanAccept, "VecGroup reserved LSU credit but LSU cannot accept command")
            state := sIdle
        }
    }.elsewhen(issueMuxScalar) {
        state := sIdle
    }
    when(scaler.io.readResp.valid) {
        when(state === sWaitMuxScalar ||
            (state === sWaitLsuMeta && lsuNeedsRfData(activeLsuReq))) {
            assert(subCoreReadyAll,
                "VecGroup scalar metadata response arrived after its reserved SubCore ingress was lost")
        }
        when(state === sWaitShuffleRf) {
            activeShuffleAmount := scaler.io.readResp.bits.data(shuffleAmountWidth - 1, 0)
            activeShuffleAmountValid := true.B
        }
    }

    private val localBroadcastIssue =
        ctrl.io.issueReq.fire && ctrlIssueIsDirectLocalBroadcast
    localBroadcastValid(0) := localBroadcastIssue
    when(localBroadcastIssue) {
        localBroadcastWriteAddr(0) := ctrl.io.issueReq.bits.writeAddr
        localBroadcastFromScalar(0) := VecRegularLoadDecode.fromScalar(ctrl.io.issueReq.bits.inst)
        localBroadcastScalar(0) := ctrl.io.issueReq.bits.inst.data(31, 0)
    }
    for (stage <- 1 until localBroadcastPipeDepth) {
        localBroadcastValid(stage) := localBroadcastValid(stage - 1)
        when(localBroadcastValid(stage - 1)) {
            localBroadcastWriteAddr(stage) := localBroadcastWriteAddr(stage - 1)
            localBroadcastFromScalar(stage) := localBroadcastFromScalar(stage - 1)
            localBroadcastScalar(stage) := (if (stage == 1) {
                Mux(localBroadcastFromScalar(stage - 1),
                    scaler.io.readResp.bits.data(31, 0), localBroadcastScalar(stage - 1))
            } else {
                localBroadcastScalar(stage - 1)
            })
        }
    }
    when(localBroadcastValid(0) && localBroadcastFromScalar(0)) {
        assert(scaler.io.readResp.valid,
            "VecGroup local scalar broadcast did not receive its scalar-RF response")
    }

    private val localBroadcastOutValid = localBroadcastValid.last
    private val localBroadcastOutWriteAddr = localBroadcastWriteAddr.last
    private val localBroadcastOutScalar = localBroadcastScalar.last
    private val regularShuffleInValid =
        (state === sWaitShuffleRf && extReadAllValid && activeShuffleAmountValid) ||
            extReadResponseIsShuffle
    private val selectedShuffleReq = Mux(
        extReadResponseIsShuffle, extReadMetaQ.io.deq.bits.req, activeShuffleReq)
    private val selectedShuffleAmount = Mux(
        extReadResponseIsShuffle,
        extReadMetaQ.io.deq.bits.req.inst.data(shuffleAmountWidth - 1, 0),
        activeShuffleAmount)
    private val selectedShuffleIsMaskedLocalBroadcast =
        regularShuffleInValid &&
            VecRegularLoadDecode.isLocalMaskedBroadcast(selectedShuffleReq.inst)
    private val selectedShuffleScalar = Mux(
        VecRegularLoadDecode.fromScalar(selectedShuffleReq.inst),
        extReadScalar(31, 0),
        selectedShuffleReq.inst.data(31, 0)
    )
    assert(!(localBroadcastOutValid && regularShuffleInValid),
        "VecGroup local broadcast collided with a regular Shuffle input")

    shuffle.io.inValid := localBroadcastOutValid || regularShuffleInValid
    shuffle.io.opcode := Mux(
        localBroadcastOutValid,
        4.U,
        Mux(selectedShuffleIsMaskedLocalBroadcast, 0.U, selectedShuffleReq.subOp(2, 0))
    )
    shuffle.io.amount := Mux(
        localBroadcastOutValid || selectedShuffleIsMaskedLocalBroadcast,
        0.U,
        selectedShuffleAmount
    )
    for (s <- 0 until params.maxVecSubCore) {
        for (l <- 0 until params.subRegLaneWidth) {
            val lane = s * params.subRegLaneWidth + l
            val rfData = subCores(s).io.extReadResp.bits.vrs1Data(l)
            val maskedBroadcastData = Mux(
                extReadScalarMask(lane), selectedShuffleScalar, rfData)
            shuffle.io.rs(lane) := Mux(
                selectedShuffleIsMaskedLocalBroadcast,
                maskedBroadcastData,
                if (lane == 0) {
                    Mux(localBroadcastOutValid, localBroadcastOutScalar, rfData)
                } else {
                    rfData
                }
            )
        }
    }

    shuffleWriteAddrQ.io.enq.valid := shuffle.io.inValid
    shuffleWriteAddrQ.io.enq.bits := Mux(localBroadcastOutValid,
        localBroadcastOutWriteAddr, selectedShuffleReq.writeAddr)
    shuffleWriteAddrQ.io.deq.ready := shuffle.io.outValid

    private val shuffleReservationIssue = ctrl.io.issueReq.fire && ctrlIssueToShuffle
    private val shuffleReservationConsume = shuffleWriteAddrQ.io.enq.fire
    when(shuffleReservationIssue =/= shuffleReservationConsume) {
        shuffleReserved := Mux(shuffleReservationIssue,
            shuffleReserved + 1.U, shuffleReserved - 1.U)
    }
    when(shuffleReservationConsume) {
        assert(shuffleReserved =/= 0.U,
            "VecGroup Shuffle metadata arrived without a reserved queue slot")
    }

    when(shuffle.io.inValid) {
        assert(shuffleWriteAddrQ.io.enq.ready, "VecGroup shuffle metadata queue is full")
    }
    when(shuffle.io.outValid) {
        assert(shuffleWriteAddrQ.io.deq.valid, "VecGroup shuffle output has no write metadata")
    }

    for (s <- 0 until params.maxVecSubCore) {
        subCores(s).io.shuffleWrite.valid := shuffle.io.outValid && shuffleWriteAddrQ.io.deq.valid
        subCores(s).io.shuffleWrite.bits.addr := shuffleWriteAddrQ.io.deq.bits
        for (l <- 0 until params.subRegLaneWidth) {
            subCores(s).io.shuffleWrite.bits.data(l) := shuffle.io.out(s * params.subRegLaneWidth + l)
        }
    }

    io.uramReq <> lsu.io.uramReq
    lsu.io.uramResp <> io.uramResp
    io.sparseReq <> lsu.io.sparseReq
    lsu.io.sparseResp <> io.sparseResp

    private val lsuIssueRespQ = Module(new Queue(new VecGroupIssueResp(params), 2, pipe = true, flow = true))
    private val extIssueRespQ = Module(new Queue(new VecGroupIssueResp(params), 2, pipe = true, flow = true))
    lsuIssueRespQ.io.enq.valid := lsu.io.issueResp.valid && lsu.io.issueResp.bits.isStore
    lsuIssueRespQ.io.enq.bits := lsu.io.issueResp.bits
    extIssueRespQ.io.enq.valid := io.issueResp.valid
    extIssueRespQ.io.enq.bits := io.issueResp.bits

    when(lsu.io.issueResp.valid && lsu.io.issueResp.bits.isStore) {
        assert(lsuIssueRespQ.io.enq.ready, "VecGroup LSU issue response queue is full")
    }
    when(io.issueResp.valid) {
        assert(extIssueRespQ.io.enq.ready, "VecGroup external issue response queue is full")
    }

    ctrl.io.issueResp.valid := lsuIssueRespQ.io.deq.valid || extIssueRespQ.io.deq.valid
    ctrl.io.issueResp.bits := Mux(lsuIssueRespQ.io.deq.valid, lsuIssueRespQ.io.deq.bits, extIssueRespQ.io.deq.bits)
    lsuIssueRespQ.io.deq.ready := lsuIssueRespQ.io.deq.valid
    extIssueRespQ.io.deq.ready := !lsuIssueRespQ.io.deq.valid && extIssueRespQ.io.deq.valid
    private val scalarWriteValids = VecInit(subCores.map(_.io.scalarWrite.valid))
    private val scalarWriteAnyValid = scalarWriteValids.asUInt.orR
    private val scalarWriteAllValid = scalarWriteValids.asUInt.andR
    lsu.io.scalarWriteReq.ready := !scalarWriteAnyValid
    private val lsuScalarWrite = lsu.io.scalarWriteReq.fire
    scaler.io.writeReq.valid := scalarWriteAllValid || lsuScalarWrite
    scaler.io.writeReq.bits := lsu.io.scalarWriteReq.bits
    when(scalarWriteAllValid) {
        scaler.io.writeReq.bits.threadId := subCores.head.io.scalarWrite.bits.threadId
        scaler.io.writeReq.bits.addr := subCores.head.io.scalarWrite.bits.addr
        scaler.io.writeReq.bits.data :=
            Cat(subCores.reverse.map(_.io.scalarWrite.bits.data(params.subRegLaneWidth - 1, 0)))
    }
    when(scalarWriteAnyValid) {
        assert(scalarWriteAllValid, "VecGroup scalar write must return from all SubCores together")
        for (s <- 1 until params.maxVecSubCore) {
            assert(subCores(s).io.scalarWrite.bits.threadId === subCores.head.io.scalarWrite.bits.threadId,
                "VecGroup scalar write thread mismatch")
            assert(subCores(s).io.scalarWrite.bits.addr === subCores.head.io.scalarWrite.bits.addr,
                "VecGroup scalar write address mismatch")
        }
    }
    ctrl.io.vectorScalarResp.valid := scalarWriteAllValid || lsuScalarWrite
    ctrl.io.vectorScalarResp.bits := Mux(scalarWriteAllValid,
        subCores.head.io.scalarWrite.bits.threadId, lsu.io.scalarWriteReq.bits.threadId)

    scaler.io.req <> ctrl.io.scalarIssueReq
    scaler.io.clear := ctrl.io.taskAlloc
    private val readScalarForMux = state === sIdle && ctrl.io.issueReq.fire && ctrlIssueNeedsScalarMask
    private val readScalarForLsuStart =
        state === sIdle && ctrl.io.issueReq.fire &&
            ctrlLsuNeedsMetadata && !ctrlLsuNeedsRf
    private val readScalarForPipelinedExt =
        (issueLsuRfRead && ctrlLsuNeedsMetadata) ||
            (issuePipelinedShuffleRfRead && ctrlShuffleNeedsMetadata)
    private val ctrlExtNeedsScalarValue =
        ctrlLsuNeedsScalarValue || ctrlShuffleNeedsScalarValue
    private val ctrlExtNeedsScalarMask =
        ctrlLsuNeedsScalarMask || ctrlShuffleNeedsScalarMask
    private val readScalarForLocalBroadcast =
        localBroadcastIssue && VecRegularLoadDecode.fromScalar(ctrl.io.issueReq.bits.inst)
    scaler.io.readReq.valid :=
        readScalarForMux || readScalarForLsuStart || readScalarForPipelinedExt ||
            readScalarForLocalBroadcast || (issueShuffleRfRead && issueShuffleDyn)
    scaler.io.readReq.bits.threadId := ctrl.io.issueReq.bits.threadId
    scaler.io.readReq.bits.addr := Mux(
        readScalarForLocalBroadcast,
        ctrl.io.issueReq.bits.inst.s1,
        Mux(
            readScalarForMux,
            ctrl.io.issueReq.bits.inst.s2,
            Mux(
                readScalarForLsuStart,
                Mux(ctrlLsuNeedsScalarValue,
                    lsuScalarValueAddr(ctrl.io.issueReq.bits),
                    ctrl.io.issueReq.bits.inst.s2),
                Mux(
                    readScalarForPipelinedExt,
                    Mux(ctrlExtNeedsScalarValue,
                        Mux(ctrlIssueToLSU,
                            lsuScalarValueAddr(ctrl.io.issueReq.bits),
                            ctrl.io.issueReq.bits.inst.s1),
                        ctrl.io.issueReq.bits.inst.s2),
                    ctrl.io.issueReq.bits.inst.s1
                )
            )
        )
    )
    scaler.io.readReq.bits.secondValid :=
        (readScalarForLsuStart && ctrlLsuNeedsScalarValue && ctrlLsuNeedsScalarMask) ||
            (readScalarForPipelinedExt &&
                ctrlExtNeedsScalarValue && ctrlExtNeedsScalarMask)
    scaler.io.readReq.bits.secondAddr := ctrl.io.issueReq.bits.inst.s2

    private val pipelinedExtMetaResp = RegNext(readScalarForPipelinedExt, false.B)
    private val pipelinedExtNeedsScalarValue = RegEnable(
        ctrlExtNeedsScalarValue, readScalarForPipelinedExt)
    extScalarMetaQ.io.enq.valid := pipelinedExtMetaResp
    extScalarMetaQ.io.enq.bits.scalar := scaler.io.readResp.bits.data
    extScalarMetaQ.io.enq.bits.scalarMask := Mux(
        pipelinedExtNeedsScalarValue,
        scaler.io.readResp.bits.secondData,
        scaler.io.readResp.bits.data)
    when(pipelinedExtMetaResp) {
        assert(scaler.io.readResp.valid,
            "VecGroup pipelined RF metadata read lost its scalar response")
        assert(extScalarMetaQ.io.enq.ready,
            "VecGroup pipelined scalar metadata queue overflowed")
    }

    extScalarMetaQ.io.deq.ready :=
        extReadResponse && extReadNeedsScalarMetadata
    when(extReadResponse && extReadNeedsScalarMetadata) {
        assert(extScalarMetaQ.io.deq.valid,
            "VecGroup RF response arrived before its scalar metadata")
    }
    ctrl.io.scalarIssueResp.valid := scaler.io.resp.valid
    ctrl.io.scalarIssueResp.bits := scaler.io.resp.bits
    scaler.io.resp.ready := true.B
}
