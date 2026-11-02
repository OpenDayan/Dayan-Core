package rvtng.flexvec

import chisel3._
import chisel3.experimental.hierarchy.{instantiable, public}
import chisel3.util._
import rvtng.utils.URAMRange

object VecGroupIssueUnit {
    val subCore = 0.U(2.W)
    val lsu = 1.U(2.W)
    val shuffle = 2.U(2.W)
}

class VecGroupIssueReq(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val inst = new VecInst
    val unit = UInt(2.W)
    val aluGroup = UInt(3.W)
    val aluOp = UInt(4.W)
    val rm = UInt(3.W)
    val imm = UInt(5.W)
    val scalarMask = UInt(params.subRegLaneWidth.W)
    val subOp = UInt(6.W)
    val src1Valid = Bool()
    val src1Addr = UInt((params.log2MaxThreadCount + params.log2VecRegCount).W)
    val src1Bank = UInt(2.W)
    val src2Valid = Bool()
    val src2Addr = UInt((params.log2MaxThreadCount + params.log2VecRegCount).W)
    val src2Bank = UInt(2.W)
    val writesVec = Bool()
    val writesScalar = Bool()
    val writeAddr = UInt((params.log2MaxThreadCount + params.log2VecRegCount).W)
    val writeBank = UInt(2.W)
    val fixedLatency = UInt(8.W)
    // Cycles between scheduler acceptance and the SubCore RF request. Scalar
    // metadata operands are read together in one cycle.
    val issueDelay = UInt(2.W)
    val variableLatency = Bool()
    val variableId = UInt(params.vecVariableIdWidth.W)
    val uramChannelStride = UInt(20.W)
    val uramRange = new URAMRange
}

class VecGroupIssueResp(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val variableId = UInt(params.vecVariableIdWidth.W)
    val isStore = Bool()
}

class VecGroupWriteSchedule(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val variableId = UInt(params.vecVariableIdWidth.W)
    val remaining = UInt(params.vecWriteTrackRemainingWidth.W)
}

class VecThreadScheduleStatus extends Bundle {
    val active = Bool()
    val issueCandidate = Bool()
    val fetchWait = Bool()
    val sourceDependency = Bool()
    val destinationQueue = Bool()
    val variableId = Bool()
    val scalar = Bool()
    val drain = Bool()
}

object VecGroupScalarOp {
    val rol = 0.U(4.W)
    val sll = 1.U(4.W)
    val sra = 2.U(4.W)
    val srl = 3.U(4.W)
    val add = 4.U(4.W)
    val sub = 5.U(4.W)
    val mul = 6.U(4.W)
    val getDim = 7.U(4.W)
    val getS = 8.U(4.W)
    val getV = 9.U(4.W)
    val bitwise = 10.U(4.W)
    val beq = 11.U(4.W)
    val bne = 12.U(4.W)
    val blt = 13.U(4.W)
    val bge = 14.U(4.W)
    val invalid = 15.U(4.W)
}

class VecGroupScalarIssueReq(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val pc = UInt((params.log2MaxInstCount + 1).W)
    val instCount = UInt((params.log2MaxInstCount + 1).W)
    val op = UInt(4.W)
    val dstAddr = UInt(3.W)
    val src1Addr = UInt(3.W)
    val src2Addr = UInt(3.W)
    val logicLut = UInt(4.W)
    val branchOffset = UInt(8.W)
    val coord = UInt(24.W)
    val iterValue = UInt(64.W)
    val writeImmediate = Bool()
    val immediate = UInt(64.W)
}

class VecGroupScalarIssueResp(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val branchTaken = Bool()
    val branchExit = Bool()
    val branchTarget = UInt((params.log2MaxInstCount + 1).W)
}

/*
* 单个 Thread Controller：
*   - 接收一个 VFork task。
*   - 按 vFork cmd 生成 task 内部 PC 序列。
*   - 用固定延迟表和动态延迟 CAM 跟踪两组向量写回队列的依赖。
*   - 向量发射请求由 VecGroupCtrl 统一仲裁到 LSU / Shuffle / SubCore。
*   - 标量发射请求独立仲裁到 Group 共享 Scalar ALU / Scalar RF。
*/
@instantiable
class VecGroupThreadController(params: VecParams, issueAckDelay: Int = 0) extends Module {
    FlexVecTiming.requireSchedulerCompatible(params)

    private val threadIdWidth = math.max(1, log2Ceil(params.maxThreadCount))
    private val pcWidth = params.log2MaxInstCount + 1
    private val fixedTrackDepth = params.vecFixedWriteTrackDepth
    private val fixedTrackIdxWidth = math.max(1, log2Ceil(fixedTrackDepth))
    private val fixedRemainingWidth = params.vecWriteTrackRemainingWidth
    private val variableTrackDepth = params.vecVariableWriteTrackDepth
    private val rfAddrWidth = params.log2MaxThreadCount + params.log2VecRegCount
    private val groupIdWidth = math.max(1, log2Ceil(params.maxVecGroup))
    private val globalThreadIdWidth = math.max(1, log2Ceil(params.totalThreadCount))
    private val subCoreRfReadLatency = FlexVecTiming.subCoreRfReadLatency
    require(issueAckDelay >= 0 && issueAckDelay < subCoreRfReadLatency)
    private val maxPendingStores = params.lsuOutstandingDepth
    private val pendingStoreCountWidth = log2Ceil(maxPendingStores + 1)

    @public val io = IO(new Bundle {
        val groupId = Input(UInt(groupIdWidth.W))
        val threadId = Input(UInt(threadIdWidth.W))
        val taskIn = Flipped(Decoupled(new VecVForkTaskReq(params)))
        val taskResp = Decoupled(new VecVForkTaskResp(params))

        val instReq = Decoupled(new VecInstFetchReq(params))
        val instResp = Input(Vec(params.instQueueBank, new VecInstFetchResp(params)))

        val issueReq = Decoupled(new VecGroupIssueReq(params))
        val issueResp = Flipped(Valid(new VecGroupIssueResp(params)))
        val writeSchedule = Flipped(Valid(new VecGroupWriteSchedule(params)))
        val scalarIssueReq = Decoupled(new VecGroupScalarIssueReq(params))
        val scalarIssueResp = Flipped(Valid(new VecGroupScalarIssueResp(params)))
        // Actual vector-compare writeback into the shared scalar register file.
        val vectorScalarResp = Flipped(Valid(UInt(threadIdWidth.W)))

        val scheduleStatus = Output(new VecThreadScheduleStatus)

        val busy = Output(Bool())
    })

    private val sIdle :: sFetch :: sFetchResp :: sDeps :: sIssue :: sScalerIssue :: sScalerResp :: sVectorScalarWait :: sResp :: Nil = Enum(9)
    private val pDyn :: pPro0 :: pPro1 :: pLoop :: pEpi1 :: pEpi0 :: pComplete :: Nil = Enum(7)

    private val state = RegInit(sIdle)
    private val phase = RegInit(pComplete)
    private val task = Reg(new VecVForkTaskReq(params))
    private val pc = RegInit(0.U(pcWidth.W))
    private val d0 = RegInit(0.U(24.W))
    private val d1 = RegInit(0.U(24.W))
    private val executedInsts = RegInit(0.U(64.W))
    private val instReg = Reg(new VecInst)
    private val decodedReg = Reg(new VecGroupDecodedInst)
    private val scalarIteratorKind = 0
    private val vectorIteratorKind = 1
    private val iteratorKindCount = 2
    private val iteratorCount = 4
    // Keep the enclosing scopes: task.sBase/vBase include only d2..d5,
    // row addresses also include d0, and current addresses also include d1.
    // Exiting a loop restores its enclosing address before the epilogue.
    private val iteratorRowAddress = Reg(Vec(iteratorKindCount,
        Vec(iteratorCount, UInt(64.W))))
    private val iteratorCurrentAddress = Reg(Vec(iteratorKindCount,
        Vec(iteratorCount, UInt(64.W))))
    private val regularLsuUsesIteratorReg = Reg(Bool())
    private val regularLsuIteratorAddressReg = Reg(UInt(64.W))
    private val issueReqReg = Reg(new VecGroupIssueReq(params))
    private val issueDestQueueReg = Reg(UInt(1.W))
    private val writeHead = RegInit(VecInit(Seq.fill(2)(0.U(4.W))))
    // Zero means ready; nonzero entries count down to a fixed RF writeback.
    private val fixedRemaining = RegInit(VecInit(Seq.fill(2)(
        VecInit(Seq.fill(fixedTrackDepth)(0.U(fixedRemainingWidth.W))))))
    // The CAM slot index is also the variable ID carried through the LSU.
    private val variableValid = RegInit(VecInit(Seq.fill(variableTrackDepth)(false.B)))
    private val variableQueue = Reg(Vec(variableTrackDepth, Bool()))
    private val variableOffset = Reg(Vec(variableTrackDepth, UInt(fixedTrackIdxWidth.W)))
    private val pendingStoreCount = RegInit(0.U(pendingStoreCountWidth.W))

    private val pro0End = task.cmd.pro0End.pad(pcWidth)
    private val pro1End = task.cmd.pro1End.pad(pcWidth)
    private val loopEnd = task.cmd.loopEnd.pad(pcWidth)
    private val epi1End = task.cmd.epi1End.pad(pcWidth)
    private val epi0End = task.cmd.epi0End.pad(pcWidth)

    private val rangeEnd = WireDefault(task.instCount)
    switch(phase) {
        is(pPro0) { rangeEnd := pro0End }
        is(pPro1) { rangeEnd := pro1End }
        is(pLoop) { rangeEnd := loopEnd }
        is(pEpi1) { rangeEnd := epi1End }
        is(pEpi0) { rangeEnd := epi0End }
    }

    private val pcInRange = pc < rangeEnd && pc < task.instCount
    private val dynamicComplete = pc >= task.instCount
    private val issueRespForThread = io.issueResp.valid && io.issueResp.bits.threadId === io.threadId
    private val writeScheduleForThread =
        io.writeSchedule.valid && io.writeSchedule.bits.threadId === io.threadId
    private val scalarRespForThread = io.scalarIssueResp.valid && io.scalarIssueResp.bits.threadId === io.threadId
    private val vectorScalarRespForThread =
        io.vectorScalarResp.valid && io.vectorScalarResp.bits === io.threadId
    when(vectorScalarRespForThread) {
        assert(state === sVectorScalarWait,
            "VecGroupThreadController received an unexpected vector-compare completion")
    }

    private val fetchPtr = task.startSlot + pc(params.log2MaxInstCount - 1, 0)
    private val globalThreadId =
        (io.groupId * params.maxThreadCount.U)(globalThreadIdWidth - 1, 0) +
        io.threadId.pad(globalThreadIdWidth)
    private val respHitVec = VecInit((0 until params.instQueueBank).map { b =>
        io.instResp(b).dst(globalThreadId)
    })
    private val respHit = respHitVec.asUInt.orR
    private val respInst = PriorityMux(respHitVec, VecInit(io.instResp.map(_.inst)))
    private val fetchDecoder = Module(new VecGroupDecoder(params))
    fetchDecoder.io.inst := respInst

    private val fetchedIsRegularStore = respInst.op6 === "b010001".U
    private val fetchedRegularLoadUsesIterator = VecRegularLoadDecode.usesIterator(respInst)
    private val fetchedRegularLsuUsesIterator =
        fetchedRegularLoadUsesIterator || fetchedIsRegularStore
    // Regular load/store opcodes differ only in op6(0). The selected value is
    // irrelevant for other instructions because regularLsuUsesIteratorReg
    // controls whether the prefetched address is consumed.
    private val fetchedRegularLsuSelector =
        Mux(respInst.op6(0), respInst.raw(21, 20), respInst.raw(16, 15))
    private val fetchedRegularLsuIteratorAddress =
        iteratorCurrentAddress(vectorIteratorKind)(fetchedRegularLsuSelector)

    private def sourceWaits(vrsValid: Bool, vrs: UInt): Bool = {
        val bank = vrs(4)
        val offset = vrs(3, 0)
        val fixedIdx = offset(fixedTrackIdxWidth - 1, 0)
        val fixedTracked = offset < fixedTrackDepth.U
        val q0FixedWait = if (fixedTrackDepth == 1) fixedRemaining(0)(0) =/= 0.U
            else fixedRemaining(0)(fixedIdx) =/= 0.U
        val q1FixedWait = if (fixedTrackDepth == 1) fixedRemaining(1)(0) =/= 0.U
            else fixedRemaining(1)(fixedIdx) =/= 0.U
        val fixedWait = fixedTracked && Mux(bank, q1FixedWait, q0FixedWait)
        val variableWait = VecInit((0 until variableTrackDepth).map { i =>
            variableValid(i) && variableQueue(i) === bank && variableOffset(i) === offset
        }).asUInt.orR
        vrsValid && (fixedWait || variableWait)
    }

    private val sourceReady =
        !sourceWaits(decodedReg.src1Valid, decodedReg.src1) &&
        !sourceWaits(decodedReg.src2Valid, decodedReg.src2)
    private val destQueue = decodedReg.writeQueue
    private val rfBankBits = log2Ceil(params.subRegBankCount)
    private val threadBankXor = io.threadId.pad(rfBankBits)(rfBankBits - 1, 0)
    private def physicalBank(bank: UInt): UInt =
        bank ^ threadBankXor
    // Keep queue offsets logical while spreading synchronized resident
    // threads over the physical RF banks.
    private def physicalRegIdx(regIdx: UInt): UInt =
        Cat(regIdx(regIdx.getWidth - 1, rfBankBits),
            physicalBank(regIdx(rfBankBits - 1, 0)))
    private def sourceBank(vrs: UInt): UInt = {
        val q0Bank = (writeHead(0) - vrs(3, 0))(1, 0)
        val q1Bank = (writeHead(1) - vrs(3, 0))(1, 0)
        physicalBank(Mux(vrs(4), q1Bank, q0Bank))
    }
    private def sourceAddr(vrs: UInt): UInt = {
        val q0Idx = writeHead(0) - vrs(3, 0)
        val q1Idx = writeHead(1) - vrs(3, 0)
        val regIdx = Cat(vrs(4), Mux(vrs(4), q1Idx, q0Idx))
        Cat(io.threadId, physicalRegIdx(regIdx))(rfAddrWidth - 1, 0)
    }
    private val src1Bank = sourceBank(decodedReg.src1)
    private val src2Bank = sourceBank(decodedReg.src2)
    private val src1Addr = sourceAddr(decodedReg.src1)
    private val src2Addr = sourceAddr(decodedReg.src2)
    private val writeIdx = Mux(destQueue.asBool, writeHead(1) + 1.U, writeHead(0) + 1.U)
    private val writeRegIdx = Cat(destQueue, writeIdx)
    private val physicalWriteRegIdx = physicalRegIdx(writeRegIdx)
    private val writeAddr = Cat(io.threadId, physicalWriteRegIdx)(rfAddrWidth - 1, 0)
    private val writeBank = physicalWriteRegIdx(rfBankBits - 1, 0)
    private val oldestVariableBusy = VecInit((0 until variableTrackDepth).map { i =>
        variableValid(i) && variableQueue(i) === destQueue.asBool &&
            variableOffset(i) === (fixedTrackDepth - 1).U
    }).asUInt.orR
    private val oldestFixedBusy = Mux(
        destQueue.asBool,
        fixedRemaining(1)(fixedTrackDepth - 1) =/= 0.U,
        fixedRemaining(0)(fixedTrackDepth - 1) =/= 0.U)
    private val destOverflowDone = !oldestFixedBusy && !oldestVariableBusy
    private val variableIdFree = VecInit(variableValid.map(!_))
    private val hasVariableId = variableIdFree.asUInt.orR
    private val nextVariableId = PriorityEncoder(variableIdFree)
    private val writeQueueReady = !decodedReg.writesVec || destOverflowDone
    private val variableReady = !decodedReg.variableLatency || hasVariableId
    private val vectorCanIssue = sourceReady && writeQueueReady && variableReady
    private val storeCompletes = issueRespForThread && io.issueResp.bits.isStore
    private val pendingFixedWrite = fixedRemaining.flatten.map(_ =/= 0.U).reduce(_ || _)
    private val pendingVariableWrite = variableValid.asUInt.orR
    private val pendingVecWrite = pendingFixedWrite || pendingVariableWrite
    private val pendingStore = pendingStoreCount =/= 0.U
    private val fetchNeeded =
        (phase === pDyn && !dynamicComplete) ||
        (phase =/= pDyn && phase =/= pComplete && pcInRange)
    private val advanceDim1 =
        state === sFetch && !fetchNeeded && phase === pLoop
    private val advanceDim0 =
        state === sFetch && !fetchNeeded && phase === pEpi1
    private val finalDim1 = d1 === task.csr.dim1
    private val finalDim0 = d0 === task.csr.dim0
    private val iteratorConfigs = Seq(task.csr.s, task.csr.v)
    private val iteratorTaskBases = Seq(task.sBase, task.vBase)
    for (kind <- 0 until iteratorKindCount) {
        for (i <- 0 until iteratorCount) {
            // One adder per iterator serves both dimension advances.
            val advanceBase = Mux(
                advanceDim0,
                iteratorRowAddress(kind)(i),
                iteratorCurrentAddress(kind)(i))
            val advanceStride = Mux(
                advanceDim1,
                iteratorConfigs(kind)(i).dim1Stride,
                iteratorConfigs(kind)(i).dim0Stride).pad(64)
            val nextIteratorAddress = (advanceBase +& advanceStride)(63, 0)
            when(advanceDim1 || advanceDim0) {
                iteratorCurrentAddress(kind)(i) := Mux(
                    advanceDim1 && finalDim1,
                    iteratorRowAddress(kind)(i),
                    Mux(advanceDim0 && finalDim0,
                        iteratorTaskBases(kind)(i), nextIteratorAddress))
            }
            when(advanceDim0 && !finalDim0) {
                iteratorRowAddress(kind)(i) := nextIteratorAddress
            }
        }
    }

    io.taskIn.ready := state === sIdle
    io.taskResp.valid := state === sResp
    io.taskResp.bits.slotId := task.slotId
    io.taskResp.bits.executedInsts := executedInsts

    io.instReq.valid := state === sFetch && fetchNeeded
    io.instReq.bits.ptr := fetchPtr

    private val preparedIssueReq = Wire(new VecGroupIssueReq(params))
    preparedIssueReq.threadId := io.threadId
    preparedIssueReq.inst := instReg
    private val regularLsuAddress =
        (instReg.data +& regularLsuIteratorAddressReg)(63, 0)
    when(regularLsuUsesIteratorReg) {
        preparedIssueReq.inst.data := regularLsuAddress
    }
    preparedIssueReq.unit := decodedReg.unit
    preparedIssueReq.aluGroup := decodedReg.aluGroup
    preparedIssueReq.aluOp := decodedReg.aluOp
    private val issueIsConvert = decodedReg.aluGroup === VecGroupAluGroup.convert
    preparedIssueReq.rm := Mux(issueIsConvert, instReg.convert_rm, instReg.raw(9, 7))
    private val issueIsShift = decodedReg.subOp(5, 3) === VecGroupSubOp.shiftBase(5, 3)
    private val issueIsCmp = decodedReg.subOp(5, 3) === VecGroupSubOp.cmpBase(5, 3)
    private val issueIsIntBitwise =
        decodedReg.aluGroup === VecGroupAluGroup.int &&
        decodedReg.aluOp === IntegerGroupOp.VvBitwise
    private val issueIsIntMaxMin =
        decodedReg.aluGroup === VecGroupAluGroup.muxMinMaxCompare &&
        (decodedReg.aluOp === MuxMinMaxCompareOp.IntMaxMin ||
            decodedReg.aluOp === MuxMinMaxCompareOp.UIntMaxMin)
    preparedIssueReq.imm := Mux(issueIsShift,
        instReg.shift_amount,
        Mux(issueIsCmp,
            instReg.raw(9, 7),
            Mux(issueIsIntBitwise,
                instReg.raw(10, 7),
                Mux(issueIsIntMaxMin,
                    Cat(0.U(4.W), !instReg.func8(0)),
                    instReg.raw(14, 10)))))
    preparedIssueReq.scalarMask := instReg.data(params.subRegLaneWidth - 1, 0)
    preparedIssueReq.subOp := decodedReg.subOp
    preparedIssueReq.src1Valid := decodedReg.src1Valid
    preparedIssueReq.src1Addr := src1Addr
    preparedIssueReq.src1Bank := src1Bank
    preparedIssueReq.src2Valid := decodedReg.src2Valid
    preparedIssueReq.src2Addr := src2Addr
    preparedIssueReq.src2Bank := src2Bank
    preparedIssueReq.writesVec := decodedReg.writesVec
    preparedIssueReq.writesScalar := decodedReg.writesScalar
    preparedIssueReq.writeAddr := writeAddr
    preparedIssueReq.writeBank := writeBank
    preparedIssueReq.fixedLatency := decodedReg.fixedLatency
    private val issueNeedsMuxScalar =
        decodedReg.subOp(5, 3) === VecGroupSubOp.muxBase(5, 3)
    private val regularLsuNeedsScalarMetadata =
        (decodedReg.subOp === VecGroupSubOp.lsuRegularLoad &&
            (VecRegularLoadDecode.fromScalar(instReg) ||
                VecRegularLoadDecode.isMasked(instReg))) ||
        (decodedReg.subOp === VecGroupSubOp.lsuRegularStore &&
            VecRegularStoreDecode.isMasked(instReg))
    private val sparseLsuNeedsScalarMetadata =
        decodedReg.subOp === VecGroupSubOp.lsuSparseDyn ||
            (decodedReg.subOp === VecGroupSubOp.lsuSparseIndexed &&
                !VecSparseDecode.isUnmaskedAtomic(instReg))
    private val lsuNeedsRfOperands =
        decodedReg.unit === VecGroupIssueUnit.lsu &&
            (decodedReg.src1Valid || decodedReg.src2Valid)
    preparedIssueReq.issueDelay := MuxCase(0.U, Seq(
        issueNeedsMuxScalar -> 1.U,
        ((sparseLsuNeedsScalarMetadata || regularLsuNeedsScalarMetadata) &&
            !lsuNeedsRfOperands) -> 1.U
    ))
    // io.issueReq.bits.variableLatency := decodedReg.variableLatency
    // io.issueReq.bits.variableId := nextVariableId
    // io.issueReq.bits.uramRange := task.uramRange
    preparedIssueReq.variableLatency := decodedReg.variableLatency
    preparedIssueReq.variableId := nextVariableId
    private val regularUramUsesChannelStride =
        (decodedReg.subOp === VecGroupSubOp.lsuRegularLoad &&
            !VecRegularLoadDecode.isMasked(instReg)) ||
        decodedReg.subOp === VecGroupSubOp.lsuRegularStore
    private val regularLsuSelector =
        Mux(instReg.op6(0), instReg.raw(21, 20), instReg.raw(16, 15))
    private val regularUramChannelStride =
        task.csr.uramChannelStride(regularLsuSelector)
    preparedIssueReq.uramChannelStride := Mux(
        regularUramUsesChannelStride,
        regularUramChannelStride,
        params.uramChannelBytes.U
    )
    preparedIssueReq.uramRange := task.uramRange

    io.issueReq.valid := state === sIssue
    io.issueReq.bits := issueReqReg

    io.scalarIssueReq.valid := state === sScalerIssue
    io.scalarIssueReq.bits.threadId := io.threadId
    io.scalarIssueReq.bits.pc := pc
    io.scalarIssueReq.bits.instCount := task.instCount
    private val scalarFunc8 = instReg.raw(22, 15)
    private val scalarFunc2 = instReg.raw(11, 10)
    private val scalarOp = WireDefault(VecGroupScalarOp.invalid)
    when(decodedReg.isScalarBranch) {
        scalarOp := MuxLookup(scalarFunc2, VecGroupScalarOp.invalid)(Seq(
            0.U -> VecGroupScalarOp.beq,
            1.U -> VecGroupScalarOp.bne,
            2.U -> VecGroupScalarOp.blt,
            3.U -> VecGroupScalarOp.bge
        ))
    }.elsewhen(scalarFunc8 === 0.U) {
        scalarOp := MuxLookup(scalarFunc2, VecGroupScalarOp.invalid)(Seq(
            0.U -> VecGroupScalarOp.rol,
            1.U -> VecGroupScalarOp.sll,
            2.U -> VecGroupScalarOp.sra,
            3.U -> VecGroupScalarOp.srl
        ))
    }.elsewhen(scalarFunc8 === 1.U) {
        scalarOp := MuxLookup(scalarFunc2, VecGroupScalarOp.invalid)(Seq(
            0.U -> VecGroupScalarOp.add,
            1.U -> VecGroupScalarOp.sub,
            2.U -> VecGroupScalarOp.mul,
            3.U -> VecGroupScalarOp.getDim
        ))
    }.elsewhen(scalarFunc8 === 2.U) {
        scalarOp := VecGroupScalarOp.getS
    }.elsewhen(scalarFunc8 === 3.U) {
        scalarOp := VecGroupScalarOp.getV
    }.elsewhen(scalarFunc8(7, 2) === 1.U) {
        scalarOp := VecGroupScalarOp.bitwise
    }
    io.scalarIssueReq.bits.op := scalarOp
    io.scalarIssueReq.bits.dstAddr := instReg.raw(25, 23)
    io.scalarIssueReq.bits.src1Addr := instReg.s1
    io.scalarIssueReq.bits.src2Addr := instReg.s2
    io.scalarIssueReq.bits.logicLut := Cat(instReg.raw(16, 15), scalarFunc2)
    io.scalarIssueReq.bits.branchOffset := scalarFunc8
    // getdim uses s1[1:0] to select Dim2..Dim5. func2 is fixed to 3 by
    // the scalar-op encoding and therefore cannot carry the dimension selector.
    private val getDimSelector = instReg.s1(1, 0)
    io.scalarIssueReq.bits.coord := MuxLookup(getDimSelector, task.coord.d2)(Seq(
        1.U -> task.coord.d3,
        2.U -> task.coord.d4,
        3.U -> task.coord.d5
    ))
    io.scalarIssueReq.bits.iterValue := Mux(
        scalarOp === VecGroupScalarOp.getV,
        iteratorCurrentAddress(vectorIteratorKind)(scalarFunc2),
        iteratorCurrentAddress(scalarIteratorKind)(scalarFunc2))
    io.scalarIssueReq.bits.writeImmediate :=
        VecRegularLoadDecode.isGlobalToScalar(instReg)
    io.scalarIssueReq.bits.immediate := instReg.data

    io.busy := state =/= sIdle
    io.scheduleStatus.active := state =/= sIdle
    io.scheduleStatus.issueCandidate := state === sIssue
    io.scheduleStatus.fetchWait :=
        (state === sFetch && fetchNeeded) || state === sFetchResp
    io.scheduleStatus.sourceDependency := state === sDeps && !sourceReady
    io.scheduleStatus.destinationQueue := state === sDeps && !writeQueueReady
    io.scheduleStatus.variableId := state === sDeps && !variableReady
    io.scheduleStatus.scalar :=
        state === sScalerIssue || state === sScalerResp || state === sVectorScalarWait
    io.scheduleStatus.drain :=
        (state === sFetch && !fetchNeeded) || state === sResp

    when(io.taskIn.fire) {
        task := io.taskIn.bits
        pc := 0.U
        d0 := 0.U
        d1 := 0.U
        for (i <- 0 until iteratorCount) {
            iteratorRowAddress(scalarIteratorKind)(i) := io.taskIn.bits.sBase(i)
            iteratorRowAddress(vectorIteratorKind)(i) := io.taskIn.bits.vBase(i)
            iteratorCurrentAddress(scalarIteratorKind)(i) := io.taskIn.bits.sBase(i)
            iteratorCurrentAddress(vectorIteratorKind)(i) := io.taskIn.bits.vBase(i)
        }
        executedInsts := 0.U
        writeHead := VecInit(Seq.fill(2)(0.U(4.W)))
        phase := Mux(io.taskIn.bits.cmd.dynFlow, pDyn, pPro0)
        state := sFetch
    }

    when(state === sFetch && !fetchNeeded) {
        when(phase === pDyn) {
            when(dynamicComplete && !pendingVecWrite && !pendingStore) {
                state := sResp
            }
        }.elsewhen(phase === pComplete) {
            when(!pendingVecWrite && !pendingStore) {
                state := sResp
            }
        }.otherwise {
            switch(phase) {
                is(pPro0) {
                    phase := pPro1
                    pc := pro0End
                }
                is(pPro1) {
                    phase := pLoop
                    pc := pro1End
                    d1 := 0.U
                }
                is(pLoop) {
                    when(finalDim1) {
                        d1 := 0.U
                        phase := pEpi1
                        pc := loopEnd
                    }.otherwise {
                        d1 := d1 + 1.U
                        pc := pro1End
                    }
                }
                is(pEpi1) {
                    when(finalDim0) {
                        d0 := 0.U
                        phase := pEpi0
                        pc := epi1End
                    }.otherwise {
                        d0 := d0 + 1.U
                        d1 := 0.U
                        phase := pPro1
                        pc := pro0End
                    }
                }
                is(pEpi0) {
                    phase := pComplete
                }
            }
        }
    }

    when(io.instReq.fire) {
        state := sFetchResp
    }

    when(state === sFetchResp && respHit) {
        assert(PopCount(respHitVec) === 1.U,
            "VecGroupThreadController received multiple instruction responses for one fetch")
        instReg := respInst
        decodedReg := fetchDecoder.io.decoded
        regularLsuUsesIteratorReg := fetchedRegularLsuUsesIterator
        regularLsuIteratorAddressReg := fetchedRegularLsuIteratorAddress
        state := sDeps
    }

    when(state === sDeps) {
        when(decodedReg.isScalarBranch && !task.cmd.dynFlow) {
            pc := pc + 1.U
            state := sFetch
        }.elsewhen(decodedReg.isScalar) {
            state := sScalerIssue
        }.elsewhen(vectorCanIssue) {
            issueReqReg := preparedIssueReq
            issueDestQueueReg := destQueue
            state := sIssue
        }
    }

    when(io.issueReq.fire) {
        executedInsts := executedInsts + 1.U
        pc := pc + 1.U
        when(issueReqReg.writesVec) {
            writeHead(issueDestQueueReg) := writeHead(issueDestQueueReg) + 1.U
        }
        when(issueReqReg.writesScalar) {
            state := sVectorScalarWait
        }.otherwise {
            state := sFetch
        }
    }

    when(state === sVectorScalarWait) {
        when(vectorScalarRespForThread) {
            state := sFetch
        }
    }

    private val issuedReqIsStore =
        issueReqReg.unit === VecGroupIssueUnit.lsu &&
        (issueReqReg.subOp === VecGroupSubOp.lsuRegularStore ||
            ((issueReqReg.subOp === VecGroupSubOp.lsuSparseIndexed ||
                issueReqReg.subOp === VecGroupSubOp.lsuSparseDyn) && !issueReqReg.writesVec))
    private val storeIssues = io.issueReq.fire && issuedReqIsStore
    when(storeIssues && !storeCompletes) {
        assert(pendingStoreCount < maxPendingStores.U,
            "VecGroupThreadController exceeded the VecLSU pending-store capacity")
    }
    when(storeCompletes && !storeIssues) {
        assert(pendingStoreCount =/= 0.U,
            "VecGroupThreadController received an unmatched store completion")
    }
    when(io.taskIn.fire) {
        pendingStoreCount := 0.U
    }.elsewhen(storeIssues || storeCompletes) {
        pendingStoreCount := pendingStoreCount + storeIssues.asUInt - storeCompletes.asUInt
    }
    when(io.scalarIssueReq.fire) {
        state := sScalerResp
    }

    when(state === sScalerResp) {
        when(scalarRespForThread) {
            when(decodedReg.isScalarBranch) {
                when(io.scalarIssueResp.bits.branchExit) {
                    pc := task.instCount
                }.otherwise {
                    executedInsts := executedInsts + 1.U
                    pc := Mux(io.scalarIssueResp.bits.branchTaken,
                        io.scalarIssueResp.bits.branchTarget,
                        pc + 1.U)
                }
            }.otherwise {
                executedInsts := executedInsts + 1.U
                pc := pc + 1.U
            }
            state := sFetch
        }
    }

    private val variableIssues =
        io.issueReq.fire && issueReqReg.writesVec && issueReqReg.variableLatency
    private val variableCompletes = issueRespForThread && !io.issueResp.bits.isStore
    private val variableCompletionMatches = VecInit((0 until variableTrackDepth).map { i =>
        variableValid(i) && variableCompletes && io.issueResp.bits.variableId === i.U
    })
    private val variableScheduleMatches = VecInit((0 until variableTrackDepth).map { i =>
        variableValid(i) && writeScheduleForThread && io.writeSchedule.bits.variableId === i.U
    })
    when(variableCompletes) {
        assert(PopCount(variableCompletionMatches) === 1.U,
            "VecGroupThreadController completion must match one variable dependency")
    }
    when(writeScheduleForThread) {
        assert(PopCount(variableScheduleMatches) === 1.U,
            "VecGroupThreadController write schedule must match one variable dependency")
    }

    private val agedFixedRemaining = Wire(Vec(2,
        Vec(fixedTrackDepth, UInt(fixedRemainingWidth.W))))
    for (b <- 0 until 2) {
        for (i <- 0 until fixedTrackDepth) {
            agedFixedRemaining(b)(i) := Mux(
                fixedRemaining(b)(i) === 0.U,
                0.U,
                fixedRemaining(b)(i) - 1.U)
        }
    }
    for (v <- 0 until variableTrackDepth) {
        when(variableScheduleMatches(v)) {
            assert(variableOffset(v) < fixedTrackDepth.U,
                "VecGroupThreadController variable dependency escaped the fixed tracking window")
            for (b <- 0 until 2) {
                for (i <- 0 until fixedTrackDepth) {
                    when(variableQueue(v) === b.B && variableOffset(v) === i.U) {
                        agedFixedRemaining(b)(i) := io.writeSchedule.bits.remaining
                    }
                }
            }
        }
    }

    private val vectorWriteIssues = io.issueReq.fire && issueReqReg.writesVec
    private val nextFixedRemaining = WireDefault(agedFixedRemaining)
    for (b <- 0 until 2) {
        when(vectorWriteIssues && issueDestQueueReg === b.U) {
            for (i <- 1 until fixedTrackDepth) {
                nextFixedRemaining(b)(i) := agedFixedRemaining(b)(i - 1)
            }
            nextFixedRemaining(b)(0) :=
                Mux(issueReqReg.variableLatency, 0.U,
                    issueReqReg.fixedLatency +
                        (subCoreRfReadLatency - 1 - issueAckDelay).U + issueReqReg.issueDelay)
        }
    }
    when(io.taskIn.fire) {
        nextFixedRemaining := 0.U.asTypeOf(nextFixedRemaining)
    }
    fixedRemaining := nextFixedRemaining

    private val nextVariableValid = Wire(Vec(variableTrackDepth, Bool()))
    private val nextVariableQueue = Wire(Vec(variableTrackDepth, Bool()))
    private val nextVariableOffset = Wire(Vec(variableTrackDepth, UInt(fixedTrackIdxWidth.W)))
    for (v <- 0 until variableTrackDepth) {
        nextVariableValid(v) := variableValid(v) &&
            !variableCompletionMatches(v) && !variableScheduleMatches(v)
        nextVariableQueue(v) := variableQueue(v)
        val variableAges = vectorWriteIssues && variableValid(v) &&
            variableQueue(v) === issueDestQueueReg.asBool
        nextVariableOffset(v) := Mux(
            variableAges,
            variableOffset(v) + 1.U,
            variableOffset(v))
        when(variableAges) {
            assert(variableOffset(v) < (fixedTrackDepth - 1).U ||
                variableCompletionMatches(v) || variableScheduleMatches(v),
                "VecGroupThreadController overflowed a variable dependency")
        }
        when(variableIssues && issueReqReg.variableId === v.U) {
            assert(!variableValid(v),
                "VecGroupThreadController reused a busy variable ID")
            nextVariableValid(v) := true.B
            nextVariableQueue(v) := issueDestQueueReg.asBool
            nextVariableOffset(v) := 0.U
        }
    }
    when(io.taskIn.fire) {
        nextVariableValid := 0.U.asTypeOf(nextVariableValid)
    }
    variableValid := nextVariableValid
    variableQueue := nextVariableQueue
    variableOffset := nextVariableOffset

    when(io.taskResp.fire) {
        state := sIdle
    }
}
