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
    val variableId = UInt(math.max(1, log2Ceil(params.vecWriteQueueTrackDepth)).W)
    val uramChannelStride = UInt(20.W)
    val uramRange = new URAMRange
}

class VecGroupIssueResp(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val variableId = UInt(math.max(1, log2Ceil(params.vecWriteQueueTrackDepth)).W)
    val isStore = Bool()
}

class VecGroupWriteSchedule(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val variableId = UInt(math.max(1, log2Ceil(params.vecWriteQueueTrackDepth)).W)
    val remaining = UInt(8.W)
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
*   - 用两组向量写回队列 scoreboard 跟踪最近写入项的依赖。
*   - 向量发射请求由 VecGroupCtrl 统一仲裁到 LSU / Shuffle / SubCore。
*   - 标量发射请求独立仲裁到 Group 共享 Scalar ALU / Scalar RF。
*/
@instantiable
class VecGroupThreadController(params: VecParams) extends Module {
    require(params.vecWriteQueueTrackDepth > 0 && params.vecWriteQueueTrackDepth <= 16)
    FlexVecTiming.requireSchedulerCompatible(params)

    private val threadIdWidth = math.max(1, log2Ceil(params.maxThreadCount))
    private val pcWidth = params.log2MaxInstCount + 1
    private val trackDepth = params.vecWriteQueueTrackDepth
    private val trackIdxWidth = math.max(1, log2Ceil(trackDepth))
    private val variableIdWidth = math.max(1, log2Ceil(trackDepth))
    private val rfAddrWidth = params.log2MaxThreadCount + params.log2VecRegCount
    private val groupIdWidth = math.max(1, log2Ceil(params.maxVecGroup))
    private val globalThreadIdWidth = math.max(1, log2Ceil(params.totalThreadCount))
    private val subCoreRfReadLatency = FlexVecTiming.subCoreRfReadLatency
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
    // One bit wider than the programmed dimensions so epilogues can observe
    // the C/C++ for-loop exit coordinate dim + 1 without wrapping.
    private val d0 = RegInit(0.U(25.W))
    private val d1 = RegInit(0.U(25.W))
    private val executedInsts = RegInit(0.U(64.W))
    private val instReg = Reg(new VecInst)
    private val decodedReg = Reg(new VecGroupDecodedInst)
    private val scalarIteratorKind = 0
    private val vectorIteratorKind = 1
    private val iteratorKindCount = 2
    private val iteratorCount = 4
    // Like LoopGenerator, keep one current address for each hardware iterator.
    // task.sBase/vBase serve as the row addresses, so the existing task state is
    // reused instead of duplicating another eight 64-bit registers.
    private val iteratorCurrentAddress = Reg(Vec(iteratorKindCount,
        Vec(iteratorCount, UInt(64.W))))
    private val regularLsuUsesIteratorReg = Reg(Bool())
    private val regularLsuIteratorAddressReg = Reg(UInt(64.W))
    private val issueReqReg = Reg(new VecGroupIssueReq(params))
    private val issueDestQueueReg = Reg(UInt(1.W))
    private val writeHead = RegInit(VecInit(Seq.fill(2)(0.U(4.W))))
    private val trackValid = RegInit(VecInit(Seq.fill(2)(VecInit(Seq.fill(trackDepth)(false.B)))))
    private val trackVariable = RegInit(VecInit(Seq.fill(2)(VecInit(Seq.fill(trackDepth)(false.B)))))
    private val trackVariableId = RegInit(VecInit(Seq.fill(2)(VecInit(Seq.fill(trackDepth)(0.U(variableIdWidth.W))))))
    private val trackRemaining = RegInit(VecInit(Seq.fill(2)(VecInit(Seq.fill(trackDepth)(0.U(8.W))))))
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

    private val trackDone = Wire(Vec(2, Vec(trackDepth, Bool())))
    for (b <- 0 until 2) {
        for (i <- 0 until trackDepth) {
            trackDone(b)(i) := !trackValid(b)(i) || (!trackVariable(b)(i) && trackRemaining(b)(i) === 0.U)
        }
    }

    private def sourceWaits(vrsValid: Bool, vrs: UInt): Bool = {
        val bank = vrs(4)
        val offset = vrs(3, 0)
        val idx = offset(trackIdxWidth - 1, 0)
        val tracked = offset < trackDepth.U
        val q0Wait = if (trackDepth == 1) !trackDone(0)(0) else !trackDone(0)(idx)
        val q1Wait = if (trackDepth == 1) !trackDone(1)(0) else !trackDone(1)(idx)
        vrsValid && tracked && Mux(bank, q1Wait, q0Wait)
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
    private val destOverflowDone = Mux(destQueue.asBool, trackDone(1)(trackDepth - 1), trackDone(0)(trackDepth - 1))
    private val variableIdBusy = Wire(Vec(trackDepth, Bool()))
    for (id <- 0 until trackDepth) {
        variableIdBusy(id) := VecInit((0 until 2).flatMap { b =>
            (0 until trackDepth).map { i =>
                trackValid(b)(i) && trackVariable(b)(i) && trackVariableId(b)(i) === id.U
            }
        }).asUInt.orR
    }
    private val variableIdFree = VecInit(variableIdBusy.map(!_))
    private val hasVariableId = variableIdFree.asUInt.orR
    private val nextVariableId = PriorityEncoder(variableIdFree)
    private val writeQueueReady = !decodedReg.writesVec || destOverflowDone
    private val variableReady = !decodedReg.variableLatency || hasVariableId
    private val vectorCanIssue = sourceReady && writeQueueReady && variableReady
    private val storeCompletes = issueRespForThread && io.issueResp.bits.isStore
    private val pendingVecWrite = VecInit((0 until 2).flatMap { b =>
        (0 until trackDepth).map { i => !trackDone(b)(i) }
    }).asUInt.orR
    private val pendingStore = pendingStoreCount =/= 0.U
    private val fetchNeeded =
        (phase === pDyn && !dynamicComplete) ||
        (phase =/= pDyn && phase =/= pComplete && pcInRange)
    private val advanceDim1 =
        state === sFetch && !fetchNeeded && phase === pLoop
    private val advanceDim0 =
        state === sFetch && !fetchNeeded && phase === pEpi1
    private val finalDim0 = d0 === task.csr.dim0
    private val iteratorConfigs = Seq(task.csr.s, task.csr.v)
    private val iteratorRowAddresses = Seq(task.sBase, task.vBase)
    for (kind <- 0 until iteratorKindCount) {
        for (i <- 0 until iteratorCount) {
            // One adder per iterator serves both dimension advances. On a
            // regular row change, the next row address is also the next current
            // address. At the final d0 coordinate, retain the exited d1 offset.
            val advanceBase = Mux(
                advanceDim0 && !finalDim0,
                iteratorRowAddresses(kind)(i),
                iteratorCurrentAddress(kind)(i))
            val advanceStride = Mux(
                advanceDim1,
                iteratorConfigs(kind)(i).dim1Stride,
                iteratorConfigs(kind)(i).dim0Stride).pad(64)
            val nextIteratorAddress = (advanceBase +& advanceStride)(63, 0)
            when(advanceDim1 || advanceDim0) {
                iteratorCurrentAddress(kind)(i) := nextIteratorAddress
            }
            when(advanceDim0 && !finalDim0) {
                iteratorRowAddresses(kind)(i) := nextIteratorAddress
            }
        }
    }

    io.taskIn.ready := state === sIdle
    io.taskResp.valid := state === sResp
    io.taskResp.bits.slotId := task.slotId
    io.taskResp.bits.executedInsts := executedInsts

    io.instReq.valid := state === sFetch && fetchNeeded
    io.instReq.bits.ptr := fetchPtr
    io.instReq.bits.src := VecInit(UIntToOH(globalThreadId, params.totalThreadCount).asBools)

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
                    when(d1 === task.csr.dim1) {
                        d1 := d1 + 1.U
                        phase := pEpi1
                        pc := loopEnd
                    }.otherwise {
                        d1 := d1 + 1.U
                        pc := pro1End
                    }
                }
                is(pEpi1) {
                    when(d0 === task.csr.dim0) {
                        d0 := d0 + 1.U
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

    private val agedValid = Wire(Vec(2, Vec(trackDepth, Bool())))
    private val agedVariable = Wire(Vec(2, Vec(trackDepth, Bool())))
    private val agedVariableId = Wire(Vec(2, Vec(trackDepth, UInt(variableIdWidth.W))))
    private val agedRemaining = Wire(Vec(2, Vec(trackDepth, UInt(8.W))))
    for (b <- 0 until 2) {
        for (i <- 0 until trackDepth) {
            val fixedTicks = trackValid(b)(i) && !trackVariable(b)(i) && trackRemaining(b)(i) =/= 0.U
            val variableCompletes =
                issueRespForThread && !io.issueResp.bits.isStore &&
                trackValid(b)(i) && trackVariable(b)(i) &&
                trackVariableId(b)(i) === io.issueResp.bits.variableId
            val variableSchedules =
                writeScheduleForThread && trackValid(b)(i) && trackVariable(b)(i) &&
                trackVariableId(b)(i) === io.writeSchedule.bits.variableId
            agedValid(b)(i) := trackValid(b)(i) && !variableCompletes
            agedVariable(b)(i) := trackVariable(b)(i) && !variableSchedules
            agedVariableId(b)(i) := trackVariableId(b)(i)
            agedRemaining(b)(i) := Mux(variableSchedules,
                io.writeSchedule.bits.remaining,
                Mux(fixedTicks, trackRemaining(b)(i) - 1.U, trackRemaining(b)(i)))
        }
    }

    when(writeScheduleForThread) {
        val scheduleMatches = VecInit((0 until 2).flatMap { b =>
            (0 until trackDepth).map { i =>
                trackValid(b)(i) && trackVariable(b)(i) &&
                    trackVariableId(b)(i) === io.writeSchedule.bits.variableId
            }
        })
        assert(PopCount(scheduleMatches) === 1.U,
            "VecGroupThreadController write schedule must match one variable dependency")
    }

    private val nextTrackValid = WireDefault(agedValid)
    private val nextTrackVariable = WireDefault(agedVariable)
    private val nextTrackVariableId = WireDefault(agedVariableId)
    private val nextTrackRemaining = WireDefault(agedRemaining)
    for (b <- 0 until 2) {
        when(io.issueReq.fire && issueReqReg.writesVec && issueDestQueueReg === b.U) {
            for (i <- 1 until trackDepth) {
                nextTrackValid(b)(i) := agedValid(b)(i - 1)
                nextTrackVariable(b)(i) := agedVariable(b)(i - 1)
                nextTrackVariableId(b)(i) := agedVariableId(b)(i - 1)
                nextTrackRemaining(b)(i) := agedRemaining(b)(i - 1)
            }
            nextTrackValid(b)(0) := true.B
            nextTrackVariable(b)(0) := issueReqReg.variableLatency
            nextTrackVariableId(b)(0) := issueReqReg.variableId
            nextTrackRemaining(b)(0) :=
                Mux(issueReqReg.variableLatency, 0.U,
                    issueReqReg.fixedLatency + (subCoreRfReadLatency - 1).U + issueReqReg.issueDelay)
        }
    }

    when(io.taskIn.fire) {
        nextTrackValid := 0.U.asTypeOf(nextTrackValid)
    }
    trackValid := nextTrackValid
    trackVariable := nextTrackVariable
    trackVariableId := nextTrackVariableId
    trackRemaining := nextTrackRemaining

    when(io.taskResp.fire) {
        state := sIdle
    }
}
