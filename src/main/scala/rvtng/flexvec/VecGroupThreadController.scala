package rvtng.flexvec

import chisel3._
import chisel3.experimental.hierarchy.{instantiable, public}
import chisel3.util._

object VecGroupIssueUnit {
    val subCore = 0.U(2.W)
    val lsu = 1.U(2.W)
    val shuffle = 2.U(2.W)
}

class VecGroupIssueReq(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val slotId = UInt(math.max(1, log2Ceil(params.maxInflightBlock)).W)
    val pc = UInt((params.log2MaxInstCount + 1).W)
    val ptr = UInt(params.log2MaxInstCount.W)
    val inst = new VecInst
    val task = new VecVForkTaskReq(params)
    val unit = UInt(2.W)
    val aluGroup = UInt(3.W)
    val aluOp = UInt(4.W)
    val rm = UInt(3.W)
    val imm = UInt(5.W)
    val scalarMask = UInt(params.subRegLaneWidth.W)
    val subOp = UInt(6.W)
    val subCore = UInt(params.log2MaxVecSubCore.W)
    val last = Bool()
    val src1Valid = Bool()
    val src1Addr = UInt((params.log2MaxThreadCount + params.log2VecRegCount).W)
    val src1Bank = UInt(2.W)
    val src2Valid = Bool()
    val src2Addr = UInt((params.log2MaxThreadCount + params.log2VecRegCount).W)
    val src2Bank = UInt(2.W)
    val writesVec = Bool()
    val writesScalar = Bool()
    val writeQueue = UInt(1.W)
    val writeAddr = UInt((params.log2MaxThreadCount + params.log2VecRegCount).W)
    val writeBank = UInt(2.W)
    val fixedLatency = UInt(8.W)
    val variableLatency = Bool()
    val variableId = UInt(math.max(1, log2Ceil(params.vecWriteQueueTrackDepth)).W)
}

class VecGroupIssueResp(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val variableId = UInt(math.max(1, log2Ceil(params.vecWriteQueueTrackDepth)).W)
    val isStore = Bool()
}

class VecGroupScalarIssueReq(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val slotId = UInt(math.max(1, log2Ceil(params.maxInflightBlock)).W)
    val pc = UInt((params.log2MaxInstCount + 1).W)
    val ptr = UInt(params.log2MaxInstCount.W)
    val inst = new VecInst
    val task = new VecVForkTaskReq(params)
    val d0 = UInt(24.W)
    val d1 = UInt(24.W)
    val last = Bool()
}

class VecGroupScalarIssueResp(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val branchTaken = Bool()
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
    require(Seq(params.vecShuffleLatency, params.vecIntLatency, params.vecFpLatency,
        params.vecMuxLatency, params.vecCmpLatency).forall(l => l > 0 && l < 256))

    private val threadIdWidth = math.max(1, log2Ceil(params.maxThreadCount))
    private val pcWidth = params.log2MaxInstCount + 1
    private val trackDepth = params.vecWriteQueueTrackDepth
    private val trackIdxWidth = math.max(1, log2Ceil(trackDepth))
    private val variableIdWidth = math.max(1, log2Ceil(trackDepth))
    private val rfAddrWidth = params.log2MaxThreadCount + params.log2VecRegCount
    private val groupIdWidth = math.max(1, log2Ceil(params.maxVecGroup))
    private val globalThreadIdWidth = math.max(1, log2Ceil(params.totalThreadCount))
    private val subCoreRfReadLatency = 4

    @public val io = IO(new Bundle {
        val groupId = Input(UInt(groupIdWidth.W))
        val threadId = Input(UInt(threadIdWidth.W))
        val taskIn = Flipped(Decoupled(new VecVForkTaskReq(params)))
        val taskResp = Decoupled(new VecVForkTaskResp(params))

        val instReq = Decoupled(new VecInstFetchReq(params))
        val instResp = Input(Vec(params.instQueueBank, new VecInstFetchResp(params)))

        val issueReq = Decoupled(new VecGroupIssueReq(params))
        val issueResp = Flipped(Valid(new VecGroupIssueResp(params)))
        val scalarIssueReq = Decoupled(new VecGroupScalarIssueReq(params))
        val scalarIssueResp = Flipped(Valid(new VecGroupScalarIssueResp(params)))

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
    private val scalarWait = RegInit(0.U(2.W))
    private val vectorScalarWait = RegInit(0.U(8.W))
    private val writeHead = RegInit(VecInit(Seq.fill(2)(0.U(4.W))))
    private val trackValid = RegInit(VecInit(Seq.fill(2)(VecInit(Seq.fill(trackDepth)(false.B)))))
    private val trackVariable = RegInit(VecInit(Seq.fill(2)(VecInit(Seq.fill(trackDepth)(false.B)))))
    private val trackVariableId = RegInit(VecInit(Seq.fill(2)(VecInit(Seq.fill(trackDepth)(0.U(variableIdWidth.W))))))
    private val trackRemaining = RegInit(VecInit(Seq.fill(2)(VecInit(Seq.fill(trackDepth)(0.U(8.W))))))
    private val pendingStoreCount = RegInit(0.U((log2Ceil(trackDepth + 1) + 1).W))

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
    private val scalarRespForThread = io.scalarIssueResp.valid && io.scalarIssueResp.bits.threadId === io.threadId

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
        val q0Wait = !trackDone(0)(idx)
        val q1Wait = !trackDone(1)(idx)
        vrsValid && tracked && Mux(bank, q1Wait, q0Wait)
    }

    private val sourceReady =
        !sourceWaits(decodedReg.src1Valid, decodedReg.src1) &&
        !sourceWaits(decodedReg.src2Valid, decodedReg.src2)
    private val destQueue = decodedReg.writeQueue
    private def sourceBank(vrs: UInt): UInt = {
        val q0Bank = (writeHead(0) - vrs(3, 0))(1, 0)
        val q1Bank = (writeHead(1) - vrs(3, 0))(1, 0)
        Mux(vrs(4), q1Bank, q0Bank)
    }
    private def sourceAddr(vrs: UInt): UInt = {
        val q0Idx = writeHead(0) - vrs(3, 0)
        val q1Idx = writeHead(1) - vrs(3, 0)
        val regIdx = Cat(vrs(4), Mux(vrs(4), q1Idx, q0Idx))
        Cat(io.threadId, regIdx)(rfAddrWidth - 1, 0)
    }
    private val src1Bank = sourceBank(decodedReg.src1)
    private val src2Bank = sourceBank(decodedReg.src2)
    private val src1Addr = sourceAddr(decodedReg.src1)
    private val src2Addr = sourceAddr(decodedReg.src2)
    private val writeIdx = Mux(destQueue.asBool, writeHead(1) + 1.U, writeHead(0) + 1.U)
    private val writeRegIdx = Cat(destQueue, writeIdx)
    private val writeAddr = Cat(io.threadId, writeRegIdx)(rfAddrWidth - 1, 0)
    private val writeBank = writeIdx(1, 0)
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
    private val issueIsStore =
        decodedReg.unit === VecGroupIssueUnit.lsu &&
        (decodedReg.subOp === VecGroupSubOp.lsuRegularStore ||
            ((decodedReg.subOp === VecGroupSubOp.lsuSparseIndexed ||
                decodedReg.subOp === VecGroupSubOp.lsuSparseDyn) && !decodedReg.writesVec))
    private val storeCompletes = issueRespForThread && io.issueResp.bits.isStore
    private val pendingVariable = VecInit((0 until 2).flatMap { b =>
        (0 until trackDepth).map { i => trackValid(b)(i) && trackVariable(b)(i) }
    }).asUInt.orR
    private val pendingStore = pendingStoreCount =/= 0.U
    private val fetchNeeded =
        (phase === pDyn && !dynamicComplete) ||
        (phase =/= pDyn && phase =/= pComplete && pcInRange)

    io.taskIn.ready := state === sIdle
    io.taskResp.valid := state === sResp
    io.taskResp.bits.slotId := task.slotId
    io.taskResp.bits.executedInsts := executedInsts

    io.instReq.valid := state === sFetch && fetchNeeded
    io.instReq.bits.ptr := fetchPtr
    io.instReq.bits.src := VecInit(UIntToOH(globalThreadId, params.totalThreadCount).asBools)

    io.issueReq.valid := state === sIssue && vectorCanIssue
    io.issueReq.bits.threadId := io.threadId
    io.issueReq.bits.slotId := task.slotId
    io.issueReq.bits.pc := pc
    io.issueReq.bits.ptr := fetchPtr
    io.issueReq.bits.inst := instReg
    io.issueReq.bits.task := task
    io.issueReq.bits.subCore := io.threadId.pad(params.log2MaxVecSubCore)(params.log2MaxVecSubCore - 1, 0)
    io.issueReq.bits.last := task.cmd.dynFlow && pc === (task.instCount - 1.U)
    io.issueReq.bits.unit := decodedReg.unit
    io.issueReq.bits.aluGroup := decodedReg.aluGroup
    io.issueReq.bits.aluOp := decodedReg.aluOp
    io.issueReq.bits.rm := instReg.raw(17, 15)
    private val issueIsShift = decodedReg.subOp(5, 3) === VecGroupSubOp.shiftBase(5, 3)
    private val issueIsCmp = decodedReg.subOp(5, 3) === VecGroupSubOp.cmpBase(5, 3)
    io.issueReq.bits.imm := Mux(issueIsShift,
        instReg.shift_amount,
        Mux(issueIsCmp, instReg.raw(9, 7), instReg.raw(14, 10)))
    io.issueReq.bits.scalarMask := instReg.data(params.subRegLaneWidth - 1, 0)
    io.issueReq.bits.subOp := decodedReg.subOp
    io.issueReq.bits.src1Valid := decodedReg.src1Valid
    io.issueReq.bits.src1Addr := src1Addr
    io.issueReq.bits.src1Bank := src1Bank
    io.issueReq.bits.src2Valid := decodedReg.src2Valid
    io.issueReq.bits.src2Addr := src2Addr
    io.issueReq.bits.src2Bank := src2Bank
    io.issueReq.bits.writesVec := decodedReg.writesVec
    io.issueReq.bits.writesScalar := decodedReg.writesScalar
    io.issueReq.bits.writeQueue := destQueue
    io.issueReq.bits.writeAddr := writeAddr
    io.issueReq.bits.writeBank := writeBank
    io.issueReq.bits.fixedLatency := decodedReg.fixedLatency
    io.issueReq.bits.variableLatency := decodedReg.variableLatency
    io.issueReq.bits.variableId := nextVariableId

    io.scalarIssueReq.valid := state === sScalerIssue
    io.scalarIssueReq.bits.threadId := io.threadId
    io.scalarIssueReq.bits.slotId := task.slotId
    io.scalarIssueReq.bits.pc := pc
    io.scalarIssueReq.bits.ptr := fetchPtr
    io.scalarIssueReq.bits.inst := instReg
    io.scalarIssueReq.bits.task := task
    io.scalarIssueReq.bits.d0 := d0
    io.scalarIssueReq.bits.d1 := d1
    io.scalarIssueReq.bits.last := task.cmd.dynFlow && pc === (task.instCount - 1.U)

    io.busy := state =/= sIdle

    when(io.taskIn.fire) {
        task := io.taskIn.bits
        pc := 0.U
        d0 := 0.U
        d1 := 0.U
        executedInsts := 0.U
        writeHead := VecInit(Seq.fill(2)(0.U(4.W)))
        phase := Mux(io.taskIn.bits.cmd.dynFlow, pDyn, pPro0)
        state := sFetch
    }

    when(state === sFetch && !fetchNeeded) {
        when(phase === pDyn) {
            when(dynamicComplete && !pendingVariable && !pendingStore) {
                state := sResp
            }
        }.elsewhen(phase === pComplete) {
            when(!pendingVariable && !pendingStore) {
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
                        phase := pEpi1
                        pc := loopEnd
                    }.otherwise {
                        d1 := d1 + 1.U
                        pc := pro1End
                    }
                }
                is(pEpi1) {
                    when(d0 === task.csr.dim0) {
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
        instReg := respInst
        decodedReg := fetchDecoder.io.decoded
        state := sDeps
    }

    when(state === sDeps) {
        when(decodedReg.isScalar) {
            state := sScalerIssue
        }.elsewhen(vectorCanIssue) {
            state := sIssue
        }
    }

    when(io.issueReq.fire) {
        executedInsts := executedInsts + 1.U
        pc := pc + 1.U
        when(decodedReg.writesVec) {
            writeHead(destQueue) := writeHead(destQueue) + 1.U
        }
        when(decodedReg.writesScalar) {
            vectorScalarWait := decodedReg.fixedLatency + subCoreRfReadLatency.U
            state := sVectorScalarWait
        }.otherwise {
            state := sFetch
        }
    }

    when(state === sVectorScalarWait) {
        when(vectorScalarWait === 0.U) {
            state := sFetch
        }.otherwise {
            vectorScalarWait := vectorScalarWait - 1.U
        }
    }

    private val storeIssues = io.issueReq.fire && issueIsStore
    when(io.taskIn.fire) {
        pendingStoreCount := 0.U
    }.elsewhen(storeIssues || storeCompletes) {
        pendingStoreCount := pendingStoreCount + storeIssues.asUInt - storeCompletes.asUInt
    }
    when(io.scalarIssueReq.fire) {
        when(!decodedReg.isScalarBranch) {
            scalarWait := 1.U
        }
        state := sScalerResp
    }

    when(state === sScalerResp) {
        when(decodedReg.isScalarBranch) {
            when(scalarRespForThread) {
                executedInsts := executedInsts + 1.U
                pc := Mux(task.cmd.dynFlow && io.scalarIssueResp.bits.branchTaken,
                    io.scalarIssueResp.bits.branchTarget,
                    pc + 1.U)
                state := sFetch
            }
        }.elsewhen(scalarWait === 0.U) {
            executedInsts := executedInsts + 1.U
            pc := pc + 1.U
            state := sFetch
        }.otherwise {
            scalarWait := scalarWait - 1.U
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
                issueRespForThread && trackValid(b)(i) && trackVariable(b)(i) &&
                trackVariableId(b)(i) === io.issueResp.bits.variableId
            agedValid(b)(i) := trackValid(b)(i) && !variableCompletes
            agedVariable(b)(i) := trackVariable(b)(i)
            agedVariableId(b)(i) := trackVariableId(b)(i)
            agedRemaining(b)(i) := Mux(fixedTicks, trackRemaining(b)(i) - 1.U, trackRemaining(b)(i))
        }
    }

    private val nextTrackValid = WireDefault(agedValid)
    private val nextTrackVariable = WireDefault(agedVariable)
    private val nextTrackVariableId = WireDefault(agedVariableId)
    private val nextTrackRemaining = WireDefault(agedRemaining)
    for (b <- 0 until 2) {
        when(io.issueReq.fire && decodedReg.writesVec && destQueue === b.U) {
            for (i <- 1 until trackDepth) {
                nextTrackValid(b)(i) := agedValid(b)(i - 1)
                nextTrackVariable(b)(i) := agedVariable(b)(i - 1)
                nextTrackVariableId(b)(i) := agedVariableId(b)(i - 1)
                nextTrackRemaining(b)(i) := agedRemaining(b)(i - 1)
            }
            nextTrackValid(b)(0) := true.B
            nextTrackVariable(b)(0) := decodedReg.variableLatency
            nextTrackVariableId(b)(0) := nextVariableId
            nextTrackRemaining(b)(0) :=
                Mux(decodedReg.variableLatency, 0.U, decodedReg.fixedLatency + (subCoreRfReadLatency - 1).U)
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
