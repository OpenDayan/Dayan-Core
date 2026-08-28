package rvtng.flexvec

import chisel3._
import chisel3.util._
import rvtng.utils.URAMRange

object VecLSUOp extends ChiselEnum {
    val uramLoad = Value
    val uramStore = Value
    val uramScalarLoad = Value
    val uramScalarStore = Value
    val uramBroadcast = Value
    val sparseLinearLoad = Value
    val sparseLinearStore = Value
    val sparseScalarLoad = Value
    val sparseScalarStore = Value
    val sparseBroadcast = Value
    val scalarBroadcast = Value
    val scalarMove = Value

    val sparseLoad = Value
    val sparseStore = Value
    val sparseIntAdd = Value
    val sparseIntAnd = Value
    val sparseIntOr = Value
    val sparseIntXor = Value
}

class VecLSUCmd(params: VecParams) extends Bundle {
    private val addrWidth = params.log2MaxThreadCount + params.log2VecRegCount
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val variableId = UInt(math.max(1, log2Ceil(params.vecWriteQueueTrackDepth)).W)
    val op = VecLSUOp()

    val rfWriteAddr = UInt(addrWidth.W)
    val scalarWriteAddr = UInt(3.W)
    val base = UInt(64.W)
    val scalar = UInt(64.W)
    val uramChannelStride = UInt(20.W)

    val mask = UInt(params.laneWidth.W)
    val uramRange = new URAMRange
}

class VecLSURFData(params: VecParams) extends Bundle {
    val vrs1Data = Vec(params.subRegLaneWidth, UInt(32.W))
    val vrs2Data = Vec(params.subRegLaneWidth, UInt(32.W))
}

class VecLSUInput(params: VecParams) extends Bundle {
    val cmd = new VecLSUCmd(params)
    val rfData = Vec(params.maxVecSubCore, new VecLSURFData(params))
}

class VecLSURfWriteInfo(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val variableId = UInt(math.max(1, log2Ceil(params.vecWriteQueueTrackDepth)).W)
    val addr = UInt((params.log2MaxThreadCount + params.log2VecRegCount).W)
}

class VecLSUUramReq(params: VecParams) extends Bundle {
    val id = UInt(params.lsuIdWidth.W)
    val isWrite = Bool()
    val address = UInt(params.uramAddrBits.W)
    val channelStride = UInt(20.W)
    val mask = UInt(params.lsuBeatLaneWidth.W)
    val data = Vec(params.lsuBeatLaneWidth, UInt(32.W))
    val uramRange = new URAMRange
}

class VecLSUUramResp(params: VecParams) extends Bundle {
    val id = UInt(params.lsuIdWidth.W)
    val data = Vec(params.lsuBeatLaneWidth, UInt(32.W))
}

class VecLSUSparseReq(params: VecParams) extends Bundle {
    val id = UInt(params.lsuIdWidth.W)
    val req = new SparseMemReq(params)
}

class VecLSUSparseResp(params: VecParams) extends Bundle {
    val id = UInt(params.lsuIdWidth.W)
    val outData = Vec(params.sparseLaneWidth, UInt(32.W))
}

private class VecLSUUramPipeline(params: VecParams, outstandingDepth: Int) extends Module {
    require(outstandingDepth > 1 && isPow2(outstandingDepth))
    private val slotWidth = log2Ceil(outstandingDepth)
    require(slotWidth <= params.lsuCmdIdWidth)

    val io = IO(new Bundle {
        val cmd = Flipped(Decoupled(new VecLSUInput(params)))
        val rfWriteReq = Vec(params.maxVecSubCore,
            Decoupled(new SubRegfileWriteReq(params)))
        val rfWriteInfo = Valid(new VecLSURfWriteInfo(params))
        val scalarWriteReq = Decoupled(new VecGroupScalarWriteReq(params))
        val issueResp = Valid(new VecGroupIssueResp(params))
        val uramReq = Decoupled(new VecLSUUramReq(params))
        val uramResp = Flipped(Decoupled(new VecLSUUramResp(params)))
        val busy = Output(Bool())
    })

    private def isLoad(op: VecLSUOp.Type): Bool = op === VecLSUOp.uramLoad
    private def isStore(op: VecLSUOp.Type): Bool =
        op === VecLSUOp.uramStore || op === VecLSUOp.uramScalarStore
    private def isScalarLoad(op: VecLSUOp.Type): Bool =
        op === VecLSUOp.uramScalarLoad
    private def isBroadcast(op: VecLSUOp.Type): Bool =
        op === VecLSUOp.uramBroadcast
    private def isSingleBeat(op: VecLSUOp.Type): Bool =
        isScalarLoad(op) || op === VecLSUOp.uramScalarStore || isBroadcast(op)
    private def beatMask(mask: UInt, beat: UInt): UInt =
        (mask >> (beat * params.lsuBeatLaneWidth.U))(params.lsuBeatLaneWidth - 1, 0)
    private def beatAddr(base: UInt, beat: UInt, channelStride: UInt): UInt =
        (base + beat * params.uramChannelsPerGroup.U * channelStride)(params.uramAddrBits - 1, 0)
    private def beatData(data: Vec[UInt], beat: UInt): Vec[UInt] = {
        val beatBits = params.lsuBeatLaneWidth * 32
        val shifted = data.asUInt >> (beat * beatBits.U)
        shifted(beatBits - 1, 0).asTypeOf(Vec(params.lsuBeatLaneWidth, UInt(32.W)))
    }
    private val contextCmd = Reg(Vec(outstandingDepth, new VecLSUCmd(params)))
    private val contextFallback = Reg(Vec(outstandingDepth,
        Vec(params.laneWidth, UInt(32.W))))
    private val contextComplete = RegInit(VecInit(Seq.fill(outstandingDepth)(false.B)))
    private val contextRespData = Reg(Vec(outstandingDepth,
        Vec(params.lsuBeatCount, Vec(params.lsuBeatLaneWidth, UInt(32.W)))))
    private val contextCountWidth = log2Ceil(outstandingDepth + 1)
    private val contextCount = RegInit(0.U(contextCountWidth.W))
    private val pendingResponseCount = RegInit(0.U(contextCountWidth.W))
    private val allocatePtr = RegInit(0.U(slotWidth.W))
    private val responsePtr = RegInit(0.U(slotWidth.W))
    private val retirePtr = RegInit(0.U(slotWidth.W))
    private val responseBeat = RegInit(0.U(params.lsuBeatIdWidth.W))
    private val hasFreeSlot = contextCount < outstandingDepth.U

    private val sendActive = RegInit(false.B)
    private val sendInput = Reg(new VecLSUInput(params))
    private val sendBeat = RegInit(0.U(params.lsuBeatIdWidth.W))
    private val sendVrs1 = Wire(Vec(params.laneWidth, UInt(32.W)))
    for (subCore <- 0 until params.maxVecSubCore) {
        for (laneInSubCore <- 0 until params.subRegLaneWidth) {
            val lane = subCore * params.subRegLaneWidth + laneInSubCore
            sendVrs1(lane) := sendInput.rfData(subCore).vrs1Data(laneInSubCore)
        }
    }

    private val sendLastBeat = isSingleBeat(sendInput.cmd.op) ||
        sendBeat === (params.lsuBeatCount - 1).U
    io.cmd.ready := hasFreeSlot && (!sendActive || (io.uramReq.fire && sendLastBeat))

    io.uramReq.valid := sendActive
    io.uramReq.bits.id := 0.U
    io.uramReq.bits.isWrite := isStore(sendInput.cmd.op)
    io.uramReq.bits.address := beatAddr(
        sendInput.cmd.base, sendBeat, sendInput.cmd.uramChannelStride)
    io.uramReq.bits.channelStride := sendInput.cmd.uramChannelStride
    io.uramReq.bits.mask := Mux(
        sendInput.cmd.op === VecLSUOp.uramScalarLoad ||
            sendInput.cmd.op === VecLSUOp.uramScalarStore,
        3.U(params.lsuBeatLaneWidth.W),
        Mux(isBroadcast(sendInput.cmd.op),
            1.U(params.lsuBeatLaneWidth.W), beatMask(sendInput.cmd.mask, sendBeat)))
    io.uramReq.bits.data := beatData(sendVrs1, sendBeat)
    when(sendInput.cmd.op === VecLSUOp.uramScalarStore) {
        io.uramReq.bits.data := 0.U.asTypeOf(io.uramReq.bits.data)
        io.uramReq.bits.data(0) := sendInput.cmd.scalar(31, 0)
        io.uramReq.bits.data(1) := sendInput.cmd.scalar(63, 32)
    }
    io.uramReq.bits.uramRange := sendInput.cmd.uramRange

    when(io.uramReq.fire) {
        when(sendLastBeat) {
            sendActive := false.B
            sendBeat := 0.U
        }.otherwise {
            sendBeat := sendBeat + 1.U
        }
    }

    when(io.cmd.fire) {
        sendActive := true.B
        sendInput := io.cmd.bits
        sendBeat := 0.U

        contextCmd(allocatePtr) := io.cmd.bits.cmd
        contextComplete(allocatePtr) := false.B
        for (subCore <- 0 until params.maxVecSubCore) {
            for (laneInSubCore <- 0 until params.subRegLaneWidth) {
                val lane = subCore * params.subRegLaneWidth + laneInSubCore
                contextFallback(allocatePtr)(lane) :=
                    io.cmd.bits.rfData(subCore).vrs1Data(laneInSubCore)
            }
        }
        allocatePtr := allocatePtr + 1.U
    }

    io.uramResp.ready := pendingResponseCount =/= 0.U
    private val responseFinishesContext = io.uramResp.fire &&
        (isSingleBeat(contextCmd(responsePtr).op) ||
            responseBeat === (params.lsuBeatCount - 1).U)
    when(io.uramResp.fire) {
        contextRespData(responsePtr)(responseBeat) := io.uramResp.bits.data
        when(responseFinishesContext) {
            contextComplete(responsePtr) := true.B
            responsePtr := responsePtr + 1.U
            responseBeat := 0.U
        }.otherwise {
            responseBeat := responseBeat + 1.U
        }
    }

    private val rfWriteDone = RegInit(VecInit(Seq.fill(params.maxVecSubCore)(false.B)))
    private val retireHeadValid = contextCount =/= 0.U && contextComplete(retirePtr)
    private val selectedCmd = contextCmd(retirePtr)
    private val responseBypassesHead = responseFinishesContext &&
        responsePtr === retirePtr && !contextComplete(retirePtr)
    private val writebackValid = (retireHeadValid || responseBypassesHead) &&
        !isStore(selectedCmd.op)
    private val selectedIsScalar = isScalarLoad(selectedCmd.op)
    private val selectedIsBroadcast = isBroadcast(selectedCmd.op)

    io.rfWriteInfo.valid := writebackValid && !selectedIsScalar
    io.rfWriteInfo.bits.threadId := selectedCmd.threadId
    io.rfWriteInfo.bits.variableId := selectedCmd.variableId
    io.rfWriteInfo.bits.addr := selectedCmd.rfWriteAddr

    private val selectedLoadData = Wire(Vec(params.laneWidth, UInt(32.W)))
    for (beat <- 0 until params.lsuBeatCount) {
        for (laneInBeat <- 0 until params.lsuBeatLaneWidth) {
            val lane = beat * params.lsuBeatLaneWidth + laneInBeat
            selectedLoadData(lane) := Mux(
                responseBypassesHead && responseBeat === beat.U,
                io.uramResp.bits.data(laneInBeat),
                contextRespData(retirePtr)(beat)(laneInBeat))
        }
    }
    private val selectedScalar = Cat(
        Mux(responseBypassesHead,
            io.uramResp.bits.data(1), contextRespData(retirePtr)(0)(1)),
        Mux(responseBypassesHead,
            io.uramResp.bits.data(0), contextRespData(retirePtr)(0)(0)))

    for (subCore <- 0 until params.maxVecSubCore) {
        io.rfWriteReq(subCore).valid := writebackValid && !selectedIsScalar &&
            !rfWriteDone(subCore)
        io.rfWriteReq(subCore).bits.addr := selectedCmd.rfWriteAddr
        for (laneInSubCore <- 0 until params.subRegLaneWidth) {
            val lane = subCore * params.subRegLaneWidth + laneInSubCore
            val fallback = contextFallback(retirePtr)(lane)
            val loadData = Mux(selectedCmd.mask(lane), selectedLoadData(lane), fallback)
            val broadcastData = Mux(selectedCmd.mask(lane), selectedScalar(31, 0), fallback)
            io.rfWriteReq(subCore).bits.data(laneInSubCore) :=
                Mux(selectedIsBroadcast, broadcastData, loadData)
        }
    }

    io.scalarWriteReq.valid := writebackValid && selectedIsScalar
    io.scalarWriteReq.bits.threadId := selectedCmd.threadId
    io.scalarWriteReq.bits.addr := selectedCmd.scalarWriteAddr
    io.scalarWriteReq.bits.data := selectedScalar

    private val rfFireMask = VecInit.tabulate(params.maxVecSubCore) { subCore =>
        io.rfWriteReq(subCore).fire
    }.asUInt
    private val nextRfDone = rfWriteDone.asUInt | rfFireMask
    private val writebackCompletes = writebackValid && Mux(
        selectedIsScalar, io.scalarWriteReq.fire, nextRfDone.andR)

    when(writebackCompletes) {
        rfWriteDone := VecInit(Seq.fill(params.maxVecSubCore)(false.B))
    }.elsewhen(writebackValid && !selectedIsScalar) {
        rfWriteDone := VecInit(nextRfDone.asBools)
    }

    private val storeRetires = (retireHeadValid || responseBypassesHead) &&
        isStore(selectedCmd.op)
    private val contextRetires = writebackCompletes || storeRetires
    private val issueRespValid = RegInit(false.B)
    private val issueRespBits = RegInit(0.U.asTypeOf(new VecGroupIssueResp(params)))
    io.issueResp.valid := issueRespValid
    io.issueResp.bits := issueRespBits
    issueRespValid := false.B

    when(contextRetires) {
        contextComplete(retirePtr) := false.B
        retirePtr := retirePtr + 1.U
        issueRespValid := true.B
        issueRespBits.threadId := selectedCmd.threadId
        issueRespBits.variableId := selectedCmd.variableId
        issueRespBits.isStore := isStore(selectedCmd.op)
    }

    when(io.cmd.fire =/= contextRetires) {
        contextCount := Mux(io.cmd.fire, contextCount + 1.U, contextCount - 1.U)
    }
    when(io.cmd.fire =/= responseFinishesContext) {
        pendingResponseCount := Mux(
            io.cmd.fire, pendingResponseCount + 1.U, pendingResponseCount - 1.U)
    }

    io.busy := sendActive || contextCount =/= 0.U || issueRespValid
}

class VecLSU(params: VecParams) extends Module {
    private val cmdFifoDepth = 4
    private val uramOutstandingDepth = 8

    val io = IO(new Bundle {
        val cmd = Flipped(Valid(new VecLSUInput(params)))
        val cmdCredit = Output(UInt(log2Ceil(cmdFifoDepth + 1).W))
        val rfWriteReq = Vec(params.maxVecSubCore,
            Decoupled(new SubRegfileWriteReq(params)))
        val rfWriteInfo = Valid(new VecLSURfWriteInfo(params))
        val scalarWriteReq = Decoupled(new VecGroupScalarWriteReq(params))
        val issueResp = Valid(new VecGroupIssueResp(params))
        val uramReq = Decoupled(new VecLSUUramReq(params))
        val uramResp = Flipped(Decoupled(new VecLSUUramResp(params)))
        val sparseReq = Decoupled(new VecLSUSparseReq(params))
        val sparseResp = Flipped(Decoupled(new VecLSUSparseResp(params)))
    })

    private def isUramOp(op: VecLSUOp.Type): Bool =
        op === VecLSUOp.uramLoad || op === VecLSUOp.uramStore ||
            op === VecLSUOp.uramScalarLoad || op === VecLSUOp.uramScalarStore ||
            op === VecLSUOp.uramBroadcast
    private def isSparseOp(op: VecLSUOp.Type): Bool =
        op === VecLSUOp.sparseLinearLoad || op === VecLSUOp.sparseLinearStore ||
            op === VecLSUOp.sparseScalarLoad || op === VecLSUOp.sparseScalarStore ||
            op === VecLSUOp.sparseBroadcast || op === VecLSUOp.sparseLoad ||
            op === VecLSUOp.sparseStore || op === VecLSUOp.sparseIntAdd ||
            op === VecLSUOp.sparseIntAnd || op === VecLSUOp.sparseIntOr ||
            op === VecLSUOp.sparseIntXor
    private def sparseBeatId(cmd: VecLSUCmd, beat: UInt): UInt =
        Cat(cmd.threadId, cmd.variableId, beat)
    private def sparseBeatMask(mask: UInt, beat: UInt): UInt =
        (mask >> (beat * params.sparseLaneWidth.U))(params.sparseLaneWidth - 1, 0)
    private def sparseBeatData(data: Vec[UInt], beat: UInt): Vec[UInt] = {
        val beatBits = params.sparseLaneWidth * 32
        val shifted = data.asUInt >> (beat * beatBits.U)
        shifted(beatBits - 1, 0).asTypeOf(Vec(params.sparseLaneWidth, UInt(32.W)))
    }
    private def sparseMemOp(op: VecLSUOp.Type): UInt = {
        val result = WireDefault(SparseMemOp.sm2v)
        when(op === VecLSUOp.sparseLinearStore ||
            op === VecLSUOp.sparseScalarStore || op === VecLSUOp.sparseStore) {
            result := SparseMemOp.v2sm
        }.elsewhen(op === VecLSUOp.sparseIntAdd) {
            result := SparseMemOp.intAdd
        }.elsewhen(op === VecLSUOp.sparseIntAnd) {
            result := SparseMemOp.intAnd
        }.elsewhen(op === VecLSUOp.sparseIntOr) {
            result := SparseMemOp.intOr
        }.elsewhen(op === VecLSUOp.sparseIntXor) {
            result := SparseMemOp.intXor
        }
        result
    }

    private val cmdQ = Module(new Queue(new VecLSUInput(params), cmdFifoDepth))
    private val cmdCredit = RegInit(cmdFifoDepth.U(log2Ceil(cmdFifoDepth + 1).W))
    private val cmdPush = io.cmd.valid && cmdQ.io.enq.ready
    private val cmdPop = cmdQ.io.deq.fire
    cmdQ.io.enq.valid := io.cmd.valid
    cmdQ.io.enq.bits := io.cmd.bits
    io.cmdCredit := cmdCredit
    when(cmdPush && !cmdPop) {
        cmdCredit := cmdCredit - 1.U
    }.elsewhen(!cmdPush && cmdPop) {
        cmdCredit := cmdCredit + 1.U
    }
    when(io.cmd.valid) {
        assert(cmdQ.io.enq.ready, "VecLSU cmd valid without available credit")
    }

    private val uramPipeline = Module(new VecLSUUramPipeline(
        params, uramOutstandingDepth))
    private val sIdle :: sSendSparse :: sWaitSparseResp :: sWriteRf :: Nil = Enum(4)
    private val state = RegInit(sIdle)
    private val active = Reg(new VecLSUInput(params))
    private val sendBeat = RegInit(0.U(params.lsuBeatIdWidth.W))
    private val sparseRespData = Reg(Vec(params.sparseBeatCount,
        Vec(params.sparseLaneWidth, UInt(32.W))))
    private val scalarData = Reg(UInt(64.W))
    private val rfWriteDone = RegInit(VecInit(Seq.fill(params.maxVecSubCore)(false.B)))
    private val legacyIssueRespValid = RegInit(false.B)
    private val legacyIssueRespBits = Reg(new VecGroupIssueResp(params))

    private val activeIsSparseLinearLoad = active.cmd.op === VecLSUOp.sparseLinearLoad
    private val activeIsSparseLinearStore = active.cmd.op === VecLSUOp.sparseLinearStore
    private val activeIsSparseScalarLoad = active.cmd.op === VecLSUOp.sparseScalarLoad
    private val activeIsSparseScalarStore = active.cmd.op === VecLSUOp.sparseScalarStore
    private val activeIsSparseBroadcast = active.cmd.op === VecLSUOp.sparseBroadcast
    private val activeIsScalarBroadcast = active.cmd.op === VecLSUOp.scalarBroadcast
    private val activeIsScalarMove = active.cmd.op === VecLSUOp.scalarMove
    private val activeIsSparseLoad = active.cmd.op === VecLSUOp.sparseLoad
    private val activeIsSparseStore = active.cmd.op === VecLSUOp.sparseStore
    private val activeIsSparseAtomic =
        active.cmd.op === VecLSUOp.sparseIntAdd ||
            active.cmd.op === VecLSUOp.sparseIntAnd ||
            active.cmd.op === VecLSUOp.sparseIntOr ||
            active.cmd.op === VecLSUOp.sparseIntXor
    private val activeIsSparse =
        activeIsSparseLinearLoad || activeIsSparseLinearStore ||
            activeIsSparseScalarLoad || activeIsSparseScalarStore ||
            activeIsSparseBroadcast || activeIsSparseLoad ||
            activeIsSparseStore || activeIsSparseAtomic
    private val activeSparseWritesRf =
        activeIsSparseLinearLoad || activeIsSparseLoad
    private val activeWritesScalar = activeIsSparseScalarLoad || activeIsScalarMove
    private val activeIsStore =
        activeIsSparseLinearStore || activeIsSparseScalarStore || activeIsSparseStore
    private val activeCompletesAsStore = activeIsStore || activeIsSparseAtomic
    private val activeIsSparseScalar =
        activeIsSparseScalarLoad || activeIsSparseScalarStore
    private val activeIsBroadcast = activeIsSparseBroadcast || activeIsScalarBroadcast

    private val vrs1Vec = Wire(Vec(params.laneWidth, UInt(32.W)))
    private val vrs2Vec = Wire(Vec(params.laneWidth, UInt(32.W)))
    for (subCore <- 0 until params.maxVecSubCore) {
        for (laneInSubCore <- 0 until params.subRegLaneWidth) {
            val lane = subCore * params.subRegLaneWidth + laneInSubCore
            vrs1Vec(lane) := active.rfData(subCore).vrs1Data(laneInSubCore)
            vrs2Vec(lane) := active.rfData(subCore).vrs2Data(laneInSubCore)
        }
    }
    io.rfWriteInfo := uramPipeline.io.rfWriteInfo
    private val sparseWritebackVec = Wire(Vec(params.laneWidth, UInt(32.W)))
    for (beat <- 0 until params.sparseBeatCount) {
        for (laneInBeat <- 0 until params.sparseLaneWidth) {
            sparseWritebackVec(beat * params.sparseLaneWidth + laneInBeat) :=
                sparseRespData(beat)(laneInBeat)
        }
    }

    private val headIsUram = isUramOp(cmdQ.io.deq.bits.cmd.op)
    private val headIsSparse = isSparseOp(cmdQ.io.deq.bits.cmd.op)
    private val headSparseCompletesAsStore =
        cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseLinearStore ||
            cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseScalarStore ||
            cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseStore ||
            cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseIntAdd ||
            cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseIntAnd ||
            cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseIntOr ||
            cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseIntXor
    private val headSparseNoOp =
        headIsSparse && headSparseCompletesAsStore && !cmdQ.io.deq.bits.cmd.mask.orR
    private val headSparseFirstBeatEmpty =
        !sparseBeatMask(cmdQ.io.deq.bits.cmd.mask, 0.U).orR
    private val headSparseStartBeat = Mux(
        headSparseCompletesAsStore && headSparseFirstBeatEmpty, 1.U, 0.U)
    uramPipeline.io.cmd.valid := state === sIdle && cmdQ.io.deq.valid && headIsUram
    uramPipeline.io.cmd.bits := cmdQ.io.deq.bits
    private val canStartLegacy = state === sIdle && !uramPipeline.io.busy
    cmdQ.io.deq.ready := Mux(headIsUram,
        state === sIdle && uramPipeline.io.cmd.ready,
        canStartLegacy && (!headIsSparse || headSparseNoOp || io.sparseReq.ready))

    io.uramReq.valid := uramPipeline.io.uramReq.valid
    io.uramReq.bits := uramPipeline.io.uramReq.bits
    uramPipeline.io.uramReq.ready := io.uramReq.ready
    uramPipeline.io.uramResp.valid := io.uramResp.valid
    uramPipeline.io.uramResp.bits := io.uramResp.bits
    io.uramResp.ready := uramPipeline.io.uramResp.ready

    for (subCore <- 0 until params.maxVecSubCore) {
        io.rfWriteReq(subCore).valid := uramPipeline.io.rfWriteReq(subCore).valid
        io.rfWriteReq(subCore).bits := uramPipeline.io.rfWriteReq(subCore).bits
        uramPipeline.io.rfWriteReq(subCore).ready := io.rfWriteReq(subCore).ready
    }
    io.scalarWriteReq.valid := uramPipeline.io.scalarWriteReq.valid
    io.scalarWriteReq.bits := uramPipeline.io.scalarWriteReq.bits
    uramPipeline.io.scalarWriteReq.ready := io.scalarWriteReq.ready

    io.issueResp.valid := uramPipeline.io.issueResp.valid || legacyIssueRespValid
    io.issueResp.bits := Mux(
        legacyIssueRespValid, legacyIssueRespBits, uramPipeline.io.issueResp.bits)
    assert(!(uramPipeline.io.issueResp.valid && legacyIssueRespValid),
        "legacy and URAM LSU completions collided")
    legacyIssueRespValid := false.B

    private val startSparse =
        canStartLegacy && cmdQ.io.deq.valid && headIsSparse && !headSparseNoOp
    private val sparseSendInput = Mux(startSparse, cmdQ.io.deq.bits, active)
    private val sparseSendBeat = Mux(startSparse, headSparseStartBeat, sendBeat)
    private val sparseSendIsScalar =
        sparseSendInput.cmd.op === VecLSUOp.sparseScalarLoad ||
            sparseSendInput.cmd.op === VecLSUOp.sparseScalarStore
    private val sparseSendIsBroadcast =
        sparseSendInput.cmd.op === VecLSUOp.sparseBroadcast
    private val sparseSendIsLinear =
        sparseSendInput.cmd.op === VecLSUOp.sparseLinearLoad ||
            sparseSendInput.cmd.op === VecLSUOp.sparseLinearStore
    private val sparseSendIsScalarStore =
        sparseSendInput.cmd.op === VecLSUOp.sparseScalarStore
    private val sparseSendVrs1 = Wire(Vec(params.laneWidth, UInt(32.W)))
    private val sparseSendVrs2 = Wire(Vec(params.laneWidth, UInt(32.W)))
    for (subCore <- 0 until params.maxVecSubCore) {
        for (laneInSubCore <- 0 until params.subRegLaneWidth) {
            val lane = subCore * params.subRegLaneWidth + laneInSubCore
            sparseSendVrs1(lane) :=
                sparseSendInput.rfData(subCore).vrs1Data(laneInSubCore)
            sparseSendVrs2(lane) :=
                sparseSendInput.rfData(subCore).vrs2Data(laneInSubCore)
        }
    }

    io.sparseReq.valid := startSparse || state === sSendSparse
    io.sparseReq.bits.id := sparseBeatId(sparseSendInput.cmd, sparseSendBeat)
    io.sparseReq.bits.req.baseAddr :=
        sparseSendInput.cmd.base(params.sparsememAddrBits - 1, 0)
    io.sparseReq.bits.req.op := sparseMemOp(sparseSendInput.cmd.op)
    io.sparseReq.bits.req.mask := Mux(sparseSendIsScalar,
        3.U(params.sparseLaneWidth.W),
        Mux(sparseSendIsBroadcast,
            1.U(params.sparseLaneWidth.W),
            sparseBeatMask(sparseSendInput.cmd.mask, sparseSendBeat)))
    io.sparseReq.bits.req.inData := sparseBeatData(sparseSendVrs1, sparseSendBeat)
    when(sparseSendIsScalarStore) {
        io.sparseReq.bits.req.inData := 0.U.asTypeOf(io.sparseReq.bits.req.inData)
        io.sparseReq.bits.req.inData(0) := sparseSendInput.cmd.scalar(31, 0)
        io.sparseReq.bits.req.inData(1) := sparseSendInput.cmd.scalar(63, 32)
    }

    private val sparseSendOffsets = sparseBeatData(sparseSendVrs2, sparseSendBeat)
    for (lane <- 0 until params.sparseLaneWidth) {
        val linearLane = sparseSendBeat * params.sparseLaneWidth.U + lane.U
        val linearOffset = linearLane * params.sparseWordBytes.U
        io.sparseReq.bits.req.offset(lane) := Mux(
            sparseSendIsBroadcast,
            0.U,
            Mux(sparseSendIsScalar || sparseSendIsLinear,
                linearOffset.pad(params.sparsememAddrBits),
                sparseSendOffsets(lane)(params.sparsememAddrBits - 1, 0)))
    }
    io.sparseResp.ready := false.B

    private def completeLegacy(cmd: VecLSUCmd, isStore: Bool): Unit = {
        legacyIssueRespValid := true.B
        legacyIssueRespBits.threadId := cmd.threadId
        legacyIssueRespBits.variableId := cmd.variableId
        legacyIssueRespBits.isStore := isStore
    }

    when(cmdQ.io.deq.fire && !headIsUram) {
        active := cmdQ.io.deq.bits
        sendBeat := 0.U
        rfWriteDone := VecInit(Seq.fill(params.maxVecSubCore)(false.B))
        when(headSparseNoOp) {
            completeLegacy(cmdQ.io.deq.bits.cmd, true.B)
            state := sIdle
        }.elsewhen(headIsSparse) {
            sendBeat := headSparseStartBeat
            state := sWaitSparseResp
        }.elsewhen(cmdQ.io.deq.bits.cmd.op === VecLSUOp.scalarBroadcast ||
            cmdQ.io.deq.bits.cmd.op === VecLSUOp.scalarMove) {
            state := sWriteRf
        }.otherwise {
            completeLegacy(cmdQ.io.deq.bits.cmd, false.B)
            state := sIdle
        }
    }

    switch(state) {
        is(sSendSparse) {
            when(io.sparseReq.fire) {
                state := sWaitSparseResp
            }
        }

        is(sWaitSparseResp) {
            io.sparseResp.ready := true.B
            when(io.sparseResp.fire) {
                assert(io.sparseResp.bits.id === sparseBeatId(active.cmd, sendBeat),
                    "SparseMem response ID does not match the outstanding beat")
                when(activeIsSparseBroadcast) {
                    scalarData := io.sparseResp.bits.outData(0).pad(64)
                    state := sWriteRf
                }.elsewhen(activeIsSparseScalarLoad) {
                    scalarData := Cat(
                        io.sparseResp.bits.outData(1), io.sparseResp.bits.outData(0))
                    state := sWriteRf
                }.elsewhen(activeIsSparseScalarStore) {
                    completeLegacy(active.cmd, true.B)
                    state := sIdle
                }.otherwise {
                    val sparseBeat = sendBeat(params.sparseBeatIdWidth - 1, 0)
                    when(activeSparseWritesRf) {
                        sparseRespData(sparseBeat) := io.sparseResp.bits.outData
                    }
                    when(sendBeat === (params.sparseBeatCount - 1).U) {
                        when(activeSparseWritesRf) {
                            state := sWriteRf
                        }.otherwise {
                            completeLegacy(active.cmd, activeCompletesAsStore)
                            state := sIdle
                        }
                    }.otherwise {
                        val nextBeat = sendBeat + 1.U
                        val nextBeatEmpty =
                            !sparseBeatMask(active.cmd.mask, nextBeat).orR
                        when(activeCompletesAsStore && nextBeatEmpty) {
                            completeLegacy(active.cmd, true.B)
                            state := sIdle
                        }.otherwise {
                            sendBeat := nextBeat
                            state := sSendSparse
                        }
                    }
                }
            }
        }

        is(sWriteRf) {
            assert(!uramPipeline.io.busy,
                "legacy LSU writeback overlapped a URAM outstanding context")
            when(activeWritesScalar) {
                uramPipeline.io.scalarWriteReq.ready := false.B
                io.scalarWriteReq.valid := true.B
                io.scalarWriteReq.bits.threadId := active.cmd.threadId
                io.scalarWriteReq.bits.addr := active.cmd.scalarWriteAddr
                io.scalarWriteReq.bits.data := Mux(
                    activeIsScalarMove, active.cmd.scalar, scalarData)
                when(io.scalarWriteReq.fire) {
                    completeLegacy(active.cmd, false.B)
                    state := sIdle
                }
            }.otherwise {
                io.rfWriteInfo.valid := true.B
                io.rfWriteInfo.bits.threadId := active.cmd.threadId
                io.rfWriteInfo.bits.variableId := active.cmd.variableId
                io.rfWriteInfo.bits.addr := active.cmd.rfWriteAddr
                for (subCore <- 0 until params.maxVecSubCore) {
                    uramPipeline.io.rfWriteReq(subCore).ready := false.B
                    io.rfWriteReq(subCore).valid := !rfWriteDone(subCore)
                    io.rfWriteReq(subCore).bits.addr := active.cmd.rfWriteAddr
                    for (laneInSubCore <- 0 until params.subRegLaneWidth) {
                        val lane = subCore * params.subRegLaneWidth + laneInSubCore
                        val scalar = Mux(activeIsScalarBroadcast,
                            active.cmd.scalar(31, 0), scalarData(31, 0))
                        val memoryData = Mux(
                            activeSparseWritesRf, sparseWritebackVec(lane), vrs1Vec(lane))
                        io.rfWriteReq(subCore).bits.data(laneInSubCore) := Mux(
                            activeIsBroadcast,
                            Mux(active.cmd.mask(lane), scalar, vrs1Vec(lane)),
                            memoryData)
                    }
                    when(io.rfWriteReq(subCore).fire) {
                        rfWriteDone(subCore) := true.B
                    }
                }

                val rfFireMask = VecInit.tabulate(params.maxVecSubCore) { subCore =>
                    io.rfWriteReq(subCore).fire
                }.asUInt
                when((rfWriteDone.asUInt | rfFireMask).andR) {
                    completeLegacy(active.cmd, false.B)
                    state := sIdle
                }
            }
        }
    }
}
