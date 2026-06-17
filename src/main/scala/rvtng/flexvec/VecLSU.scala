package rvtng.flexvec

import chisel3._
import chisel3.util._

class VecSubCoreReadReq(params: VecParams) extends Bundle {
    val vrs1Addr = UInt((params.log2MaxThreadCount + params.log2VecRegCount).W)
    val vrs1Valid = Bool()
    val vrs2Addr = UInt((params.log2MaxThreadCount + params.log2VecRegCount).W)
    val vrs2Valid = Bool()
    val hasAddr = Bool()
    val addrFromVrs2 = Bool()
    val hasData = Bool()
    val dataFromVrs2 = Bool()
}

class VecSubCoreReadResp(params: VecParams) extends Bundle {
    val hasAddr = Bool()
    val addr = Vec(params.subRegLaneWidth, UInt(32.W))
    val hasData = Bool()
    val data = Vec(params.subRegLaneWidth, UInt(32.W))
}

class VecSubCoreWriteReq(params: VecParams) extends Bundle {
    val subCore = UInt(params.log2MaxVecSubCore.W)
    val write = new SubRegfileWriteReq(params)
}

class VecLSUCmd(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val variableId = UInt(math.max(1, log2Ceil(params.vecWriteQueueTrackDepth)).W)
    val subCore = UInt(params.log2MaxVecSubCore.W)
    val writeAddr = UInt((params.log2MaxThreadCount + params.log2VecRegCount).W)
    val baseAddr = UInt(params.sparsememAddrBits.W)
    val mask = UInt(params.laneWidth.W)
    val sparseOp = UInt(6.W)
    val needsAddr = Bool()
    val needsData = Bool()
    val writesVec = Bool()
    val toSparse = Bool()
}

class VecLSUUramReq(params: VecParams) extends Bundle {
    val id = UInt(params.lsuIdWidth.W)
    val isWrite = Bool()
    val address = UInt(params.uramAddrBits.W)
    val mask = UInt(params.subRegLaneWidth.W)
    val data = Vec(params.subRegLaneWidth, UInt(32.W))
}

class VecLSUUramResp(params: VecParams) extends Bundle {
    val id = UInt(params.lsuIdWidth.W)
    val data = Vec(params.subRegLaneWidth, UInt(32.W))
}

class VecLSUSparseReq(params: VecParams) extends Bundle {
    val id = UInt(params.lsuIdWidth.W)
    val req = new SparseMemReq(params)
}

class VecLSUSparseResp(params: VecParams) extends Bundle {
    val id = UInt(params.lsuIdWidth.W)
    val outData = Vec(params.laneWidth, UInt(32.W))
}

class VecLSURoute(params: VecParams) extends Bundle {
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    val variableId = UInt(math.max(1, log2Ceil(params.vecWriteQueueTrackDepth)).W)
    val subCore = UInt(params.log2MaxVecSubCore.W)
    val writeAddr = UInt((params.log2MaxThreadCount + params.log2VecRegCount).W)
    val writesVec = Bool()
}

class VecLSU(params: VecParams) extends Module {
    private val dataDepth = 8
    private val addrDepth = 4

    val io = IO(new Bundle {
        val cmd = Flipped(Decoupled(new VecLSUCmd(params)))
        val rfReadResp = Vec(params.maxVecSubCore, Flipped(Decoupled(new VecSubCoreReadResp(params))))
        val rfWrite = Decoupled(new VecSubCoreWriteReq(params))
        val issueResp = Valid(new VecGroupIssueResp(params))

        val hasDataCredit = Output(Bool())
        val hasAddrCredit = Output(Bool())

        val uramReq = Decoupled(new VecLSUUramReq(params))
        val uramResp = Flipped(Decoupled(new VecLSUUramResp(params)))
        val sparseReq = Decoupled(new VecLSUSparseReq(params))
        val sparseResp = Flipped(Decoupled(new VecLSUSparseResp(params)))
    })

    private val cmdQ = Module(new Queue(new VecLSUCmd(params), 8))
    private val dataQ = Module(new Queue(Vec(params.subRegLaneWidth, UInt(32.W)), dataDepth))
    private val addrQ = Module(new Queue(Vec(params.subRegLaneWidth, UInt(32.W)), addrDepth))
    private val dataCredits = RegInit(dataDepth.U(log2Ceil(dataDepth + 1).W))
    private val addrCredits = RegInit(addrDepth.U(log2Ceil(addrDepth + 1).W))

    io.hasDataCredit := dataCredits =/= 0.U
    io.hasAddrCredit := addrCredits =/= 0.U
    private val hasNeededCredits =
        (!io.cmd.bits.needsData || io.hasDataCredit) &&
        (!io.cmd.bits.needsAddr || io.hasAddrCredit)
    io.cmd.ready := cmdQ.io.enq.ready && hasNeededCredits
    cmdQ.io.enq.valid := io.cmd.valid && hasNeededCredits
    cmdQ.io.enq.bits := io.cmd.bits

    private val rfValid = VecInit(io.rfReadResp.map(_.valid))
    private val rfSelOH = PriorityEncoderOH(rfValid)
    private val rfSel = OHToUInt(rfSelOH)
    private val rfResp = Mux1H(rfSelOH, io.rfReadResp.map(_.bits))
    private val rfNeedsDataSlot = rfResp.hasData
    private val rfNeedsAddrSlot = rfResp.hasAddr
    private val rfCanAccept =
        (!rfNeedsDataSlot || dataQ.io.enq.ready) &&
        (!rfNeedsAddrSlot || addrQ.io.enq.ready)
    for (i <- 0 until params.maxVecSubCore) {
        io.rfReadResp(i).ready := rfSelOH(i) && rfCanAccept
    }
    dataQ.io.enq.valid := rfValid.asUInt.orR && rfCanAccept && rfNeedsDataSlot
    dataQ.io.enq.bits := rfResp.data
    addrQ.io.enq.valid := rfValid.asUInt.orR && rfCanAccept && rfNeedsAddrSlot
    addrQ.io.enq.bits := rfResp.addr
    assert(PopCount(rfValid) <= 1.U, "VecLSU expects at most one SubCore RF response per cycle")

    private def cmdId(cmd: VecLSUCmd): UInt =
        Cat(cmd.threadId, cmd.variableId)

    private val routeTable = Reg(Vec(params.maxThreadCount * params.vecWriteQueueTrackDepth, new VecLSURoute(params)))
    private val cmd = cmdQ.io.deq.bits
    private val cmdValid = cmdQ.io.deq.valid
    private val addrReady = !cmd.needsAddr || addrQ.io.deq.valid
    private val dataReady = !cmd.needsData || dataQ.io.deq.valid
    private val memReqValid = cmdValid && addrReady && dataReady
    private val addrData = addrQ.io.deq.bits
    private val writeData = dataQ.io.deq.bits
    private val reqAddress = Mux(cmd.needsAddr, cmd.baseAddr + addrData(0)(params.sparsememAddrBits - 1, 0), cmd.baseAddr)
    private val reqId = cmdId(cmd)

    io.uramReq.valid := memReqValid && !cmd.toSparse
    io.uramReq.bits.id := reqId
    io.uramReq.bits.isWrite := !cmd.writesVec
    io.uramReq.bits.address := reqAddress(params.uramAddrBits - 1, 0)
    io.uramReq.bits.mask := cmd.mask(params.subRegLaneWidth - 1, 0)
    io.uramReq.bits.data := writeData

    io.sparseReq.valid := memReqValid && cmd.toSparse
    io.sparseReq.bits.id := reqId
    io.sparseReq.bits.req.baseAddr := cmd.baseAddr
    io.sparseReq.bits.req.op := cmd.sparseOp
    io.sparseReq.bits.req.mask := cmd.mask
    io.sparseReq.bits.req.offset := VecInit.tabulate(params.laneWidth) { i =>
        if (i < params.subRegLaneWidth) addrData(i)(params.sparsememAddrBits - 1, 0) else 0.U
    }
    io.sparseReq.bits.req.inData := VecInit.tabulate(params.laneWidth) { i =>
        if (i < params.subRegLaneWidth) writeData(i) else 0.U
    }

    private val memReqFire = Mux(cmd.toSparse, io.sparseReq.fire, io.uramReq.fire)
    cmdQ.io.deq.ready := memReqFire
    addrQ.io.deq.ready := memReqFire && cmd.needsAddr
    dataQ.io.deq.ready := memReqFire && cmd.needsData
    when(memReqFire) {
        val route = Wire(new VecLSURoute(params))
        route.threadId := cmd.threadId
        route.variableId := cmd.variableId
        route.subCore := cmd.subCore
        route.writeAddr := cmd.writeAddr
        route.writesVec := cmd.writesVec
        routeTable(reqId) := route
    }

    dataCredits := dataCredits +
        dataQ.io.deq.fire.asUInt -
        (io.cmd.fire && io.cmd.bits.needsData).asUInt
    addrCredits := addrCredits +
        addrQ.io.deq.fire.asUInt -
        (io.cmd.fire && io.cmd.bits.needsAddr).asUInt

    private val uramRespRoute = routeTable(io.uramResp.bits.id)
    private val sparseRespRoute = routeTable(io.sparseResp.bits.id)
    private val takeUram = io.uramResp.valid
    private val respRoute = Mux(takeUram, uramRespRoute, sparseRespRoute)
    private val respValid = io.uramResp.valid || io.sparseResp.valid
    private val respData = Wire(Vec(params.subRegLaneWidth, UInt(32.W)))
    respData := Mux(takeUram,
        io.uramResp.bits.data,
        VecInit.tabulate(params.subRegLaneWidth)(i => io.sparseResp.bits.outData(i))
    )

    io.rfWrite.valid := respValid && respRoute.writesVec
    io.rfWrite.bits.subCore := respRoute.subCore
    io.rfWrite.bits.write.addr := respRoute.writeAddr
    io.rfWrite.bits.write.data := respData

    private val respCanCommit = respValid && (!respRoute.writesVec || io.rfWrite.fire)
    io.issueResp.valid := respCanCommit
    io.issueResp.bits.threadId := respRoute.threadId
    io.issueResp.bits.variableId := respRoute.variableId

    io.uramResp.ready := takeUram && (!uramRespRoute.writesVec || io.rfWrite.ready)
    io.sparseResp.ready := !takeUram && io.sparseResp.valid && (!sparseRespRoute.writesVec || io.rfWrite.ready)
}
