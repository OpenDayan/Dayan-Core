package rvtng.flexvec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.experimental.hierarchy.{instantiable, public}
import chisel3.util._
import rvtng.fpmath.vec.{CvtLatency, PipelinedF32AddSubUnit, PipelinedF32MulUnit, PipelinedFloatConvertLane}
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}
import rvtng.utils.{InstScoreboard, RVTPerfEvent, RVTPerfPlacer, URAMRange}
import rvtng.neouram.{URAMAccessChecker, URAMChannelParms, URAMIf, URAMParms, URAMReq}
import xs.utils.mbist.MbistPipeline
import xs.utils.sram.SramCtrlBundle
import xs.utils.sram.SramHelper

class FlexVecUramCheckRequest(params: URAMChannelParms) extends Bundle {
  val request = new URAMReq(params)
  val range = new URAMRange
}

object FlexVecTiming {
  // SubRegisterFile accepts a request in cycle 0 and raises readResp.valid in
  // cycle 4. VecGroupCtrl and VecGroupThreadController must use one contract.
  val subCoreRfReadLatency = 4
  val maxVectorIssueDelay = 2

  // Cycles from VecALU.io.req.valid to the group's registered result valid.
  def muxMinMaxResultLatency(ratio: Int): Int = ratio + 1
  def fpAddSubResultLatency(ratio: Int): Int = ratio + PipelinedF32AddSubUnit.latency + 1
  def multiplyResultLatency(ratio: Int): Int = ratio + PipelinedF32MulUnit.latency + 1
  def integerResultLatency(ratio: Int): Int = ratio + 1
  val compareReservationLatency = 1
  def sfuResultLatency(ratio: Int): Int =
    ratio + rvtng.sfu.SFUConfig.totalLatency(singleCycle = false) + 1
  def eruResultLatency(ratio: Int): Int =
    ratio + rvtng.utils.DayanFastERU.Latency + 1
  def laneConvertResultLatency(ratio: Int): Int =
    ratio + PipelinedFloatConvertLane.latency + 1
  def convertResultLatency(ratio: Int): Int = math.max(
    laneConvertResultLatency(ratio),
    CvtLatency.BF16ToMXFP8
  )
  // ButterflyNet inserts one register after every three switch layers.
  def shuffleResultLatency(laneWidth: Int): Int = log2Ceil(laneWidth) / 3

  def aluResultLatencies(params: VecParams): Map[Int, Int] = Map(
    FlexVecALUGroup.MuxMinMaxCompareId -> muxMinMaxResultLatency(params.muxMinMaxRatio),
    FlexVecALUGroup.FPAddSubId -> fpAddSubResultLatency(params.fpAddSubRatio),
    FlexVecALUGroup.MultiplyId -> multiplyResultLatency(params.multiplyRatio),
    FlexVecALUGroup.IntegerId -> integerResultLatency(params.integerRatio),
    FlexVecALUGroup.SFUId -> sfuResultLatency(params.sfuRatio),
    FlexVecALUGroup.ConvertId -> convertResultLatency(params.convertRatio),
    FlexVecALUGroup.ERUId -> eruResultLatency(params.eruRatio)
  )

  def schedulerFixedLatencies(params: VecParams): Seq[Int] = Seq(
    shuffleResultLatency(params.laneWidth),
    integerResultLatency(params.integerRatio),
    fpAddSubResultLatency(params.fpAddSubRatio),
    multiplyResultLatency(params.multiplyRatio),
    muxMinMaxResultLatency(params.muxMinMaxRatio),
    compareReservationLatency,
    sfuResultLatency(params.sfuRatio),
    convertResultLatency(params.convertRatio),
    eruResultLatency(params.eruRatio)
  )

  def requireSchedulerCompatible(params: VecParams): Unit = {
    // Compare completion is acknowledged by its actual scalar-RF writeback.
    // Its non-zero value is only a scheduling tag for ALU-group reservation.
    require(schedulerFixedLatencies(params).forall(latency => latency > 0 && latency < 256),
      "FlexVec scheduler fixed latencies must be between 1 and 255 cycles")
  }
}

case class VecParams(
                    aluGroupCount: Int = 7,
                    muxMinMaxRatio: Int = 1,
                    fpAddSubRatio: Int = 2,
                    multiplyRatio: Int = 2,
                    integerRatio: Int = 2,
                    sfuRatio: Int = 8,
                    convertRatio: Int = 1,
                    eruRatio: Int = 2,

                    maxInstCount: Int = 512,//VecInstQueue 最多能缓存多少条向量指令。
                    maxInflightBlock: Int = 4, // vFork 最多同时跟踪的在途 block 数量。
                    maxThreadCount: Int = 8, // 每个 VecGroup 最多同时 8 个并行线程
                    maxVecGroup: Int = 2, // 两个 VecGroup
                    maxVecSubCore:  Int = 4, // 每个 VecGroup 内四个 VecSubCore
                    laneWidth: Int = 64,
                    uramParms: URAMParms = URAMParms(),
                    instQueueBank: Int = 2,

                    subRegLaneWidth: Int = 16,
                    vecRegCount: Int = 32,
                    subRegBankCount: Int = 4,
                    // nbWritePortCount: Int = 2,

                    sparsememAddrBits: Int = 32,
                    sparseBankCount: Int = 32,
                    sparseEntriesPerBank: Int = 64,
                    sparseWordBytes: Int = 4,
                    sparseOutstandingDepth: Int = 4,

                    // Fixed-latency dependency slots per logical write queue.
                    vecFixedWriteTrackDepth: Int = 4,
                    // Variable-latency CAM slots shared by both write queues.
                    vecVariableWriteTrackDepth: Int = 2,
                    lsuOutstandingDepth: Int = 8,
                    lsuPortBytes: Int = 128,
                    ) {
  def log2MaxInstCount = log2Ceil(maxInstCount)
  def log2MaxThreadCount = log2Ceil(maxThreadCount)
  def totalThreadCount = maxVecGroup * maxThreadCount
  
  def sparseLaneWidth = laneWidth / 2
  def sparseBeatCount = 2
  def log2SparseBeatCount = math.max(1, log2Ceil(sparseBeatCount))
  def sparseBeatIdWidth = log2SparseBeatCount

  def lsuBeatLaneWidth = lsuPortBytes / 4
  def lsuBeatCount = laneWidth / lsuBeatLaneWidth
  def log2LsuBeatCount = math.max(1, log2Ceil(lsuBeatCount))
  def lsuBeatIdWidth = math.max(log2LsuBeatCount, sparseBeatIdWidth)
  def vecVariableIdWidth = math.max(1, log2Ceil(vecVariableWriteTrackDepth))
  def vecWriteTrackRemainingWidth = math.max(1, log2Ceil(
    FlexVecTiming.schedulerFixedLatencies(this).max +
      FlexVecTiming.subCoreRfReadLatency + FlexVecTiming.maxVectorIssueDelay + 1))
  def lsuCmdIdWidth = log2MaxThreadCount + vecVariableIdWidth
  def lsuIdWidth = lsuCmdIdWidth + lsuBeatIdWidth
  def uramChannelBytes = uramParms.uramWord
  def uramChannelLaneWidth = uramChannelBytes / 4
  def uramChannelsPerGroup = lsuPortBytes / uramChannelBytes
  def uramAddrBits = uramParms.addrWidth
  def log2MaxVecSubCore = math.max(1, log2Ceil(maxVecSubCore))

  def log2VecRegCount = log2Ceil(vecRegCount)
  def vecShuffleLatency = FlexVecTiming.shuffleResultLatency(laneWidth)
  def vecIntLatency = FlexVecTiming.integerResultLatency(integerRatio)
  def vecFpLatency = FlexVecTiming.fpAddSubResultLatency(fpAddSubRatio)
  def vecMultiplyLatency = FlexVecTiming.multiplyResultLatency(multiplyRatio)
  def vecMuxLatency = FlexVecTiming.muxMinMaxResultLatency(muxMinMaxRatio)
  def vecCmpLatency = FlexVecTiming.compareReservationLatency
  def vecEruLatency = FlexVecTiming.eruResultLatency(eruRatio)
  def subRegEntriesPerThreadPerBank = vecRegCount / subRegBankCount
  def subRegBankDepth = maxThreadCount * subRegEntriesPerThreadPerBank


  require(muxMinMaxRatio > 0)
  require(fpAddSubRatio > 0)
  require(multiplyRatio > 0)
  require(integerRatio > 0)
  require(sfuRatio > 0)
  require(convertRatio > 0)
  require(eruRatio > 0)
  require(maxVecGroup > 0)
  require(maxVecSubCore > 0)
  require(vecFixedWriteTrackDepth > 0 && vecFixedWriteTrackDepth <= 16,
    "FlexVec fixed write tracking depth must be between 1 and 16")
  require(vecVariableWriteTrackDepth > 0,
    "FlexVec variable write tracking depth must be positive")
  require(isPow2(laneWidth), "FlexVec shuffle requires a power-of-two lane width")
  require(laneWidth % 2 == 0, "FlexVec sparse memory requires an even lane width")
  require(laneWidth <= 64,
    "FlexVec scalar masks and compare results currently support at most 64 lanes")
  require(vecRegCount == 32,
    "FlexVec instruction encoding requires exactly 32 vector registers")
  require(laneWidth == maxVecSubCore * subRegLaneWidth,
    "FlexVec lane width must equal maxVecSubCore * subRegLaneWidth")

  require(subRegLaneWidth % muxMinMaxRatio == 0)
  require(subRegLaneWidth % fpAddSubRatio == 0)
  require(subRegLaneWidth % multiplyRatio == 0)
  require(subRegLaneWidth % integerRatio == 0)
  require(subRegLaneWidth % sfuRatio == 0)
  require(subRegLaneWidth % convertRatio == 0)
  require(subRegLaneWidth % eruRatio == 0)
  require(uramParms.uramWord == 32,
    "FlexVec URAM channels must use 32-byte words")
  require(lsuPortBytes >= uramChannelBytes && lsuPortBytes % uramChannelBytes == 0,
    "FlexVec LSU width must contain an integer number of URAM channels")
  require(laneWidth * 4 % lsuPortBytes == 0,
    "FlexVec LSU URAM beats must cover one complete vector")
}

@instantiable
class FlexVecTop(params: VecParams) extends Module {
  require(params.maxVecGroup > 0, "FlexVecTop needs at least one VecGroup")
  require(params.maxVecGroup <= RVTPerfEvent.VecGroupCount,
    s"FlexVec PMU supports at most ${RVTPerfEvent.VecGroupCount} groups")

  private val countWidth = params.log2MaxInstCount + 1
  private val groupIdxWidth = math.max(1, log2Ceil(params.maxVecGroup))
  private val uramChannelParams = URAMChannelParms(
    portCount = params.uramChannelsPerGroup,
    portBytes = params.uramChannelBytes,
    uramParams = params.uramParms,
    readable = true,
    writeable = true,
    idWidth = params.lsuIdWidth,
    fifoSize = 16,
    earlyDeallocate = true
  )

  @public val io = IO(new Bundle {
    val instReq = Flipped(Decoupled(new TensorInst()))
    val instResp = Decoupled(new TensorResp())
    val sbComp = Decoupled(new ScoreboardComp())
    val uramIfs = MixedVec(Seq.fill(params.maxVecGroup)(new URAMIf(uramChannelParams)))
  })

  private val dispatch = Module(new VecInstDispatch(params))
  private val instQueue = Module(new VecInstQueue(params))
  // MbistPipeline.PlaceMbistPipeline(3, "VecMisc", true)
  val vecMiscRamctl = Wire(new SramCtrlBundle)
  vecMiscRamctl := DontCare
  SramHelper.genSramCtrlBundleTop() := vecMiscRamctl
  private val vfork = Module(new VecVFork(params))
  private val sparseMem = Module(new SparseMem(params))
  // MbistPipeline.PlaceMbistPipeline(3, "VecSparse", true)
  val vecSparseRamctl = Wire(new SramCtrlBundle)
  vecSparseRamctl := DontCare
  SramHelper.genSramCtrlBundleTop() := vecSparseRamctl
  private val scoreboard = Module(new InstScoreboard(params.maxInflightBlock + 1))
  val vecGroupRamctls = Wire(Vec(params.maxVecGroup, new SramCtrlBundle))
  vecGroupRamctls := DontCare
  private val groups = Seq.tabulate(params.maxVecGroup){iter =>
    val m = Module(new VecGroup(params, iter))
    SramHelper.genSramCtrlBundleTop() := vecGroupRamctls(iter)
    m
  }
  groups.zipWithIndex.foreach { case (group, groupId) =>
    group.io.schedulePerf.namedEvents.foreach { case (suffix, event) =>
      RVTPerfPlacer(RVTPerfEvent.vecGroupScheduleName(groupId, suffix), event)
    }
    group.io.aluConflictPerf.namedEvents.foreach { case (suffix, event) =>
      RVTPerfPlacer(RVTPerfEvent.vecGroupAluConflictName(groupId, suffix), event)
    }
  }
  // for (g <- 0 until params.maxVecGroup) {
  //   groups(g).io.groupId := g.U
  // }
  SramHelper.sramCtrlQueue.enqueue(vecMiscRamctl)
  SramHelper.sramCtrlQueue.enqueue(vecSparseRamctl)
  vecGroupRamctls.foreach(ramctl => SramHelper.sramCtrlQueue.enqueue(ramctl))

  dispatch.io.instReq <> io.instReq
  instQueue.io.instReq <> dispatch.io.instQEnq
  dispatch.io.sbReq <> scoreboard.io.instReq

  dispatch.io.vForkReq.ready := vfork.io.req.ready && !scoreboard.io.instStall
  vfork.io.req.valid := dispatch.io.vForkReq.valid && !scoreboard.io.instStall
  vfork.io.req.bits := dispatch.io.vForkReq.bits

  scoreboard.io.instIssue := dispatch.io.vForkReq.fire
  scoreboard.io.instCommit := vfork.io.commit.fire
  scoreboard.io.sbComp <> io.sbComp

  private val instRespArb = Module(new RRArbiter(new TensorResp, 2, initLastGrant = true))
  instRespArb.io.in(0) <> dispatch.io.instResp
  instRespArb.io.in(1) <> scoreboard.io.instResp
  io.instResp <> instRespArb.io.out

  private val commitQ = Module(new Queue(UInt(countWidth.W), params.maxInflightBlock + 1))
  commitQ.io.enq <> vfork.io.commit
  dispatch.io.vForkCommit <> commitQ.io.deq

  private val groupTaskReady = VecInit(groups.map(_.io.taskIn.ready))
  private val groupTaskReadyBits = groupTaskReady.asUInt
  private val groupTaskPtr = RegInit(0.U(groupIdxWidth.W))
  private val groupTaskSelOH = Wire(UInt(params.maxVecGroup.W))
  groupTaskSelOH := MuxLookup(groupTaskPtr, 0.U(params.maxVecGroup.W))(
    (0 until params.maxVecGroup).map { start =>
      val orderedGroups = (0 until params.maxVecGroup).map(offset => (start + offset) % params.maxVecGroup)
      val orderedReady = VecInit(orderedGroups.map(g => groupTaskReady(g))).asUInt
      val orderedSelOH = PriorityEncoderOH(orderedReady)
      val selOH = Wire(UInt(params.maxVecGroup.W))
      selOH := 0.U
      for (pos <- 0 until params.maxVecGroup) {
        when(orderedSelOH(pos)) {
          selOH := UIntToOH(orderedGroups(pos).U, params.maxVecGroup)
        }
      }
      start.U -> selOH
    }
  )
  for (g <- 0 until params.maxVecGroup) {
    groups(g).io.taskIn.valid := vfork.io.taskReq.valid && groupTaskSelOH(g)
    groups(g).io.taskIn.bits := vfork.io.taskReq.bits
  }
  vfork.io.taskReq.ready := (groupTaskSelOH & groupTaskReadyBits).orR
  when(vfork.io.taskReq.fire) {
    val chosen = OHToUInt(groupTaskSelOH)
    groupTaskPtr := Mux(chosen === (params.maxVecGroup - 1).U, 0.U, chosen + 1.U)
  }

  private val taskRespArb = Module(new RRArbiter(new VecVForkTaskResp(params), params.maxVecGroup, initLastGrant = true))
  for (g <- 0 until params.maxVecGroup) {
    taskRespArb.io.in(g) <> groups(g).io.taskResp
  }
  vfork.io.taskResp <> taskRespArb.io.out

  for (g <- 0 until params.maxVecGroup) {
    for (t <- 0 until params.maxThreadCount) {
      instQueue.io.req(g * params.maxThreadCount + t) <> groups(g).io.instReq(t)
    }
    groups(g).io.instResp := instQueue.io.resp
  }

  private val issueRespQueues = Seq.fill(params.maxVecGroup)(
    Module(new Queue(Valid(new VecGroupIssueResp(params)), 2, pipe = true, flow = false))
  )
  for (g <- 0 until params.maxVecGroup) {
    val externalIssueNeedsResp = groups(g).io.issueReq.bits.variableLatency
    val acceptsExternalIssue = groups(g).io.issueReq.fire
    groups(g).io.issueReq.ready := !externalIssueNeedsResp || issueRespQueues(g).io.enq.ready
    issueRespQueues(g).io.enq.valid := acceptsExternalIssue && externalIssueNeedsResp
    issueRespQueues(g).io.enq.bits.valid := true.B
    issueRespQueues(g).io.enq.bits.bits.threadId := groups(g).io.issueReq.bits.threadId
    issueRespQueues(g).io.enq.bits.bits.variableId := groups(g).io.issueReq.bits.variableId
    issueRespQueues(g).io.enq.bits.bits.isStore := false.B
    issueRespQueues(g).io.deq.ready := true.B
    groups(g).io.issueResp.valid := issueRespQueues(g).io.deq.valid && issueRespQueues(g).io.deq.bits.valid
    groups(g).io.issueResp.bits := issueRespQueues(g).io.deq.bits.bits
  }

  for (g <- 0 until params.maxVecGroup) {
    val groupUramReq = groups(g).io.uramReq
    val groupUramResp = groups(g).io.uramResp
    val uramIf = io.uramIfs(g)
    val uramChecker = Module(new URAMAccessChecker(uramChannelParams, s"flexvec_uram_group_$g"))
    uramIf <> uramChecker.io.out
    val checkedUram = uramChecker.io.in
    val checkerInputQ = Module(new Queue(
      new FlexVecUramCheckRequest(uramChannelParams),
      1,
      pipe = true,
      flow = false
    ))

    groupUramReq.ready := checkerInputQ.io.enq.ready
    checkerInputQ.io.enq.valid := groupUramReq.valid
    checkerInputQ.io.enq.bits.range := groupUramReq.bits.uramRange
    checkerInputQ.io.enq.bits.request.id := groupUramReq.bits.id
    val portData = groupUramReq.bits.data.asUInt
      .asTypeOf(Vec(params.uramChannelsPerGroup, UInt((params.uramChannelBytes * 8).W)))
    val portByteEnable = FillInterleaved(4, groupUramReq.bits.mask)
      .asTypeOf(Vec(params.uramChannelsPerGroup, UInt(params.uramChannelBytes.W)))
    checkerInputQ.io.enq.bits.request.port.zipWithIndex.foreach { case (port, channel) =>
      port.valid := true.B
      port.bits.address := groupUramReq.bits.address + channel.U * groupUramReq.bits.channelStride
      port.bits.byteEnable := portByteEnable(channel)
      port.bits.writeEnable.get := groupUramReq.bits.isWrite
      port.bits.data.get := portData(channel)
    }

    checkedUram.a.valid := checkerInputQ.io.deq.valid
    checkedUram.a.bits := checkerInputQ.io.deq.bits.request
    checkerInputQ.io.deq.ready := checkedUram.a.ready
    uramChecker.io.range := checkerInputQ.io.deq.bits.range
    when(groupUramReq.fire) {
      assert(groupUramReq.bits.channelStride(log2Ceil(params.uramChannelBytes) - 1, 0) === 0.U,
        "FlexVec URAM channel stride must be 32-byte aligned")
    }

    groupUramResp.valid := checkedUram.d.valid
    groupUramResp.bits.id := checkedUram.d.bits.id
    groupUramResp.bits.data := checkedUram.d.bits.data.get.asUInt
      .asTypeOf(groupUramResp.bits.data)
    checkedUram.d.ready := groupUramResp.ready
  }

  private val sparseReqArb = Module(new RRArbiter(new VecLSUSparseReq(params), params.maxVecGroup, initLastGrant = true))
  for (g <- 0 until params.maxVecGroup) {
    sparseReqArb.io.in(g) <> groups(g).io.sparseReq
  }

  private val sparseRouteQ = Module(new Queue(new Bundle {
    val group = UInt(groupIdxWidth.W)
    val id = UInt(params.lsuIdWidth.W)
  }, params.sparseOutstandingDepth))
  sparseMem.req.valid := sparseReqArb.io.out.valid && sparseRouteQ.io.enq.ready
  sparseMem.req.bits := sparseReqArb.io.out.bits.req
  sparseReqArb.io.out.ready := sparseMem.req.ready && sparseRouteQ.io.enq.ready
  sparseRouteQ.io.enq.valid := sparseReqArb.io.out.fire
  sparseRouteQ.io.enq.bits.group := sparseReqArb.io.chosen
  sparseRouteQ.io.enq.bits.id := sparseReqArb.io.out.bits.id

  private val sparseResp = Wire(Decoupled(new VecLSUSparseResp(params)))
  sparseResp.valid := sparseMem.resp.valid && sparseRouteQ.io.deq.valid
  sparseResp.bits.id := sparseRouteQ.io.deq.bits.id
  sparseResp.bits.outData := sparseMem.resp.bits.outData
  sparseMem.resp.ready := sparseResp.ready && sparseRouteQ.io.deq.valid
  sparseRouteQ.io.deq.ready := sparseResp.fire

  for (g <- 0 until params.maxVecGroup) {
    groups(g).io.sparseResp.valid := sparseResp.valid && sparseRouteQ.io.deq.bits.group === g.U
    groups(g).io.sparseResp.bits := sparseResp.bits
  }
  sparseResp.ready := Mux1H(
    (0 until params.maxVecGroup).map(g => (sparseRouteQ.io.deq.bits.group === g.U) -> groups(g).io.sparseResp.ready)
  )
  MbistPipeline.PlaceMbistPipeline(3, "VecTop", true)
}
