package rvtng.flexvec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}
import rvtng.utils.InstScoreboard
import rvtng.neouram.{URAMChannelParms, URAMIf, URAMParms}

case class VecParams(
                    aluGroupCount: Int = 6,
                    muxMinMaxRatio: Int = 1,
                    fpAddSubRatio: Int = 2,
                    multiplyRatio: Int = 2,
                    integerRatio: Int = 2,
                    sfuRatio: Int = 8,
                    convertRatio: Int = 1,

                    maxInstCount: Int = 512,//VecInstQueue 最多能缓存多少条向量指令。
                    maxInflightBlock: Int = 4, // vFork 最多同时跟踪的在途 block 数量。
                    maxThreadCount: Int = 8, // 每个 Subcore 最多同时 8 个并行线程
                    maxVecSubCore:  Int = 4, // 四个 Vec SubCore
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

                    vecWriteQueueTrackDepth: Int = 4,
                    vecShuffleLatency: Int = 2,
                    vecIntLatency: Int = 2,
                    vecFpLatency: Int = 4,
                    vecMultiplyLatency: Int = 5,
                    vecMuxLatency: Int = 2,
                    vecCmpLatency: Int = 1
                    ) {
  def log2MaxInstCount = log2Ceil(maxInstCount)
  def log2MaxThreadCount = log2Ceil(maxThreadCount)
  def totalThreadCount = maxVecSubCore * maxThreadCount
  def lsuIdWidth = log2MaxThreadCount + math.max(1, log2Ceil(vecWriteQueueTrackDepth))
  def uramAddrBits = uramParms.addrWidth

  def log2VecRegCount = log2Ceil(vecRegCount)
  def subRegEntriesPerThreadPerBank = vecRegCount / subRegBankCount
  def subRegBankDepth = maxThreadCount * subRegEntriesPerThreadPerBank
  def lsuPortBytes = subRegLaneWidth * 4
  require(muxMinMaxRatio > 0)
  require(fpAddSubRatio > 0)
  require(multiplyRatio > 0)
  require(integerRatio > 0)
  require(sfuRatio > 0)
  require(convertRatio > 0)

  require(subRegLaneWidth % muxMinMaxRatio == 0)
  require(subRegLaneWidth % fpAddSubRatio == 0)
  require(subRegLaneWidth % multiplyRatio == 0)
  require(subRegLaneWidth % integerRatio == 0)
  require(subRegLaneWidth % sfuRatio == 0)
  require(subRegLaneWidth % convertRatio == 0)
  require(lsuPortBytes % uramParms.uramWord == 0,
    "FlexVec LSU URAM channel must cover an integer number of URAM words")
}

class FlexVecTop(params: VecParams) extends Module {
  require(params.maxVecSubCore > 0, "FlexVecTop needs at least one VecGroup")

  private val countWidth = params.log2MaxInstCount + 1
  private val groupIdxWidth = math.max(1, log2Ceil(params.maxVecSubCore))
  private val uramChannelParams = URAMChannelParms(
    portCount = 1,
    portBytes = params.lsuPortBytes,
    uramParams = params.uramParms,
    readable = true,
    writeable = true,
    idWidth = params.lsuIdWidth,
    fifoSize = 16,
    earlyDeallocate = true
  )

  val io = IO(new Bundle {
    val instReq = Flipped(Decoupled(new TensorInst()))
    val instResp = Decoupled(new TensorResp())
    val sbComp = Decoupled(new ScoreboardComp())
    val uramIfs = MixedVec(Seq(new URAMIf(uramChannelParams)))
  })

  private val dispatch = Module(new VecInstDispatch(params))
  private val instQueue = Module(new VecInstQueue(params))
  private val vfork = Module(new VecVFork(params))
  private val sparseMem = Module(new SparseMem(params))
  private val scoreboard = Module(new InstScoreboard(params.maxInflightBlock + 1))
  private val groups = Seq.tabulate(params.maxVecSubCore)(g => Module(new VecGroup(params, g)))

  dispatch.io.instReq <> io.instReq
  instQueue.io.instReq <> dispatch.io.instQEnq
  dispatch.io.sbReq <> scoreboard.io.instReq

  dispatch.io.vForkReq.ready := vfork.io.req.ready
  vfork.io.req.valid := dispatch.io.vForkReq.valid
  vfork.io.req.bits := dispatch.io.vForkReq.bits

  scoreboard.io.instIssue := dispatch.io.vForkReq.fire
  scoreboard.io.instCommit := vfork.io.commit.fire
  scoreboard.io.sbComp <> io.sbComp

  private val instRespArb = Module(new RRArbiter(new TensorResp, 2))
  instRespArb.io.in(0) <> dispatch.io.instResp
  instRespArb.io.in(1) <> scoreboard.io.instResp
  io.instResp <> instRespArb.io.out

  private val commitQ = Module(new Queue(UInt(countWidth.W), params.maxInflightBlock + 1))
  commitQ.io.enq <> vfork.io.commit
  dispatch.io.vForkCommit <> commitQ.io.deq

  private val groupTaskReady = VecInit(groups.map(_.io.taskIn.ready))
  private val groupTaskSelOH = PriorityEncoderOH(groupTaskReady)
  for (g <- 0 until params.maxVecSubCore) {
    groups(g).io.taskIn.valid := vfork.io.taskReq.valid && groupTaskSelOH(g)
    groups(g).io.taskIn.bits := vfork.io.taskReq.bits
  }
  vfork.io.taskReq.ready := groupTaskReady.asUInt.orR

  private val taskRespArb = Module(new RRArbiter(new VecVForkTaskResp(params), params.maxVecSubCore))
  for (g <- 0 until params.maxVecSubCore) {
    taskRespArb.io.in(g) <> groups(g).io.taskResp
  }
  vfork.io.taskResp <> taskRespArb.io.out

  for (g <- 0 until params.maxVecSubCore) {
    for (t <- 0 until params.maxThreadCount) {
      instQueue.io.req(g * params.maxThreadCount + t) <> groups(g).io.instReq(t)
    }
    groups(g).io.instResp := instQueue.io.resp
  }

  private val issueRespQueues = Seq.fill(params.maxVecSubCore)(
    Module(new Queue(Valid(new VecGroupIssueResp(params)), 2, pipe = true, flow = true))
  )
  for (g <- 0 until params.maxVecSubCore) {
    val acceptsExternalIssue = groups(g).io.issueReq.fire
    groups(g).io.issueReq.ready := issueRespQueues(g).io.enq.ready
    issueRespQueues(g).io.enq.valid := acceptsExternalIssue
    issueRespQueues(g).io.enq.bits.valid := true.B
    issueRespQueues(g).io.enq.bits.bits.threadId := groups(g).io.issueReq.bits.threadId
    issueRespQueues(g).io.enq.bits.bits.variableId := groups(g).io.issueReq.bits.variableId
    issueRespQueues(g).io.deq.ready := true.B
    groups(g).io.issueResp := issueRespQueues(g).io.deq.bits
  }

  private val uramReqArb = Module(new RRArbiter(new VecLSUUramReq(params), params.maxVecSubCore))
  for (g <- 0 until params.maxVecSubCore) {
    uramReqArb.io.in(g) <> groups(g).io.uramReq
  }

  private val uramRouteQ = Module(new Queue(UInt(groupIdxWidth.W), 16))
  uramRouteQ.io.enq.valid := uramReqArb.io.out.fire
  uramRouteQ.io.enq.bits := uramReqArb.io.chosen
  uramReqArb.io.out.ready := io.uramIfs(0).a.ready && uramRouteQ.io.enq.ready

  io.uramIfs(0).a.valid := uramReqArb.io.out.valid && uramRouteQ.io.enq.ready
  io.uramIfs(0).a.bits.id := uramReqArb.io.out.bits.id
  io.uramIfs(0).a.bits.port(0).valid := true.B
  io.uramIfs(0).a.bits.port(0).bits.address := uramReqArb.io.out.bits.address
  io.uramIfs(0).a.bits.port(0).bits.byteEnable :=
    FillInterleaved(4, uramReqArb.io.out.bits.mask)
  io.uramIfs(0).a.bits.port(0).bits.writeEnable.get := uramReqArb.io.out.bits.isWrite
  io.uramIfs(0).a.bits.port(0).bits.data.get := uramReqArb.io.out.bits.data.asUInt

  private val uramResp = Wire(Decoupled(new VecLSUUramResp(params)))
  uramResp.valid := io.uramIfs(0).d.valid && uramRouteQ.io.deq.valid
  uramResp.bits.id := io.uramIfs(0).d.bits.id
  uramResp.bits.data := io.uramIfs(0).d.bits.data.get(0).asTypeOf(Vec(params.subRegLaneWidth, UInt(32.W)))
  io.uramIfs(0).d.ready := uramResp.ready && uramRouteQ.io.deq.valid
  uramRouteQ.io.deq.ready := uramResp.fire

  for (g <- 0 until params.maxVecSubCore) {
    groups(g).io.uramResp.valid := uramResp.valid && uramRouteQ.io.deq.bits === g.U
    groups(g).io.uramResp.bits := uramResp.bits
  }
  uramResp.ready := Mux1H(
    (0 until params.maxVecSubCore).map(g => (uramRouteQ.io.deq.bits === g.U) -> groups(g).io.uramResp.ready)
  )

  private val sparseReqArb = Module(new RRArbiter(new VecLSUSparseReq(params), params.maxVecSubCore))
  for (g <- 0 until params.maxVecSubCore) {
    sparseReqArb.io.in(g) <> groups(g).io.sparseReq
  }

  private val sparseRouteQ = Module(new Queue(new Bundle {
    val group = UInt(groupIdxWidth.W)
    val id = UInt(params.lsuIdWidth.W)
  }, 4))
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

  for (g <- 0 until params.maxVecSubCore) {
    groups(g).io.sparseResp.valid := sparseResp.valid && sparseRouteQ.io.deq.bits.group === g.U
    groups(g).io.sparseResp.bits := sparseResp.bits
  }
  sparseResp.ready := Mux1H(
    (0 until params.maxVecSubCore).map(g => (sparseRouteQ.io.deq.bits.group === g.U) -> groups(g).io.sparseResp.ready)
  )
}
