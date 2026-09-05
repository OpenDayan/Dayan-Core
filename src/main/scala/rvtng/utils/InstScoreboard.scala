package rvtng.utils

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.res.ResourceTcsr
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}

/** Tracks instruction completion using cumulative issue and commit watermarks.
  *
  * `instIssue` is a one-cycle pulse for each instruction accepted by the tracked
  * execution pipeline. `instCommit` is a one-cycle pulse when the oldest issued
  * instruction completes. Both events must use the same instruction granularity,
  * and every issue must eventually receive exactly one in-order commit.
  *
  * `maxOnTheFlyInst` is the maximum number of issued instructions that have not
  * committed, i.e. `issueCount - commitCount`. `instStall` is asserted at that
  * limit so the caller can block the Decoupled handshake that creates
  * `instIssue`. A same-cycle commit releases one credit combinationally. The
  * module also asserts that `instStall` remains low in a correctly sized system.
  *
  * An accepted scoreboard instruction snapshots the current issue watermark and
  * is released after the commit watermark reaches it. If `instReq.fire` and
  * `instIssue` occur in the same cycle, the snapshot excludes that cycle's issue.
  * Scoreboard and CSR responses may be written back out of order.
  *
  * @param maxOnTheFlyInst maximum number of issued but uncommitted instructions
  * @param completionQueueDepth number of pending scoreboard instructions retained
  */
class InstScoreboard(
  val maxOnTheFlyInst: Int = 32,
  val completionQueueDepth: Int = 32
) extends Module {
  require(maxOnTheFlyInst > 0, "maxOnTheFlyInst must be positive")
  require(completionQueueDepth > 0, "completionQueueDepth must be positive")

  val io = IO(new Bundle{
      val instReq = Flipped(Decoupled(new TensorInst()))
      val instResp = Decoupled(new TensorResp())
      val sbComp  = Decoupled(new ScoreboardComp())

      val instIssue  = Input(Bool())
      val instCommit = Input(Bool())
      val instStall = Output(Bool())
      val busy = Output(Bool())
  })

  // Keep the configured inflight and queued-completion capacity strictly
  // within one half of the ring used by the modular comparison below.
  private val counterWidth = log2Ceil(maxOnTheFlyInst + completionQueueDepth + 1) + 1
  private val isCounter = RegInit(0.U(counterWidth.W))
  private val cmCounter = RegInit(0.U(counterWidth.W))

  isCounter := isCounter + io.instIssue.asUInt
  cmCounter := cmCounter + io.instCommit.asUInt

  private val onTheFlyWidth = log2Ceil(maxOnTheFlyInst + 1)
  private val onTheFly = RegInit(0.U(onTheFlyWidth.W))
  private val onTheFlyFull = onTheFly === maxOnTheFlyInst.U

  io.busy := onTheFly =/= 0.U
  io.instStall := onTheFlyFull && !io.instCommit

  when(io.instIssue =/= io.instCommit) {
    onTheFly := Mux(io.instIssue, onTheFly + 1.U, onTheFly - 1.U)
  }

  assert(!io.instStall,
    "InstScoreboard exhausted its outstanding window; increase maxOnTheFlyInst or check commit progress")
  assert(!(io.instCommit && !io.instIssue && onTheFly === 0.U),
    "InstScoreboard received a commit without an outstanding instruction")

  class ScoreBoardInst extends Bundle {
    val isCount = UInt(counterWidth.W)
    val isBar = Bool()
    val isResource = Bool()
    val rd = UInt(5.W)
    val rdData = UInt(64.W)
  }

  private val sbInst = Wire(DecoupledIO(new ScoreBoardInst))
  sbInst.valid := io.instReq.valid
  io.instReq.ready := sbInst.ready
  sbInst.bits.isCount := isCounter
  sbInst.bits.isBar   := io.instReq.bits.instWord(12)
  sbInst.bits.isResource := ResourceTcsr.isProduce(io.instReq.bits.instWord)
  sbInst.bits.rd      := io.instReq.bits.instWord(11, 7)
  sbInst.bits.rdData  := Mux(sbInst.bits.isBar, 0.U, io.instReq.bits.rdData)

  private val compQ = Queue(sbInst, completionQueueDepth)
  private val lowBitsCmp  = cmCounter(counterWidth - 2, 0) >= compQ.bits.isCount(counterWidth - 2, 0)
  private val highBitsCmp = cmCounter(counterWidth - 1) === compQ.bits.isCount(counterWidth - 1)
  private val hasCommit = Mux(highBitsCmp, lowBitsCmp, !lowBitsCmp)

  io.instResp.valid := compQ.valid & compQ.bits.isBar & hasCommit
  io.instResp.bits.rd := compQ.bits.rd
  io.instResp.bits.data := compQ.bits.rdData
  io.sbComp.valid := compQ.valid & !compQ.bits.isBar & hasCommit
  io.sbComp.bits.entryId := compQ.bits.rdData
  io.sbComp.bits.isResource := compQ.bits.isResource

  compQ.ready := hasCommit & Mux(compQ.bits.isBar, io.instResp.ready, io.sbComp.ready)

}
