package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import rvtng.utils.URAMRange
import xs.utils.sram.SRAMTemplate

/** Atomic binding between one payload slot and one packed-scale owner. */
class ScaleBindCmd(
  matParams: MatTaskConfig,
  slotIdWidth: Int,
  ownerIdWidth: Int
) extends Bundle {
  val slotId = UInt(slotIdWidth.W)
  val ownerId = UInt(ownerIdWidth.W)
  val groupSel = UInt(2.W)
  val ownerLast = Bool()
  val ownerAddr = UInt(matParams.addrWidth.W)
  val uramRange = new URAMRange
}

/** Packed GEMM companion-scale storage.
  *
  * Software supplies aligned 8-lane by 4-group words; each owner stores
  * enough words for its operand lanes.  Slot metadata selects an owner and, for MXFP8,
  * one of the four K32 groups.  Owner lifetime is entirely described by
  * live/ready/closed/reference-count state.
  */
class MatScaleRegisters(
  matParams: MatTaskConfig,
  scaleParams: MatScaleParams
) extends Module {
  import MatProtocol._
  require(matParams.cK == BaseKBytes && matParams.channelWidth == ScaleWordBytes &&
    matParams.uramParms.uramWord == ScaleWordBytes)
  require(scaleParams.wordCount <= 2, "Scale storage supports at most two words per owner.")
  private val lanes = scaleParams.lanes
  private val slotIdWidth = scaleParams.ownerIdWidth
  private val slotCount = scaleParams.ownerCount
  private val ownerIdWidth = scaleParams.ownerIdWidth
  private val ownerCount = scaleParams.ownerCount
  private val wordCount = scaleParams.wordCount
  private val positionWidth = scaleParams.positionWidth
  private val refCountWidth = scaleParams.refCountWidth
  private val wordOffsetBits = scaleParams.wordOffsetBits

  private def scaleFromRaw(byte: UInt): SInt =
    Cat(0.U(1.W), byte).asSInt - 127.S(9.W)

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(
      new ScaleBindCmd(matParams, slotIdWidth, ownerIdWidth)))
    val busReq = Decoupled(
      new MatScaleReadReq(matParams, scaleParams))
    val busResp = Flipped(Decoupled(
      new MatScaleReadResp(scaleParams)))

    val re = Input(Bool())
    val readSlot = Input(UInt(slotIdWidth.W))
    val readIsMxfp4D1 = Input(Bool())
    val data = Output(Vec(lanes, Vec(ScaleGroupsPerWord, SInt(9.W))))

    val querySlot = Input(UInt(slotIdWidth.W))
    val queryReady = Output(Bool())

    val release = Flipped(Valid(UInt(slotIdWidth.W)))
  })

  // Payload slot -> scale owner/group.  Atomic load admission guarantees that
  // these fields are written before any query, read, or release observes them.
  val slotOwner = Reg(Vec(slotCount, UInt(ownerIdWidth.W)))
  val slotGroup = Reg(Vec(slotCount, UInt(2.W)))

  // Owner state.  entryLive is the validity gate; the remaining fields are
  // initialized by the first event before they can be observed.
  val entryLive = RegInit(VecInit(Seq.fill(ownerCount)(false.B)))
  val entryReady = Reg(Vec(ownerCount, Bool()))
  val entryClosed = Reg(Vec(ownerCount, Bool()))
  val entryRefCount = Reg(Vec(ownerCount, UInt(refCountWidth.W)))
  val logicalOwnerMap = Reg(Vec(ownerCount, UInt(ownerIdWidth.W)))

  val cmdSlot = io.cmdIn.bits.slotId
  val cmdLogicalOwner = io.cmdIn.bits.ownerId
  val cmdFirst = io.cmdIn.bits.groupSel === 0.U
  val releaseSlot = io.release.bits
  val releaseOwner = slotOwner(releaseSlot)
  val releaseFreesOwner = io.release.valid && entryClosed(releaseOwner) &&
    entryRefCount(releaseOwner) === 1.U
  val reusableOwnerMask = (~entryLive.asUInt) | Mux(releaseFreesOwner,
    UIntToOH(releaseOwner, ownerCount), 0.U(ownerCount.W))
  val allocatedOwner = Mux(reusableOwnerMask(cmdLogicalOwner),
    cmdLogicalOwner, PriorityEncoder(reusableOwnerMask))
  val mappedOwner = logicalOwnerMap(cmdLogicalOwner)
  val cmdOwner = Mux(cmdFirst, allocatedOwner, mappedOwner)

  // One descriptor is sufficient because accepted requests retain ownerId in
  // the dedicated channel.  The final request may roll directly into a new
  // owner in the same cycle.
  val issueActive = RegInit(false.B)
  val issueOwner = Reg(UInt(ownerIdWidth.W))
  val issueAddr = Reg(UInt(matParams.addrWidth.W))
  val issueUramRange = Reg(new URAMRange)
  val issuePosition = if (wordCount > 1)
    Some(Reg(UInt(positionWidth.W))) else None
  val currentIssuePosition = Wire(UInt(positionWidth.W))
  currentIssuePosition := issuePosition.map(identity).getOrElse(0.U)
  val issueLast = currentIssuePosition === (wordCount - 1).U
  val issueCompletes = io.busReq.fire && issueLast
  val issueStateAvailable = !issueActive || issueCompletes

  val firstOwnerAvailable = reusableOwnerMask.orR
  val continuationOpen = entryLive(cmdOwner) && !entryClosed(cmdOwner)
  io.cmdIn.ready := Mux(cmdFirst,
    firstOwnerAvailable && issueStateAvailable,
    continuationOpen)

  io.busReq.valid := issueActive
  io.busReq.bits.info.ownerId := issueOwner
  io.busReq.bits.info.position := currentIssuePosition
  io.busReq.bits.addr := issueAddr +
    (currentIssuePosition.pad(matParams.addrWidth) << wordOffsetBits)(matParams.addrWidth - 1, 0)
  io.busReq.bits.uramRange := issueUramRange

  io.busResp.ready := true.B
  val responseFire = io.busResp.fire
  val responseOwner = io.busResp.bits.info.ownerId
  val responsePosition = io.busResp.bits.info.position
  val responseCompletesOwner = responseFire &&
    responsePosition === (wordCount - 1).U

  // One logical 1R1W bank per packed word.
  val wordReadData = Wire(Vec(wordCount, Vec(ScaleWordBytes, UInt(8.W))))
  val readOwner = slotOwner(io.readSlot)
  for (word <- 0 until wordCount) {
    val storage = Module(new SRAMTemplate(
      gen = Vec(ScaleWordBytes, UInt(8.W)),
      set = ownerCount,
      way = 1,
      singlePort = false,
      holdRead = true,
      bypassWrite = true,
      hasMbist = true
    ))
    storage.io.r.req.valid := io.re
    storage.io.r.req.bits(readOwner)
    wordReadData(word) := storage.io.r.resp.data(0)

    storage.io.w.req.valid := responseFire && responsePosition === word.U
    storage.io.w.req.bits(io.busResp.bits.data, responseOwner, 1.U)
  }

  val readGroup = RegEnable(slotGroup(io.readSlot), io.re)
  for (lane <- 0 until lanes) {
    val word = lane / ScaleLanesPerWord
    val laneInWord = lane % ScaleLanesPerWord
    val laneBase = laneInWord * ScaleGroupsPerWord
    for (group <- 0 until ScaleGroupsPerWord) {
      val mxfp4Raw = wordReadData(word)(laneBase + group)
      val mxfp8Raw = wordReadData(word)(
        laneBase.U(wordOffsetBits.W) + readGroup.pad(wordOffsetBits))
      val raw = Mux(io.readIsMxfp4D1, mxfp4Raw,
        Mux(group.U === 0.U, mxfp8Raw, 127.U))
      io.data(lane)(group) := scaleFromRaw(raw)
    }
  }

  io.queryReady := entryReady(slotOwner(io.querySlot))

  when(io.busReq.fire) {
    if (wordCount > 1) {
      when(issueLast) {
        issueActive := false.B
        issuePosition.get := 0.U
      }.otherwise {
        issuePosition.get := currentIssuePosition + 1.U
      }
    } else {
      issueActive := false.B
    }
  }

  when(responseCompletesOwner) {
    entryReady(responseOwner) := true.B
  }

  // Release precedes allocation.  A same-cycle final release and first event
  // therefore reuses the owner with the new allocation state winning.
  when(io.release.valid) {
    when(releaseFreesOwner) {
      entryLive(releaseOwner) := false.B
      entryReady(releaseOwner) := false.B
      entryClosed(releaseOwner) := false.B
    }
  }

  when(io.cmdIn.fire) {
    slotOwner(cmdSlot) := cmdOwner
    slotGroup(cmdSlot) := io.cmdIn.bits.groupSel
    when(cmdFirst) {
      logicalOwnerMap(cmdLogicalOwner) := cmdOwner
    }

    when(cmdFirst) {
      entryLive(cmdOwner) := true.B
      entryReady(cmdOwner) := false.B
      entryClosed(cmdOwner) := io.cmdIn.bits.ownerLast

      issueActive := true.B
      issueOwner := cmdOwner
      issueAddr := io.cmdIn.bits.ownerAddr
      issueUramRange := io.cmdIn.bits.uramRange
      issuePosition.foreach(_ := 0.U)
    }.elsewhen(io.cmdIn.bits.ownerLast) {
      entryClosed(cmdOwner) := true.B
    }
  }

  // Reference-count updates explicitly preserve simultaneous operations on
  // one owner and prioritize a new first event over final release/reuse.
  for (owner <- 0 until ownerCount) {
    val bind = io.cmdIn.fire && cmdOwner === owner.U
    val release = io.release.valid && releaseOwner === owner.U
    when(bind && cmdFirst) {
      entryRefCount(owner) := 1.U
    }.elsewhen(bind && release) {
      entryRefCount(owner) := entryRefCount(owner)
    }.elsewhen(bind) {
      entryRefCount(owner) := entryRefCount(owner) + 1.U
    }.elsewhen(release) {
      entryRefCount(owner) := entryRefCount(owner) - 1.U
    }
  }
}

object MatScaleRegistersMain extends App {
  private val matParams = MatParams()
  ChiselStage.emitSystemVerilog(
    new MatScaleRegisters(matParams, matParams.aScale),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/MatScaleRegisters"
    )
  )
}
