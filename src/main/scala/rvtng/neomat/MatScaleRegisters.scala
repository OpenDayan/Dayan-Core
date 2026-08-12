package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import xs.utils.sram.SRAMTemplate

object MatScaleRegisters {
  final val GenerationBits = 8
  final val Mxfp4GroupsPerCalc = 4

  def laneChunkCount(lanes: Int, busChannel: Int): Int =
    (lanes + busChannel - 1) / busChannel

  def transactionCount(lanes: Int, busChannel: Int): Int =
    Mxfp4GroupsPerCalc * laneChunkCount(lanes, busChannel)

  def transactionBits(lanes: Int, busChannel: Int): Int =
    math.max(1, log2Ceil(transactionCount(lanes, busChannel)))

  def positionWidth(lanes: Int, busChannel: Int): Int =
    GenerationBits + transactionBits(lanes, busChannel)
}

/** Per-payload-regId companion scale storage.
  *
  * The request side intentionally has no raw-line cache. One MXFP8 load issues
  * one byte-mode transaction per 8-lane chunk. MXFP4 issues the same lane
  * chunks for each of its four K32 scale groups. Responses write one 8-byte
  * SRAM bank word, so the 3 KiB worst-case resident data remains SRAM-shaped
  * rather than becoming thousands of individual flops.
  */
class MatScaleRegisters(
  params: MatParams,
  log2CountXTile: Int,
  lanes: Int
) extends Module {
  import MatScaleRegisters._

  require(lanes > 0)
  require(params.busChannel > 0)
  private val slotIdWidth = math.max(1, log2CountXTile)
  private val regCount = 1 << log2CountXTile
  private val laneChunks = laneChunkCount(lanes, params.busChannel)
  private val txnCount = transactionCount(lanes, params.busChannel)
  private val txnIdWidth = transactionBits(lanes, params.busChannel)
  private val posWidth = positionWidth(lanes, params.busChannel)
  private val groupCountWidth = log2Ceil(Mxfp4GroupsPerCalc + 1)

  private def lanePadValid(pad: ConvAZeroPadMask, lane: Int): Bool =
    if (lane < params.cM) pad.wiValidMask(lane) else true.B

  private def scaleFromRaw(byte: UInt): SInt = {
    val unbiased = Wire(SInt(9.W))
    unbiased := Cat(0.U(1.W), byte).asSInt - 127.S(9.W)
    unbiased
  }

  private def lowPortMask(count: UInt): UInt =
    ((1.U((params.busChannel + 1).W) << count) - 1.U)(params.busChannel - 1, 0)

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new DPALoadCmd(params, log2CountXTile)))
    val busReq = Decoupled(new MatInnerTileReadReq(params, log2CountXTile, posWidth))
    val busResp = Input(Vec(params.busChannel,
      new MatInnerTileChannelReadResp(params, log2CountXTile, posWidth)))

    val re = Input(Bool())
    val readSlot = Input(UInt(slotIdWidth.W))
    val data = Output(Vec(lanes, Vec(Mxfp4GroupsPerCalc, SInt(9.W))))
    val readReady = Output(Bool())

    // Explicit cancellation only. MatTop setptr does not flush live owners.
    val flush = Input(Bool())
    val release = Flipped(Valid(UInt(slotIdWidth.W)))
    val ack = Output(Bool())
    val ackRegId = Output(UInt(slotIdWidth.W))
    val staleResponseDrop = Output(Bool())
  })

  val slotLive = RegInit(VecInit(Seq.fill(regCount)(false.B)))
  val slotReady = RegInit(VecInit(Seq.fill(regCount)(false.B)))
  val slotGeneration = RegInit(VecInit(Seq.fill(regCount)(0.U(GenerationBits.W))))
  val slotLaneValid = RegInit(VecInit(Seq.fill(regCount)(0.U(lanes.W))))
  val slotGroupCount = RegInit(VecInit(Seq.fill(regCount)(0.U(groupCountWidth.W))))
  val expectedTxnMask = RegInit(VecInit(Seq.fill(regCount)(0.U(txnCount.W))))
  val receivedTxnMask = RegInit(VecInit(Seq.fill(regCount)(0.U(txnCount.W))))

  val issueValid = RegInit(false.B)
  val issueCmd = Reg(new DPALoadCmd(params, log2CountXTile))
  val issueGeneration = Reg(UInt(GenerationBits.W))
  val issueTxn = RegInit(0.U(txnIdWidth.W))

  val ackPulse = RegInit(false.B)
  val ackRegId = RegInit(0.U(slotIdWidth.W))
  ackPulse := false.B
  io.ack := ackPulse
  io.ackRegId := ackRegId

  private def laneMaskFor(pad: ConvAZeroPadMask): UInt =
    VecInit((0 until lanes).map(lane => pad.hiValid && lanePadValid(pad, lane))).asUInt

  private def txnRequiredMask(laneMask: UInt, groupCount: UInt): UInt = {
    VecInit((0 until txnCount).map { txn =>
      val group = txn / laneChunks
      val chunk = txn % laneChunks
      val chunkMask = VecInit((0 until params.busChannel).map { offset =>
        val lane = chunk * params.busChannel + offset
        if (lane < lanes) laneMask(lane) else false.B
      }).asUInt
      group.U < groupCount && chunkMask.orR
    }).asUInt
  }

  val cmdSlot = io.cmdIn.bits.regId
  val cmdIsMxfp4 = NeoMatDataType.isMXFP4(io.cmdIn.bits.dataType)
  val cmdGroupCount = Mux(cmdIsMxfp4, Mxfp4GroupsPerCalc.U, 1.U)
  val cmdLaneMask = laneMaskFor(io.cmdIn.bits.scale.zeroPad)
  val cmdExpectedTxnMask = txnRequiredMask(cmdLaneMask, cmdGroupCount)
  val cmdNextGeneration = slotGeneration(cmdSlot) + 1.U

  val cmdMayOwnSlot = !io.cmdIn.valid || !io.cmdIn.bits.scale.enable ||
    !slotLive(cmdSlot) || (io.release.valid && io.release.bits === cmdSlot)
  // A normal response and an all-padding command can each complete a different
  // slot in one cycle.  The external completion interface is one tagged pulse,
  // so hold the command for one cycle instead of dropping either completion.
  val immediateCompletionConflict = WireDefault(false.B)
  io.cmdIn.ready := !io.flush && !issueValid && cmdMayOwnSlot &&
    !immediateCompletionConflict
  val cmdFire = io.cmdIn.fire
  val scaleCmdFire = cmdFire && io.cmdIn.bits.scale.enable

  val issueIsMxfp4 = NeoMatDataType.isMXFP4(issueCmd.dataType)
  val issueGroupCount = Mux(issueIsMxfp4, Mxfp4GroupsPerCalc.U, 1.U)
  val issueLaneMask = laneMaskFor(issueCmd.scale.zeroPad)
  val issueTxnPortMasks = Wire(Vec(txnCount, UInt(params.busChannel.W)))
  val issueTxnAddrs = Wire(Vec(txnCount, UInt(params.addrWidth.W)))
  val issueTxnRequiredVec = Wire(Vec(txnCount, Bool()))
  for (txn <- 0 until txnCount) {
    val group = txn / laneChunks
    val chunk = txn % laneChunks
    val chunkMask = VecInit((0 until params.busChannel).map { offset =>
      val lane = chunk * params.busChannel + offset
      if (lane < lanes) issueLaneMask(lane) else false.B
    }).asUInt
    val chunkFirstOffset = PriorityEncoder(chunkMask)
    val chunkValidCount = PopCount(chunkMask)
    val physicalFirstLane = (chunk * params.busChannel).U + chunkFirstOffset
    val groupActive = group.U < issueGroupCount

    issueTxnRequiredVec(txn) := groupActive && chunkMask.orR
    issueTxnPortMasks(txn) := Mux(groupActive, lowPortMask(chunkValidCount), 0.U)
    // scale.addr is the modulo-affine address of physical lane zero.  Valid
    // lanes are compacted onto low URAM ports, but their source address remains
    // indexed by the physical lane named in the zero-padding mask.
    issueTxnAddrs(txn) := issueCmd.scale.addr +
      physicalFirstLane * issueCmd.scale.stride + group.U
  }

  val issuePortMask = issueTxnPortMasks(issueTxn)
  val issueTxnRequired = issueTxnRequiredVec(issueTxn)
  val issueLaterRequiredVec = VecInit((0 until txnCount).map { txn =>
    if (txn + 1 >= txnCount) false.B
    else VecInit((txn + 1 until txnCount).map(issueTxnRequiredVec(_))).asUInt.orR
  })
  val issueLastRequiredTxn = issueTxnRequired && !issueLaterRequiredVec(issueTxn)

  io.busReq.valid := issueValid && issueTxnRequired && !io.flush
  io.busReq.bits.regId := issueCmd.regId
  io.busReq.bits.position := Cat(issueGeneration, issueTxn)
  io.busReq.bits.addr := issueTxnAddrs(issueTxn)
  io.busReq.bits.addr1 := 0.U
  io.busReq.bits.pairedAddr := false.B
  io.busReq.bits.stride := issueCmd.scale.stride
  io.busReq.bits.swizzle := 0.U
  io.busReq.bits.portMask := issuePortMask
  io.busReq.bits.byteMode := true.B
  io.busReq.bits.dataType := issueCmd.dataType
  io.busReq.bits.wideK := issueCmd.wideK
  io.busReq.bits.zeroPad := issueCmd.scale.zeroPad
  io.busReq.bits.last := issueLastRequiredTxn

  val issueAdvance = issueValid && (!issueTxnRequired || io.busReq.fire)

  val respValidVec = VecInit(io.busResp.map(_.valid)).asUInt
  val respAny = respValidVec.orR
  val respPort = PriorityEncoder(respValidVec)
  val resp = io.busResp(respPort)
  val respSlot = resp.regId
  val respGeneration = resp.position(posWidth - 1, txnIdWidth)
  val respTxn = resp.position(txnIdWidth - 1, 0)
  val respTxnInRange = respTxn < txnCount.U
  val respOwnerMatches = respAny && respTxnInRange && slotLive(respSlot) &&
    slotGeneration(respSlot) === respGeneration
  val respExpected = respOwnerMatches && expectedTxnMask(respSlot)(respTxn) &&
    !receivedTxnMask(respSlot)(respTxn)
  val respTxnOH = UIntToOH(respTxn, txnCount)
  val respReceivedNext = receivedTxnMask(respSlot) | respTxnOH
  val respCompletesSlot = respExpected && !slotReady(respSlot) &&
    ((respReceivedNext & expectedTxnMask(respSlot)) === expectedTxnMask(respSlot))
  immediateCompletionConflict := respCompletesSlot && io.cmdIn.valid &&
    io.cmdIn.bits.scale.enable && !cmdExpectedTxnMask.orR
  io.staleResponseDrop := respAny && !respExpected

  when(respAny) {
    for (port <- 0 until params.busChannel) {
      when(io.busResp(port).valid) {
        assert(io.busResp(port).regId === resp.regId &&
          io.busResp(port).position === resp.position,
          "MatScaleRegisters composite response ports must share one owner token.")
      }
    }
  }

  // One SRAM bank per (K32 group, 8-lane chunk). A transaction response writes
  // one complete bank word, avoiding RMW for padding and partial final chunks.
  val bankReadData = Wire(Vec(txnCount,
    Vec(params.busChannel, UInt(8.W))))
  for (txn <- 0 until txnCount) {
    val chunk = txn % laneChunks
    val storage = Module(new SRAMTemplate(
      gen = Vec(params.busChannel, UInt(8.W)),
      set = regCount,
      way = 1,
      singlePort = false,
      holdRead = true,
      bypassWrite = true
    ))

    storage.io.r.req.valid := io.re
    storage.io.r.req.bits(io.readSlot)
    bankReadData(txn) := storage.io.r.resp.data(0)

    val responseLaneMask = slotLaneValid(respSlot)
    val chunkMask = VecInit((0 until params.busChannel).map { offset =>
      val lane = chunk * params.busChannel + offset
      if (lane < lanes) responseLaneMask(lane) else false.B
    }).asUInt
    val writeData = Wire(Vec(params.busChannel, UInt(8.W)))
    writeData := VecInit(Seq.fill(params.busChannel)(127.U(8.W)))
    for (target <- 0 until params.busChannel) {
      val sourcePort = Wire(UInt(math.max(1, log2Ceil(params.busChannel)).W))
      sourcePort := 0.U
      if (target > 0) {
        sourcePort := PopCount(chunkMask(target - 1, 0))
      }
      when(chunkMask(target)) {
        // Conv boundary padding produces one contiguous valid range.  Those
        // lanes are compacted onto low URAM ports; rank the target bit to
        // scatter each byte back without a line-wide scan or raw buffer.
        writeData(target) := VecInit(io.busResp.map(_.data(0)))(sourcePort)
      }
    }

    storage.io.w.req.valid := respExpected && respTxn === txn.U
    storage.io.w.req.bits(writeData, respSlot, 1.U)
  }

  val readLaneMask = RegEnable(slotLaneValid(io.readSlot), io.re)
  val readGroupCount = RegEnable(slotGroupCount(io.readSlot), io.re)
  val readReady = RegEnable(slotReady(io.readSlot), false.B, io.re)
  for (lane <- 0 until lanes) {
    val chunk = lane / params.busChannel
    val offset = lane % params.busChannel
    for (group <- 0 until Mxfp4GroupsPerCalc) {
      val bank = group * laneChunks + chunk
      val raw = Mux(readLaneMask(lane) && group.U < readGroupCount,
        bankReadData(bank)(offset), 127.U)
      io.data(lane)(group) := scaleFromRaw(raw)
    }
  }
  io.readReady := readReady

  when(io.re) {
    assert(slotLive(io.readSlot) && slotReady(io.readSlot),
      "MatScaleRegisters read a scale slot before its matching payload regId was ready.")
  }

  when(io.flush) {
    issueValid := false.B
    issueTxn := 0.U
    for (slot <- 0 until regCount) {
      slotLive(slot) := false.B
      slotReady(slot) := false.B
      slotLaneValid(slot) := 0.U
      slotGroupCount(slot) := 0.U
      expectedTxnMask(slot) := 0.U
      receivedTxnMask(slot) := 0.U
    }
  }.otherwise {
    when(cmdFire && !io.cmdIn.bits.scale.enable) {
      issueValid := false.B
    }

    // Release is ordered before allocation so a producer may recycle the same
    // physical regId on the release cycle without the clear winning over the
    // new owner metadata.
    when(io.release.valid) {
      assert(slotLive(io.release.bits) && slotReady(io.release.bits),
        "MatScaleRegisters released a slot which was not ready and live.")
      slotLive(io.release.bits) := false.B
      slotReady(io.release.bits) := false.B
      slotLaneValid(io.release.bits) := 0.U
      slotGroupCount(io.release.bits) := 0.U
      expectedTxnMask(io.release.bits) := 0.U
      receivedTxnMask(io.release.bits) := 0.U
    }

    when(scaleCmdFire) {
      assert(NeoMatDataType.isMXFP8E4M3(io.cmdIn.bits.dataType) ||
        NeoMatDataType.isMXFP4(io.cmdIn.bits.dataType),
        "MatScaleRegisters only accepts MXFP8-E4M3 or MXFP4 scale commands.")
      assert(!NeoMatDataType.isMXFP4(io.cmdIn.bits.dataType) || io.cmdIn.bits.wideK,
        "MXFP4 ScaleRegister loads require the matching K128 wide payload tile.")
      assert(!slotLive(cmdSlot) ||
        (io.release.valid && io.release.bits === cmdSlot),
        "MatScaleRegisters reallocated a live payload regId before release.")
      for (chunk <- 0 until laneChunks) {
        val chunkMask = VecInit((0 until params.busChannel).map { offset =>
          val lane = chunk * params.busChannel + offset
          if (lane < lanes) cmdLaneMask(lane) else false.B
        }).asUInt
        val shiftedMask = chunkMask >> PriorityEncoder(chunkMask)
        assert(!chunkMask.orR || ((shiftedMask & (shiftedMask + 1.U)) === 0.U),
          "MatScaleRegisters compact/scatter requires a contiguous valid-lane run in each chunk.")
      }
      slotLive(cmdSlot) := true.B
      slotReady(cmdSlot) := !cmdExpectedTxnMask.orR
      slotGeneration(cmdSlot) := cmdNextGeneration
      slotLaneValid(cmdSlot) := cmdLaneMask
      slotGroupCount(cmdSlot) := cmdGroupCount
      expectedTxnMask(cmdSlot) := cmdExpectedTxnMask
      receivedTxnMask(cmdSlot) := 0.U

      when(cmdExpectedTxnMask.orR) {
        issueValid := true.B
        issueCmd := io.cmdIn.bits
        issueGeneration := cmdNextGeneration
        issueTxn := 0.U
      }.otherwise {
        issueValid := false.B
        ackPulse := true.B
        ackRegId := cmdSlot
      }
    }

    when(issueAdvance) {
      when(issueLastRequiredTxn) {
        issueValid := false.B
        issueTxn := 0.U
      }.otherwise {
        issueTxn := issueTxn + 1.U
      }
    }

    when(respExpected) {
      receivedTxnMask(respSlot) := respReceivedNext
      when(respCompletesSlot) {
        slotReady(respSlot) := true.B
        ackPulse := true.B
        ackRegId := respSlot
      }
    }

  }
}

object MatScaleRegistersMain extends App {
  ChiselStage.emitSystemVerilog(
    new MatScaleRegisters(MatParams(sM = 2, sN = 2, sK = 16), 5, 8),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/MatScaleRegisters"
    )
  )
}
