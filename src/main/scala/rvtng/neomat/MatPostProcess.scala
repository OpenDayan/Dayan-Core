package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import rvtng.fpmath.signedFP._
import rvtng.utils.{URAMRange, WrappingCounter}

// 注意：该模块用于矩阵乘法后处理，包括简单激活、反量化、累加等操作
// 目前仅实现累加

class MatPostProcess(params: MatParams) extends Module {
  private val collectorRowsPerBlock = 4
  private val resultBlockCount = (params.cM + collectorRowsPerBlock - 1) / collectorRowsPerBlock
  val cTileSize = params.cM * params.cN * 4
  private val cReadPairsPerGroup = (params.countCTile + 1) / 2
  val cReadTransactionCount = resultBlockCount * cReadPairsPerGroup
  val log2CReadTransactionCount = log2Ceil(cReadTransactionCount)
  val cWriteTransactionCount = (cTileSize + (params.busWriteChannel * params.channelWidth) - 1) /
    (params.busWriteChannel * params.channelWidth)
  val log2CWriteTransactionCount = log2Ceil(cWriteTransactionCount)
  require(params.cN * 4 == params.channelWidth,
    "MatPostProcess requires one FP32 C row per write channel.")
  require(collectorRowsPerBlock % params.busWriteChannel == 0,
    "MatPostProcess write channels must divide one collector row block.")

  require(params.cM % collectorRowsPerBlock == 0,
    "Collector ordering requires complete 4-row blocks.")
  require(params.busChannel == collectorRowsPerBlock * 2,
    "Paired C reads require two four-row halves on the read bus.")
  require(params.busWriteChannel == collectorRowsPerBlock,
    "Paired C reads require one write lane per collector row.")
  require(params.countCTile == 4,
    "Paired C reads currently require the four-slot collector cohort.")

  val io = IO(new Bundle {
    // 来自 Controller 的 Post-Process 指令
    val cmdIn = Flipped(Decoupled(new DPAPostProcessCmd(params)))
    // Post-Process 槽位分配接口
    val ppAlloc = Decoupled(Bool())

    // ppAlloc has already reserved every result block produced by this command.
    val result = Flipped(Valid(new MatResultRowBlock(params)))

    // URAM 读取接口，全速率
    val busRReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountCTile, log2CReadTransactionCount))
    val busRResp = Flipped(Decoupled(
      new MatCReadPairResp(params, log2CReadTransactionCount)))

    // URAM 写回接口，低速率
    val busWReq = Decoupled(new MatAtomicCWriteReq(params))
    val busWResp = Input(new MatInnerTileChannelWriteResp)

    // 完成信号
    val finish = Output(Bool())
  })

  class CReadPairEntry extends Bundle {
    val validMask = UInt(2.W)
    val data = Vec(2, Vec(collectorRowsPerBlock, Vec(params.cN, UInt(32.W))))
  }

  class CReadBlockData extends Bundle {
    val data = Vec(collectorRowsPerBlock, Vec(params.cN, MatInnerSingedFP(params)))
  }

  // Keep the deep response queue in raw FP32 form. Only the selected four-row
  // half is unpacked before entering the shallow arithmetic queues.
  val cReadPairQ = Module(new Queue(new CReadPairEntry, cReadTransactionCount)).io
  val busReadQ = Module(new Queue(new CReadBlockData, 2)).io

  // The collector already presents one physical 4-row block.  Preserve that
  // shape in storage instead of broadcasting it across cM row queues and
  // decoding four row hits on every ingress beat.
  class ResultBlockEntry extends Bundle {
    val data = Vec(collectorRowsPerBlock, Vec(params.cN, MatInnerSingedFP(params)))
  }
  class ResultBlockData extends Bundle {
    val data = Vec(collectorRowsPerBlock, Vec(params.cN, MatInnerSingedFP(params)))
  }
  private val resultBlockQueueDepth = 32
  require(resultBlockQueueDepth >= resultBlockCount,
    "MatPostProcess result queue must reserve at least one complete result tile.")
  private val resultBlockCapacityWidth = log2Ceil(resultBlockQueueDepth + 1)
  val resultBlockQ =
    Module(new Queue(new ResultBlockEntry, resultBlockQueueDepth)).io

  val resultOrderValid = RegInit(false.B)
  val previousRowBase = Reg(UInt(log2Ceil(params.cM).W))
  val previousCSlot = Reg(UInt(params.log2CountCTile.W))
  val previousLastInGroup = Reg(Bool())
  when(io.result.valid) {
    when(resultOrderValid) {
      val sameRowGroup = io.result.bits.rowBase === previousRowBase
      val nextRowGroup = previousRowBase === io.result.bits.rowBase + collectorRowsPerBlock.U
      val nextCohort = previousRowBase === 0.U &&
        io.result.bits.rowBase === (params.cM - collectorRowsPerBlock).U
      chisel3.assert(
        (sameRowGroup && !previousLastInGroup &&
          io.result.bits.cSlot > previousCSlot) ||
          ((nextRowGroup || nextCohort) && previousLastInGroup &&
            io.result.bits.cSlot <= previousCSlot),
        "MatPostProcess observed an out-of-order collector row block.")
    }
    resultOrderValid := true.B
    previousRowBase := io.result.bits.rowBase
    previousCSlot := io.result.bits.cSlot
    previousLastInGroup := io.result.bits.lastInGroup
  }
  resultBlockQ.enq.valid := io.result.valid
  resultBlockQ.enq.bits.data := io.result.bits.data
  chisel3.assert(!(resultBlockQ.enq.valid && !resultBlockQ.enq.ready),
    "MatPostProcess result block overflowed its reserved queue entry.")
  when(io.result.valid) {
    chisel3.assert(io.result.bits.rowBase < params.cM.U &&
      io.result.bits.rowBase(log2Ceil(collectorRowsPerBlock) - 1, 0) === 0.U,
      "MatPostProcess received a misaligned result row block.")
  }

  // The group-major transfer into this block queue is connected after command
  // metadata and C-read state have been prepared.
  val resultQ = Module(new Queue(new ResultBlockData, 2)).io

  // One ppAlloc reserves all row blocks that one command will eventually
  // produce. Result ingress consumes reservations, while dequeue returns
  // globally fungible capacity.
  val resultBlockFree =
    RegInit(resultBlockQueueDepth.U(resultBlockCapacityWidth.W))
  val resultBlockReservations =
    RegInit(0.U(resultBlockCapacityWidth.W))
  val resultBlockRelease = resultBlockQ.deq.fire
  val freeAfterRelease = resultBlockFree +& resultBlockRelease.asUInt
  io.ppAlloc.valid := freeAfterRelease >= resultBlockCount.U
  io.ppAlloc.bits := 0.B
  val allocatedEntries = Mux(io.ppAlloc.fire,
    resultBlockCount.U(resultBlockCapacityWidth.W),
    0.U(resultBlockCapacityWidth.W))
  when(io.ppAlloc.fire || resultBlockRelease) {
    chisel3.assert(freeAfterRelease >= allocatedEntries,
      "MatPostProcess allocated more global result-block entries than were free.")
    resultBlockFree := freeAfterRelease - allocatedEntries
  }

  val reservationsAfterAlloc = resultBlockReservations +& allocatedEntries
  when(io.ppAlloc.fire || io.result.valid) {
    chisel3.assert(!io.result.valid || reservationsAfterAlloc =/= 0.U,
      "MatPostProcess received a result block without a global reservation.")
    resultBlockReservations := reservationsAfterAlloc - io.result.valid.asUInt
  }
  chisel3.assert(resultBlockFree +& resultBlockReservations +&
    resultBlockQ.count === resultBlockQueueDepth.U,
    "MatPostProcess global result occupancy and reservations exceeded capacity.")
  private val pendingStoreDepth = 8
  private val pendingStorePtrWidth = log2Ceil(pendingStoreDepth)
  private val pendingStoreCountWidth = log2Ceil(pendingStoreDepth + 1)
  private val writeResponsesPerCmd = cWriteTransactionCount
  private val writeRespCountWidth = log2Ceil(writeResponsesPerCmd + 1)

  class BusWriteBlockMeta extends Bundle {
    val addr = Vec(params.busWriteChannel, UInt(params.addrWidth.W))
    val swizzle = UInt(24.W)
    val uramRange = new URAMRange
    val clear = Bool()
    val last = Bool()
    val pendingIdx = UInt(pendingStorePtrWidth.W)
  }

  val busWriteAddrQ = Module(new Queue(new BusWriteBlockMeta, 2)).io

  class CReadCohortEntry extends Bundle {
    val cmds = Vec(params.countCTile, new CReadCmd)
    val activeMask = UInt(params.countCTile.W)
  }

  class CReadCmd extends Bundle {
    val addr = UInt(params.addrWidth.W)
    val stride = UInt(params.addrWidth.W)
    val swizzle = UInt(24.W)
    val uramRange = new URAMRange
    val clear = Bool()
  }

  class StoreReplayCmd extends Bundle {
    val addr = UInt(params.addrWidth.W)
    val stride = UInt(params.addrWidth.W)
    val swizzle = UInt(24.W)
    val uramRange = new URAMRange
    val clear = Bool()
    val last = Bool()
  }

  class StoreCohortDesc extends Bundle {
    val baseIdx = UInt(pendingStorePtrWidth.W)
    val activeCount = UInt(log2Ceil(params.countCTile + 1).W)
  }

  // Each command is stored once. Cohort descriptors replay consecutive table
  // entries in the same group-major order as the collector result stream.
  val storeCommandTable = Reg(Vec(pendingStoreDepth, new StoreReplayCmd))
  val storeCohortQ = Module(new Queue(new StoreCohortDesc, pendingStoreDepth)).io
  val storeAssemblyBase = Reg(UInt(pendingStorePtrWidth.W))
  val storeAssemblyCount =
    RegInit(0.U(log2Ceil(params.countCTile + 1).W))
  val storeAssemblyValid = RegInit(false.B)

  // C-read commands are assembled by physical C slot and replayed by group.
  val cReadCohortQ = Module(new Queue(new CReadCohortEntry, 2)).io
  val cReadAssemblyCmds = Reg(Vec(params.countCTile, new CReadCmd))
  val cReadAssemblyMask = Reg(UInt(params.countCTile.W))
  val cReadAssemblySeen = RegInit(0.U(params.countCTile.W))
  val cReadAssemblyValid = RegInit(false.B)

  // clear=false commands perform read-modify-write on C.  A following RMW of
  // the same C tile must not start before the older store reaches URAM,
  // otherwise conv R/S accumulation can read stale C and overwrite a partial
  // sum.  Different C tiles stay pipelined so large GEMM writeback is not
  // globally serialized.
  val pendingStoreAddrs = Reg(Vec(pendingStoreDepth, UInt(params.addrWidth.W)))
  val pendingStoreValid = RegInit(VecInit(Seq.fill(pendingStoreDepth)(false.B)))
  val storeReplayDone = RegInit(VecInit(Seq.fill(pendingStoreDepth)(false.B)))
  val storeReplayCompletedByIdx = Wire(Vec(pendingStoreDepth, Bool()))
  storeReplayCompletedByIdx := VecInit(Seq.fill(pendingStoreDepth)(false.B))
  val pendingStoreResponses = RegInit(VecInit(Seq.fill(pendingStoreDepth)(
    0.U(writeRespCountWidth.W))))
  val pendingStoreHead = RegInit(0.U(pendingStorePtrWidth.W))
  val pendingStoreTail = RegInit(0.U(pendingStorePtrWidth.W))
  val pendingStoreCount = RegInit(0.U(pendingStoreCountWidth.W))

  class WriteRespToken extends Bundle {
    val pendingIdx = UInt(pendingStorePtrWidth.W)
    val last = Bool()
  }
  val writeRespTokenQ = Module(new Queue(new WriteRespToken,
    pendingStoreDepth * cWriteTransactionCount)).io
  writeRespTokenQ.deq.ready := io.busWResp.valid
  chisel3.assert(!io.busWResp.valid || writeRespTokenQ.deq.valid,
    "MatPostProcess observed a C-write response without a command token.")
  when(io.busWResp.valid && writeRespTokenQ.deq.valid) {
    chisel3.assert(io.busWResp.last === writeRespTokenQ.deq.bits.last,
      "MatPostProcess C-write response completion metadata mismatched its token.")
  }
  val responsesByPendingIdx = VecInit.tabulate(pendingStoreDepth) { pendingIdx =>
    io.busWResp.valid && writeRespTokenQ.deq.valid &&
      writeRespTokenQ.deq.bits.pendingIdx === pendingIdx.U
  }
  val storeCmdCompletedByIdx = Wire(Vec(pendingStoreDepth, Bool()))
  for (idx <- 0 until pendingStoreDepth) {
    val allocHere = io.cmdIn.fire && pendingStoreTail === idx.U
    val responseCount = responsesByPendingIdx(idx).asUInt
    val responsesBeforeReturn = Mux(allocHere,
      writeResponsesPerCmd.U, pendingStoreResponses(idx))
    storeCmdCompletedByIdx(idx) := responseCount =/= 0.U &&
      responsesBeforeReturn === responseCount
    when(allocHere || responseCount =/= 0.U) {
      chisel3.assert(responsesBeforeReturn >= responseCount,
        "MatPostProcess returned more C-write responses than were outstanding.")
      pendingStoreResponses(idx) := responsesBeforeReturn - responseCount
    }
  }
  val storeCmdCompleted = storeCmdCompletedByIdx.asUInt.orR
  chisel3.assert(PopCount(storeCmdCompletedByIdx) <= 1.U,
    "MatPostProcess completed multiple pending stores in one cycle.")
  when(storeCmdCompleted) {
    chisel3.assert(storeCmdCompletedByIdx(pendingStoreHead),
      "MatPostProcess C-write commands completed out of allocation order.")
  }

  val pendingStoreConflict = VecInit.tabulate(pendingStoreDepth) { idx =>
    pendingStoreValid(idx) && pendingStoreAddrs(idx) === io.cmdIn.bits.addr
  }.reduceTree(_ || _)
  val pendingStoreFull = pendingStoreCount === pendingStoreDepth.U
  val canAcceptStoreCmd = !pendingStoreFull
  val canAcceptRmwCmd = !pendingStoreConflict
  val incomingCReadCmd = Wire(new CReadCmd)
  incomingCReadCmd.addr := io.cmdIn.bits.addr
  incomingCReadCmd.stride := io.cmdIn.bits.stride
  incomingCReadCmd.swizzle := io.cmdIn.bits.swizzle
  incomingCReadCmd.uramRange := io.cmdIn.bits.uramRange
  incomingCReadCmd.clear := io.cmdIn.bits.clear
  val assembledCReadCmds = WireInit(cReadAssemblyCmds)
  assembledCReadCmds(io.cmdIn.bits.slotInCohort) := incomingCReadCmd
  cReadCohortQ.enq.bits.cmds := assembledCReadCmds
  cReadCohortQ.enq.bits.activeMask := io.cmdIn.bits.activeMask
  storeCohortQ.enq.bits.baseIdx :=
    Mux(storeAssemblyValid, storeAssemblyBase, pendingStoreTail)
  storeCohortQ.enq.bits.activeCount :=
    Mux(storeAssemblyValid, storeAssemblyCount + 1.U, 1.U)

  val commandHazardReady = canAcceptStoreCmd &
    (io.cmdIn.bits.clear || canAcceptRmwCmd)
  val cohortNeedsEnqueue = io.cmdIn.valid && commandHazardReady &&
    io.cmdIn.bits.cohortLast
  cReadCohortQ.enq.valid := cohortNeedsEnqueue && storeCohortQ.enq.ready
  storeCohortQ.enq.valid := cohortNeedsEnqueue && cReadCohortQ.enq.ready
  val cohortAssemblerReady = !io.cmdIn.bits.cohortLast ||
    (cReadCohortQ.enq.ready && storeCohortQ.enq.ready)

  when(io.cmdIn.fire) {
    val slot = io.cmdIn.bits.slotInCohort
    val slotOH = UIntToOH(slot, params.countCTile)
    val seenBefore = Mux(cReadAssemblyValid, cReadAssemblySeen, 0.U)
    val seenAfter = seenBefore | slotOH
    val unseenActive = io.cmdIn.bits.activeMask & ~seenBefore
    chisel3.assert(io.cmdIn.bits.activeMask(slot),
      "MatPostProcess command slot is not active in its cohort mask.")
    chisel3.assert(unseenActive.orR && slot === PriorityEncoder(unseenActive),
      "MatPostProcess command cohort did not arrive in ascending active-slot order.")
    when(cReadAssemblyValid) {
      chisel3.assert(io.cmdIn.bits.activeMask === cReadAssemblyMask,
        "MatPostProcess command cohort changed its active mask mid-cohort.")
      chisel3.assert((cReadAssemblySeen & slotOH) === 0.U,
        "MatPostProcess command cohort repeated a C slot.")
    }
    when(io.cmdIn.bits.cohortLast) {
      chisel3.assert(seenAfter === io.cmdIn.bits.activeMask,
        "MatPostProcess command cohort ended before all active C slots arrived.")
      chisel3.assert(storeCohortQ.enq.bits.activeCount ===
        PopCount(io.cmdIn.bits.activeMask),
        "MatPostProcess store cohort descriptor active count mismatched its mask.")
    }
    cReadAssemblyCmds(slot) := io.cmdIn.bits
    cReadAssemblyMask := io.cmdIn.bits.activeMask
    cReadAssemblySeen := Mux(io.cmdIn.bits.cohortLast, 0.U, seenAfter)
    cReadAssemblyValid := !io.cmdIn.bits.cohortLast

    storeCommandTable(pendingStoreTail).addr := io.cmdIn.bits.addr
    storeCommandTable(pendingStoreTail).stride := io.cmdIn.bits.stride
    storeCommandTable(pendingStoreTail).swizzle := io.cmdIn.bits.swizzle
    storeCommandTable(pendingStoreTail).uramRange := io.cmdIn.bits.uramRange
    storeCommandTable(pendingStoreTail).clear := io.cmdIn.bits.clear
    storeCommandTable(pendingStoreTail).last := io.cmdIn.bits.last
    when(!storeAssemblyValid) {
      storeAssemblyBase := pendingStoreTail
    }
    storeAssemblyCount := Mux(io.cmdIn.bits.cohortLast, 0.U,
      Mux(storeAssemblyValid, storeAssemblyCount + 1.U, 1.U))
    storeAssemblyValid := !io.cmdIn.bits.cohortLast

    pendingStoreAddrs(pendingStoreTail) := io.cmdIn.bits.addr
    pendingStoreValid(pendingStoreTail) := true.B
    storeReplayDone(pendingStoreTail) := false.B
    pendingStoreTail := pendingStoreTail + 1.U
  }
  when(storeCmdCompleted) {
    chisel3.assert(storeReplayDone(pendingStoreHead) ||
      storeReplayCompletedByIdx(pendingStoreHead),
      "MatPostProcess released a command-table entry before final-group replay.")
    pendingStoreValid(pendingStoreHead) := false.B
    pendingStoreHead := pendingStoreHead + 1.U
  }
  for (idx <- 0 until pendingStoreDepth) {
    when(storeReplayCompletedByIdx(idx)) {
      storeReplayDone(idx) := true.B
    }
  }
  when(io.cmdIn.fire =/= storeCmdCompleted) {
    pendingStoreCount := pendingStoreCount + io.cmdIn.fire.asUInt - storeCmdCompleted.asUInt
  }
  io.cmdIn.ready := cohortAssemblerReady && commandHazardReady

  // Group-major paired C-read scheduler. Each response contains two C slots
  // for the same four-row group and reserves one pairQ entry at request time.
  private val readGroupPositionWidth = math.max(1, log2Ceil(resultBlockCount))
  private val readPairPositionWidth = math.max(1, log2Ceil(cReadPairsPerGroup))
  val readGroupPosition = RegInit(0.U(readGroupPositionWidth.W))
  val readPairPosition = RegInit(0.U(readPairPositionWidth.W))
  val selectedReadGroup = (resultBlockCount - 1).U - readGroupPosition
  val selectedReadRowBase = selectedReadGroup * collectorRowsPerBlock.U
  val readSlot0 = (readPairPosition << 1)(params.log2CountCTile - 1, 0)
  val readSlot1 = readSlot0 + 1.U
  val readCmd0 = cReadCohortQ.deq.bits.cmds(readSlot0)
  val readCmd1 = cReadCohortQ.deq.bits.cmds(readSlot1)
  val readHalf0Active = cReadCohortQ.deq.bits.activeMask(readSlot0)
  val readHalf1Active = cReadCohortQ.deq.bits.activeMask(readSlot1)
  val readHalf0Valid = readHalf0Active && !readCmd0.clear
  val readHalf1Valid = readHalf1Active && !readCmd1.clear
  val readValidMask = Cat(readHalf1Valid, readHalf0Valid)
  val readRequestNeeded = readValidMask.orR
  val readPosition = readGroupPosition * cReadPairsPerGroup.U + readPairPosition

  when(cReadCohortQ.deq.valid && readHalf0Active && readHalf1Active) {
    chisel3.assert(readCmd0.stride === readCmd1.stride &&
      readCmd0.swizzle === readCmd1.swizzle &&
      readCmd0.uramRange.asUInt === readCmd1.uramRange.asUInt &&
      readCmd0.clear === readCmd1.clear,
      "MatPostProcess paired C-read commands disagree on shared attributes.")
  }

  private val cReadPairFreeWidth = log2Ceil(cReadTransactionCount + 1)
  val cReadPairFree = RegInit(cReadTransactionCount.U(cReadPairFreeWidth.W))
  val cReadPairRelease = cReadPairQ.deq.fire
  val cReadPairCapacity = cReadPairFree =/= 0.U || cReadPairRelease

  class CReadResponseToken extends Bundle {
    val position = UInt(log2CReadTransactionCount.W)
    val validMask = UInt(2.W)
  }
  val cReadResponseTokenQ =
    Module(new Queue(new CReadResponseToken, cReadTransactionCount)).io

  io.busRReq.valid := cReadCohortQ.deq.valid && readRequestNeeded &&
    cReadPairCapacity && cReadResponseTokenQ.enq.ready
  io.busRReq.bits.regId := 0.U
  io.busRReq.bits.position := readPosition
  io.busRReq.bits.addr := readCmd0.addr + selectedReadRowBase * readCmd0.stride
  io.busRReq.bits.addr1 := readCmd1.addr + selectedReadRowBase * readCmd1.stride
  io.busRReq.bits.pairedAddr := true.B
  io.busRReq.bits.stride := Mux(readHalf0Valid, readCmd0.stride, readCmd1.stride)
  io.busRReq.bits.swizzle := Mux(readHalf0Valid, readCmd0.swizzle, readCmd1.swizzle)
  io.busRReq.bits.uramRange := Mux(readHalf0Valid, readCmd0.uramRange, readCmd1.uramRange)
  io.busRReq.bits.portMask := Cat(
    Fill(collectorRowsPerBlock, readHalf1Valid),
    Fill(collectorRowsPerBlock, readHalf0Valid))
  io.busRReq.bits.byteMode := false.B
  io.busRReq.bits.dataType := NeoMatDataType.bf16
  io.busRReq.bits.wideK := false.B
  io.busRReq.bits.zeroPad.hiValid := true.B
  io.busRReq.bits.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))
  io.busRReq.bits.last := false.B

  cReadResponseTokenQ.enq.valid := io.busRReq.fire
  cReadResponseTokenQ.enq.bits.position := readPosition
  cReadResponseTokenQ.enq.bits.validMask := readValidMask

  val readPairLast = readPairPosition === (cReadPairsPerGroup - 1).U
  val readGroupLast = readGroupPosition === (resultBlockCount - 1).U
  val readSchedulerStep = cReadCohortQ.deq.valid &&
    (!readRequestNeeded || io.busRReq.fire)
  cReadCohortQ.deq.ready := readSchedulerStep && readPairLast && readGroupLast
  when(readSchedulerStep) {
    when(readPairLast) {
      readPairPosition := 0.U
      readGroupPosition := Mux(readGroupLast, 0.U, readGroupPosition + 1.U)
    }.otherwise {
      readPairPosition := readPairPosition + 1.U
    }
  }

  when(io.busRReq.fire =/= cReadPairRelease) {
    when(io.busRReq.fire) {
      chisel3.assert(cReadPairFree =/= 0.U,
        "MatPostProcess issued a paired C-read without reserved capacity.")
      cReadPairFree := cReadPairFree - 1.U
    }.otherwise {
      chisel3.assert(cReadPairFree =/= cReadTransactionCount.U,
        "MatPostProcess released an unreserved paired C-read entry.")
      cReadPairFree := cReadPairFree + 1.U
    }
  }

  io.busRResp.ready := cReadPairQ.enq.ready && cReadResponseTokenQ.deq.valid
  cReadResponseTokenQ.deq.ready := io.busRResp.fire
  cReadPairQ.enq.valid := io.busRResp.valid && cReadResponseTokenQ.deq.valid
  cReadPairQ.enq.bits.validMask := io.busRResp.bits.validMask
  cReadPairQ.enq.bits.data := io.busRResp.bits.data
  when(io.busRResp.valid) {
    chisel3.assert(cReadResponseTokenQ.deq.valid,
      "MatPostProcess observed a paired C-read response without a reservation token.")
  }
  when(io.busRResp.valid && cReadResponseTokenQ.deq.valid) {
    chisel3.assert(cReadResponseTokenQ.deq.bits.position === io.busRResp.bits.position &&
      cReadResponseTokenQ.deq.bits.validMask === io.busRResp.bits.validMask,
      "MatPostProcess paired C-read response order or mask mismatch.")
  }

  // The three streams advance independently and meet only at the arithmetic
  // input. Their group-major ordering remains identical.
  resultQ.enq.valid := resultBlockQ.deq.valid
  resultQ.enq.bits.data := resultBlockQ.deq.bits.data
  resultBlockQ.deq.ready := resultQ.enq.ready

  val cReadHalfSelect = RegInit(false.B)
  val selectedReadHalf = Mux(
    !cReadHalfSelect && !cReadPairQ.deq.bits.validMask(0),
    true.B,
    cReadHalfSelect)
  busReadQ.enq.valid := cReadPairQ.deq.valid
  for (row <- 0 until collectorRowsPerBlock) {
    val selectedRawRow = cReadPairQ.deq.bits.data(selectedReadHalf)(row)
    busReadQ.enq.bits.data(row) :=
      VecInit(selectedRawRow.map(SignedFPFrom(params.wE, params.wF, _)))
  }
  val selectedReadHasNext =
    !selectedReadHalf && cReadPairQ.deq.bits.validMask(1)
  cReadPairQ.deq.ready := busReadQ.enq.fire && !selectedReadHasNext
  when(busReadQ.enq.fire) {
    cReadHalfSelect := selectedReadHasNext
  }
  when(cReadPairQ.deq.valid) {
    chisel3.assert(cReadPairQ.deq.bits.validMask.orR,
      "MatPostProcess queued a C-read pair without a valid half.")
    chisel3.assert(cReadPairQ.deq.bits.validMask(selectedReadHalf),
      "MatPostProcess selected an invalid C-read half.")
  }

  private val writeGroupPositionWidth = math.max(1, log2Ceil(resultBlockCount))
  private val storeReplaySlotWidth = math.max(1, log2Ceil(params.countCTile))
  val writeGroupPosition = RegInit(0.U(writeGroupPositionWidth.W))
  val storeReplaySlot = RegInit(0.U(storeReplaySlotWidth.W))
  val selectedWriteGroup = (resultBlockCount - 1).U - writeGroupPosition
  val selectedPendingIdx =
    (storeCohortQ.deq.bits.baseIdx + storeReplaySlot)(pendingStorePtrWidth - 1, 0)
  val selectedStoreCmd = storeCommandTable(selectedPendingIdx)
  val selectedStoreValid = storeCohortQ.deq.valid &&
    pendingStoreValid(selectedPendingIdx)
  val selectedStoreSlotLast =
    (storeReplaySlot +& 1.U) === storeCohortQ.deq.bits.activeCount
  val selectedRowBase = selectedWriteGroup * collectorRowsPerBlock.U
  val selectedCmdClear = selectedStoreCmd.clear
  val writeStreamLastGroup = writeGroupPosition === (resultBlockCount - 1).U
  val writeStreamLast = writeStreamLastGroup && selectedStoreSlotLast

  when(storeCohortQ.deq.valid) {
    chisel3.assert(selectedStoreValid,
      "MatPostProcess selected a released command-table entry for store replay.")
  }

  for (lane <- 0 until params.busWriteChannel) {
    val row = (selectedRowBase + lane.U)(log2Ceil(params.cM) - 1, 0)
    busWriteAddrQ.enq.bits.addr(lane) := selectedStoreCmd.addr +
      row * selectedStoreCmd.stride
  }
  busWriteAddrQ.enq.valid := selectedStoreValid
  busWriteAddrQ.enq.bits.swizzle := selectedStoreCmd.swizzle
  busWriteAddrQ.enq.bits.uramRange := selectedStoreCmd.uramRange
  busWriteAddrQ.enq.bits.clear := selectedCmdClear
  busWriteAddrQ.enq.bits.last := selectedStoreCmd.last &&
    writeStreamLast
  busWriteAddrQ.enq.bits.pendingIdx := selectedPendingIdx

  storeCohortQ.deq.ready :=
    busWriteAddrQ.enq.fire && writeStreamLastGroup && selectedStoreSlotLast
  when(busWriteAddrQ.enq.fire) {
    when(writeStreamLastGroup) {
      storeReplayCompletedByIdx(selectedPendingIdx) := true.B
    }
    when(selectedStoreSlotLast) {
      storeReplaySlot := 0.U
      writeGroupPosition := WrappingCounter.increment(
        writeGroupPosition, true.B, resultBlockCount)
    }.otherwise {
      storeReplaySlot := storeReplaySlot + 1.U
    }
  }

  io.finish := io.busWResp.valid && writeRespTokenQ.deq.valid &&
    writeRespTokenQ.deq.bits.last

  class AtomicCWritePipeEntry extends Bundle {
    val req = new MatAtomicCWriteReq(params)
    val pendingIdx = UInt(pendingStorePtrWidth.W)
  }

  val atomicWriteIn = Wire(Decoupled(new AtomicCWritePipeEntry))
  val atomicWritePipe = Queue(Queue(atomicWriteIn, 1, true, false), 1, true, false)
  io.busWReq.valid := atomicWritePipe.valid && writeRespTokenQ.enq.ready
  io.busWReq.bits := atomicWritePipe.bits.req
  atomicWritePipe.ready := io.busWReq.ready && writeRespTokenQ.enq.ready

  val arithmeticInputsValid = resultQ.deq.valid && busWriteAddrQ.deq.valid &&
    (busWriteAddrQ.deq.bits.clear || busReadQ.deq.valid)
  private val arithmeticLaneCount = params.busWriteChannel * params.cN
  val fpAddPipe = Module(new PipelinedSignedFPAdder(SignedFPAddConfig(
    inExpWidth = params.wE,
    inSigWidth = params.wF,
    outExpWidth = 8,
    outSigWidth = 24,
    lanes = arithmeticLaneCount
  )))
  // Match the six arithmetic stage slots and keep metadata ready independent
  // of the downstream write-channel ready chain.
  val arithmeticMetaQ = Module(new Queue(new BusWriteBlockMeta, 8)).io

  fpAddPipe.io.in.valid := arithmeticInputsValid && arithmeticMetaQ.enq.ready
  arithmeticMetaQ.enq.valid := arithmeticInputsValid && fpAddPipe.io.in.ready
  arithmeticMetaQ.enq.bits := busWriteAddrQ.deq.bits

  val zeroFp = Wire(MatInnerSingedFP(params))
  zeroFp.exp := (-(BigInt(1) << (params.wE - 1))).S(params.wE.W)
  zeroFp.frac := 0.S
  for (row <- 0 until params.busWriteChannel; col <- 0 until params.cN) {
    val lane = row * params.cN + col
    fpAddPipe.io.in.bits.a(lane) := resultQ.deq.bits.data(row)(col)
    fpAddPipe.io.in.bits.b(lane) := Mux(
      busWriteAddrQ.deq.bits.clear,
      zeroFp,
      busReadQ.deq.bits.data(row)(col)
    )
  }

  val arithmeticInputFire = fpAddPipe.io.in.fire
  resultQ.deq.ready := arithmeticInputFire
  busReadQ.deq.ready := arithmeticInputFire && !busWriteAddrQ.deq.bits.clear
  busWriteAddrQ.deq.ready := arithmeticInputFire

  atomicWriteIn.valid := fpAddPipe.io.out.valid && arithmeticMetaQ.deq.valid
  fpAddPipe.io.out.ready := atomicWriteIn.ready && arithmeticMetaQ.deq.valid
  arithmeticMetaQ.deq.ready := atomicWriteIn.ready && fpAddPipe.io.out.valid
  atomicWriteIn.bits.req.swizzle := arithmeticMetaQ.deq.bits.swizzle
  atomicWriteIn.bits.req.uramRange := arithmeticMetaQ.deq.bits.uramRange
  atomicWriteIn.bits.req.last := arithmeticMetaQ.deq.bits.last
  atomicWriteIn.bits.pendingIdx := arithmeticMetaQ.deq.bits.pendingIdx
  for (row <- 0 until params.busWriteChannel) {
    atomicWriteIn.bits.req.addr(row) := arithmeticMetaQ.deq.bits.addr(row)
    atomicWriteIn.bits.req.data(row) := VecInit.tabulate(params.cN) { col =>
      fpAddPipe.io.out.bits(row * params.cN + col)
    }.asTypeOf(atomicWriteIn.bits.req.data(row))
  }

  writeRespTokenQ.enq.valid := io.busWReq.fire
  writeRespTokenQ.enq.bits.pendingIdx := atomicWritePipe.bits.pendingIdx
  writeRespTokenQ.enq.bits.last := io.busWReq.bits.last
}
