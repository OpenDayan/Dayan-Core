package rvtng.neomat

import chisel3._
import chisel3.util._
import rvtng.fpmath.signedFP._
import rvtng.utils.{URAMRange, WrappingCounter}
import xs.utils.queue.FastQueue

// 注意：该模块用于矩阵乘法后处理，包括简单激活、反量化、累加等操作
// 目前仅实现累加

class MatPostProcess(matParams: MatTaskConfig, resultParams: MatResultParams) extends Module {
  // ---------------------------------------------------------------------------
  // Static shape and external interfaces
  // ---------------------------------------------------------------------------
  require(resultParams.rows == matParams.cM && resultParams.cols == matParams.cN &&
    resultParams.wordBytes == matParams.channelWidth && resultParams.slotCount == matParams.countCTile &&
    resultParams.rowsPerBlock == matParams.resultRowsPerBlock,
    "Post-process interfaces must match the result configuration.")
  require(resultParams.slotCount == 4, "Post-process ordering requires four C slots.")
  private val collectorRowsPerBlock = resultParams.rowsPerBlock
  private val resultBlockCount = resultParams.blocksPerTile
  val cTileSize = resultParams.tileBytes
  val cReadTransactionCount = resultParams.readTransactionCount
  val log2CReadTransactionCount = resultParams.readPositionWidth
  val cWriteTransactionCount = resultParams.writeTransactionCount

  val io = IO(new Bundle {
    // 来自 Controller 的 Post-Process 指令
    val cmdIn = Flipped(Decoupled(new DPAPostProcessCmd(matParams)))
    // Post-Process 槽位分配接口
    val ppAlloc = Decoupled(Bool())

    // ppAlloc has already reserved every result block produced by this command.
    val result = Flipped(Valid(new MatResultRowBlock(matParams)))

    // Four-port C read: one 4-row block per response (half the old paired rate).
    val busRReq = Decoupled(new MatCReadReq(matParams, resultParams))
    val busRResp = Flipped(Decoupled(
      new MatCReadResp(resultParams)))

    // URAM 写回接口，低速率
    val busWReq = Decoupled(new MatCWriteReq(matParams))
    val busWResp = Input(new MatCWriteResp)

    // 完成信号
    val finish = Output(Bool())
  })

  class CReadBlockData extends Bundle {
    val data = Vec(collectorRowsPerBlock, Vec(matParams.cN, MatInnerSingedFP(matParams)))
  }

  // ---------------------------------------------------------------------------
  // Result ingress and globally reserved capacity
  // ---------------------------------------------------------------------------

  // One four-port response is one arithmetic block. Convert on ingress and
  // retain a single data queue from URAM response through accumulation.
  val busReadQ = Module(new FastQueue(new CReadBlockData, cReadTransactionCount)).io

  // The collector already presents one physical 4-row block.  Preserve that
  // shape in storage instead of broadcasting it across cM row queues and
  // decoding four row hits on every ingress beat.
  class ResultBlockData extends Bundle {
    val data = Vec(collectorRowsPerBlock, Vec(matParams.cN, MatInnerSingedFP(matParams)))
  }
  // Keep capacity for the same number of C tiles as the array shrinks.
  private val resultBlockQueueDepth = resultParams.resultQueueDepth
  require(resultBlockQueueDepth >= resultBlockCount,
    "MatPostProcess result queue must reserve at least one complete result tile.")
  private val resultBlockCapacityWidth = log2Ceil(resultBlockQueueDepth + 1)
  val resultBlockQ =
    Module(new FastQueue(new ResultBlockData, resultBlockQueueDepth)).io

  val resultOrderValid = RegInit(false.B)
  val previousRowBase = Reg(UInt(log2Ceil(matParams.cM).W))
  val previousCSlot = Reg(UInt(matParams.log2CountCTile.W))
  val previousLastInGroup = Reg(Bool())
  when(io.result.valid) {
    when(resultOrderValid) {
      val sameRowGroup = io.result.bits.rowBase === previousRowBase
      val nextRowGroup = previousRowBase === io.result.bits.rowBase + collectorRowsPerBlock.U
      val nextCohort = previousRowBase === 0.U &&
        io.result.bits.rowBase === (matParams.cM - collectorRowsPerBlock).U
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
    chisel3.assert(io.result.bits.rowBase < matParams.cM.U &&
      io.result.bits.rowBase(log2Ceil(collectorRowsPerBlock) - 1, 0) === 0.U,
      "MatPostProcess received a misaligned result row block.")
  }

  // The group-major transfer into this block queue is connected after command
  // metadata and C-read state have been prepared.
  val resultQ = Module(new FastQueue(new ResultBlockData, 2)).io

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

  // ---------------------------------------------------------------------------
  // Command storage, cohort descriptors, and pending-store hazards
  // ---------------------------------------------------------------------------
  private val pendingStoreDepth = 8
  private val pendingStorePtrWidth = log2Ceil(pendingStoreDepth)
  private val pendingStoreCountWidth = log2Ceil(pendingStoreDepth + 1)
  private val pendingStoreOffsetBits = resultParams.wordOffsetBits
  private val pendingStoreTagWidth = matParams.addrWidth - pendingStoreOffsetBits
  require(pendingStoreTagWidth > 0,
    "MatPostProcess C hazard tag must retain at least one address bit.")

  class BusWriteBlockMeta extends Bundle {
    val addr = Vec(matParams.resultRowsPerBlock, UInt(matParams.addrWidth.W))
    val swizzle = UInt(24.W)
    val uramRange = new URAMRange
    val clear = Bool()
    val commandLast = Bool()
    val last = Bool()
    val pendingIdx = UInt(pendingStorePtrWidth.W)
  }

  val busWriteAddrQ = Module(new FastQueue(new BusWriteBlockMeta, 2)).io

  class StoreReplayCmd extends Bundle {
    val addr = UInt(matParams.addrWidth.W)
    val stride = UInt(matParams.addrWidth.W)
    val swizzle = UInt(24.W)
    val uramRange = new URAMRange
    val clear = Bool()
    val last = Bool()
    val cSlot = UInt(matParams.log2CountCTile.W)
  }

  class StoreCohortDesc extends Bundle {
    val baseIdx = UInt(pendingStorePtrWidth.W)
    val activeCount = UInt(log2Ceil(matParams.countCTile + 1).W)
  }

  class CReadCohortDesc extends Bundle {
    val baseIdx = UInt(pendingStorePtrWidth.W)
    val activeCount = UInt(log2Ceil(matParams.countCTile + 1).W)
    // Indexed by command-table offset within the cohort, not physical C slot.
    val rmwMask = UInt(matParams.countCTile.W)
  }

  // Each command is stored once. Cohort descriptors replay consecutive table
  // entries in the same group-major order as the collector result stream.
  val storeCommandTable = Reg(Vec(pendingStoreDepth, new StoreReplayCmd))
  val storeCohortQ = Module(new Queue(new StoreCohortDesc, pendingStoreDepth)).io
  val storeAssemblyBase = Reg(UInt(pendingStorePtrWidth.W))
  val storeAssemblyCount =
    RegInit(0.U(log2Ceil(matParams.countCTile + 1).W))
  val storeAssemblyValid = RegInit(false.B)

  // C reads reuse the command table.  The shallow queue retains only the
  // independent replay cursor metadata instead of duplicating four commands.
  val cReadCohortQ = Module(new Queue(new CReadCohortDesc, 2)).io
  val cohortAssemblyMask = Reg(UInt(matParams.countCTile.W))
  val cohortAssemblySeen = RegInit(0.U(matParams.countCTile.W))
  val cohortAssemblyRmwMask = RegInit(0.U(matParams.countCTile.W))
  val cohortAssemblyValid = RegInit(false.B)

  // clear=false commands perform read-modify-write on C.  A following RMW of
  // the same C tile must not start before the older store reaches URAM,
  // otherwise conv R/S accumulation can read stale C and overwrite a partial
  // sum.  Different C tiles stay pipelined so large GEMM writeback is not
  // globally serialized.
  val pendingStoreTags = Reg(Vec(pendingStoreDepth,
    UInt(pendingStoreTagWidth.W)))
  val pendingStoreValid = RegInit(VecInit(Seq.fill(pendingStoreDepth)(false.B)))
  val pendingStoreHead = RegInit(0.U(pendingStorePtrWidth.W))
  val pendingStoreTail = RegInit(0.U(pendingStorePtrWidth.W))
  val pendingStoreCount = RegInit(0.U(pendingStoreCountWidth.W))

  class WriteRespToken extends Bundle {
    val pendingIdx = UInt(pendingStorePtrWidth.W)
    val commandLast = Bool()
    val last = Bool()
  }
  val writeRespTokenQ = Module(new Queue(new WriteRespToken,
    pendingStoreDepth * cWriteTransactionCount)).io
  writeRespTokenQ.deq.ready := io.busWResp.valid
  chisel3.assert(!io.busWResp.valid || writeRespTokenQ.deq.valid,
    "MatPostProcess observed a C-write response without a command token.")
  val writeRespFire = io.busWResp.valid && writeRespTokenQ.deq.valid
  when(writeRespFire) {
    chisel3.assert(io.busWResp.last === writeRespTokenQ.deq.bits.last,
      "MatPostProcess C-write response completion metadata mismatched its token.")
  }
  val storeCmdCompleted = writeRespFire &&
    writeRespTokenQ.deq.bits.commandLast
  when(storeCmdCompleted) {
    chisel3.assert(writeRespTokenQ.deq.bits.pendingIdx === pendingStoreHead,
      "MatPostProcess C-write commands completed out of allocation order.")
  }

  val incomingStoreTag =
    io.cmdIn.bits.addr(matParams.addrWidth - 1, pendingStoreOffsetBits)
  val pendingStoreConflict = VecInit.tabulate(pendingStoreDepth) { idx =>
    pendingStoreValid(idx) && pendingStoreTags(idx) === incomingStoreTag
  }.reduceTree(_ || _)
  val pendingStoreFull = pendingStoreCount === pendingStoreDepth.U
  val canAcceptStoreCmd = !pendingStoreFull
  val canAcceptRmwCmd = !pendingStoreConflict
  val incomingCohortBase =
    Mux(storeAssemblyValid, storeAssemblyBase, pendingStoreTail)
  val incomingCohortCount =
    Mux(storeAssemblyValid, storeAssemblyCount + 1.U, 1.U)
  val incomingCohortOffset =
    Mux(storeAssemblyValid, storeAssemblyCount, 0.U)
  val incomingCohortOffsetOH =
    UIntToOH(incomingCohortOffset, matParams.countCTile)
  val rmwMaskBefore = Mux(storeAssemblyValid, cohortAssemblyRmwMask, 0.U)
  val rmwMaskAfter = Mux(io.cmdIn.bits.clear,
    rmwMaskBefore, rmwMaskBefore | incomingCohortOffsetOH)

  storeCohortQ.enq.bits.baseIdx := incomingCohortBase
  storeCohortQ.enq.bits.activeCount := incomingCohortCount
  cReadCohortQ.enq.bits.baseIdx := incomingCohortBase
  cReadCohortQ.enq.bits.activeCount := incomingCohortCount
  cReadCohortQ.enq.bits.rmwMask := rmwMaskAfter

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
    val slotOH = UIntToOH(slot, matParams.countCTile)
    val seenBefore = Mux(cohortAssemblyValid, cohortAssemblySeen, 0.U)
    val seenAfter = seenBefore | slotOH
    val unseenActive = io.cmdIn.bits.activeMask & ~seenBefore
    chisel3.assert(
      io.cmdIn.bits.addr(pendingStoreOffsetBits - 1, 0) === 0.U,
      "MatPostProcess C command address must be URAM-word aligned.")
    chisel3.assert(io.cmdIn.bits.activeMask(slot),
      "MatPostProcess command slot is not active in its cohort mask.")
    chisel3.assert(unseenActive.orR && slot === PriorityEncoder(unseenActive),
      "MatPostProcess command cohort did not arrive in ascending active-slot order.")
    when(cohortAssemblyValid) {
      chisel3.assert(io.cmdIn.bits.activeMask === cohortAssemblyMask,
        "MatPostProcess command cohort changed its active mask mid-cohort.")
      chisel3.assert((cohortAssemblySeen & slotOH) === 0.U,
        "MatPostProcess command cohort repeated a C slot.")
    }
    when(io.cmdIn.bits.cohortLast) {
      chisel3.assert(seenAfter === io.cmdIn.bits.activeMask,
        "MatPostProcess command cohort ended before all active C slots arrived.")
      chisel3.assert(storeCohortQ.enq.bits.activeCount ===
        PopCount(io.cmdIn.bits.activeMask),
        "MatPostProcess store cohort descriptor active count mismatched its mask.")
    }
    cohortAssemblyMask := io.cmdIn.bits.activeMask
    cohortAssemblySeen := Mux(io.cmdIn.bits.cohortLast, 0.U, seenAfter)
    cohortAssemblyRmwMask := Mux(io.cmdIn.bits.cohortLast, 0.U, rmwMaskAfter)
    cohortAssemblyValid := !io.cmdIn.bits.cohortLast

    storeCommandTable(pendingStoreTail).addr := io.cmdIn.bits.addr
    storeCommandTable(pendingStoreTail).stride := io.cmdIn.bits.stride
    storeCommandTable(pendingStoreTail).swizzle := io.cmdIn.bits.swizzle
    storeCommandTable(pendingStoreTail).uramRange := io.cmdIn.bits.uramRange
    storeCommandTable(pendingStoreTail).clear := io.cmdIn.bits.clear
    storeCommandTable(pendingStoreTail).last := io.cmdIn.bits.last
    storeCommandTable(pendingStoreTail).cSlot := io.cmdIn.bits.slotInCohort
    when(!storeAssemblyValid) {
      storeAssemblyBase := pendingStoreTail
    }
    storeAssemblyCount := Mux(io.cmdIn.bits.cohortLast, 0.U,
      Mux(storeAssemblyValid, storeAssemblyCount + 1.U, 1.U))
    storeAssemblyValid := !io.cmdIn.bits.cohortLast

    pendingStoreTags(pendingStoreTail) := incomingStoreTag
    pendingStoreValid(pendingStoreTail) := true.B
    pendingStoreTail := pendingStoreTail + 1.U
  }
  when(storeCmdCompleted) {
    pendingStoreValid(pendingStoreHead) := false.B
    pendingStoreHead := pendingStoreHead + 1.U
  }
  when(io.cmdIn.fire =/= storeCmdCompleted) {
    pendingStoreCount := pendingStoreCount + io.cmdIn.fire.asUInt - storeCmdCompleted.asUInt
  }
  io.cmdIn.ready := cohortAssemblerReady && commandHazardReady

  // ---------------------------------------------------------------------------
  // Group-major C-read replay and response buffering
  // ---------------------------------------------------------------------------
  // Each response contains one C slot for one four-row group.  A one-entry
  // request queue registers the command-table lookup before the URAM checker.
  private val readGroupPositionWidth = resultParams.blockPositionWidth
  private val readCohortPositionWidth = math.max(1, log2Ceil(matParams.countCTile))
  val readGroupPosition = RegInit(0.U(readGroupPositionWidth.W))
  val readCohortPosition = RegInit(0.U(readCohortPositionWidth.W))
  val selectedReadGroup = (resultBlockCount - 1).U - readGroupPosition
  val selectedReadRowBase = selectedReadGroup * collectorRowsPerBlock.U
  val selectedReadPendingIdx =
    (cReadCohortQ.deq.bits.baseIdx + readCohortPosition)(pendingStorePtrWidth - 1, 0)
  val selectedReadCmd = storeCommandTable(selectedReadPendingIdx)
  val readRequestNeeded = cReadCohortQ.deq.bits.rmwMask(readCohortPosition)
  val readPosition = readGroupPosition * matParams.countCTile.U + selectedReadCmd.cSlot
  val readCohortLast =
    (readCohortPosition +& 1.U) === cReadCohortQ.deq.bits.activeCount
  val readGroupLast = readGroupPosition === (resultBlockCount - 1).U

  when(cReadCohortQ.deq.valid) {
    chisel3.assert(cReadCohortQ.deq.bits.activeCount =/= 0.U,
      "MatPostProcess selected an empty C-read cohort.")
  }
  when(cReadCohortQ.deq.valid && readRequestNeeded) {
    chisel3.assert(pendingStoreValid(selectedReadPendingIdx),
      "MatPostProcess selected a released RMW command for C-read replay.")
  }

  private val cReadFreeWidth = log2Ceil(cReadTransactionCount + 1)
  val cReadFree = RegInit(cReadTransactionCount.U(cReadFreeWidth.W))
  val cReadRelease = busReadQ.deq.fire
  val cReadCapacity = cReadFree =/= 0.U || cReadRelease

  val cReadReqQ = Module(new Queue(
    new MatCReadReq(matParams, resultParams), 1, pipe = true)).io
  cReadReqQ.enq.valid := cReadCohortQ.deq.valid && readRequestNeeded &&
    cReadCapacity
  cReadReqQ.enq.bits.position := readPosition
  cReadReqQ.enq.bits.addr :=
    selectedReadCmd.addr + selectedReadRowBase * selectedReadCmd.stride
  cReadReqQ.enq.bits.stride := selectedReadCmd.stride
  cReadReqQ.enq.bits.swizzle := selectedReadCmd.swizzle
  cReadReqQ.enq.bits.uramRange := selectedReadCmd.uramRange

  val readSchedulerStep = cReadCohortQ.deq.valid &&
    (!readRequestNeeded || cReadReqQ.enq.fire)
  cReadCohortQ.deq.ready := readSchedulerStep && readCohortLast && readGroupLast
  when(readSchedulerStep) {
    when(readCohortLast) {
      readCohortPosition := 0.U
      readGroupPosition := Mux(readGroupLast, 0.U, readGroupPosition + 1.U)
    }.otherwise {
      readCohortPosition := readCohortPosition + 1.U
    }
  }

  // URAM SyncBar retires channel responses in request order, so the returned
  // position does not need a second full-depth ordering FIFO in this module.
  io.busRReq.valid := cReadReqQ.deq.valid
  io.busRReq.bits := cReadReqQ.deq.bits
  cReadReqQ.deq.ready := io.busRReq.ready

  when(cReadReqQ.enq.fire =/= cReadRelease) {
    when(cReadReqQ.enq.fire) {
      chisel3.assert(cReadFree =/= 0.U,
        "MatPostProcess issued a C-read without reserved capacity.")
      cReadFree := cReadFree - 1.U
    }.otherwise {
      chisel3.assert(cReadFree =/= cReadTransactionCount.U,
        "MatPostProcess released an unreserved C-read entry.")
      cReadFree := cReadFree + 1.U
    }
  }

  io.busRResp.ready := busReadQ.enq.ready
  busReadQ.enq.valid := io.busRResp.valid
  for (row <- 0 until collectorRowsPerBlock) {
    busReadQ.enq.bits.data(row) := VecInit(
      io.busRResp.bits.data(row).map(SignedFPFrom(matParams.wE, matParams.wF, _)))
  }

  // ---------------------------------------------------------------------------
  // Result staging and group-major store-address replay
  // ---------------------------------------------------------------------------
  // The result, C-read, and store-address streams advance independently and
  // meet only at the arithmetic input. Their group-major ordering is identical.
  resultQ.enq.valid := resultBlockQ.deq.valid
  resultQ.enq.bits.data := resultBlockQ.deq.bits.data
  resultBlockQ.deq.ready := resultQ.enq.ready

  private val writeGroupPositionWidth = resultParams.blockPositionWidth
  private val storeReplaySlotWidth = math.max(1, log2Ceil(matParams.countCTile))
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
  val writeStreamLastGroup = writeGroupPosition === (resultBlockCount - 1).U
  val writeStreamLast = writeStreamLastGroup && selectedStoreSlotLast

  when(storeCohortQ.deq.valid) {
    chisel3.assert(selectedStoreValid,
      "MatPostProcess selected a released command-table entry for store replay.")
  }

  for (lane <- 0 until matParams.resultRowsPerBlock) {
    val row = (selectedRowBase + lane.U)(log2Ceil(matParams.cM) - 1, 0)
    busWriteAddrQ.enq.bits.addr(lane) := selectedStoreCmd.addr +
      row * selectedStoreCmd.stride
  }
  busWriteAddrQ.enq.valid := selectedStoreValid
  busWriteAddrQ.enq.bits.swizzle := selectedStoreCmd.swizzle
  busWriteAddrQ.enq.bits.uramRange := selectedStoreCmd.uramRange
  busWriteAddrQ.enq.bits.clear := selectedStoreCmd.clear
  busWriteAddrQ.enq.bits.commandLast := writeStreamLastGroup
  busWriteAddrQ.enq.bits.last := selectedStoreCmd.last &&
    writeStreamLast
  busWriteAddrQ.enq.bits.pendingIdx := selectedPendingIdx

  storeCohortQ.deq.ready :=
    busWriteAddrQ.enq.fire && writeStreamLastGroup && selectedStoreSlotLast
  when(busWriteAddrQ.enq.fire) {
    when(selectedStoreSlotLast) {
      storeReplaySlot := 0.U
      writeGroupPosition := WrappingCounter.increment(
        writeGroupPosition, true.B, resultBlockCount)
    }.otherwise {
      storeReplaySlot := storeReplaySlot + 1.U
    }
  }

  io.finish := writeRespFire &&
    writeRespTokenQ.deq.bits.last

  // ---------------------------------------------------------------------------
  // Accumulation pipeline, atomic C write, and response-token generation
  // ---------------------------------------------------------------------------
  class AtomicCWritePipeEntry extends Bundle {
    val req = new MatCWriteReq(matParams)
    val pendingIdx = UInt(pendingStorePtrWidth.W)
    val commandLast = Bool()
  }

  val atomicWriteIn = Wire(Decoupled(new AtomicCWritePipeEntry))
  val atomicWritePipe = Queue(Queue(atomicWriteIn, 1, true, false), 1, true, false)
  io.busWReq.valid := atomicWritePipe.valid && writeRespTokenQ.enq.ready
  io.busWReq.bits := atomicWritePipe.bits.req
  atomicWritePipe.ready := io.busWReq.ready && writeRespTokenQ.enq.ready

  val arithmeticInputsValid = resultQ.deq.valid && busWriteAddrQ.deq.valid &&
    (busWriteAddrQ.deq.bits.clear || busReadQ.deq.valid)
  private val arithmeticLaneCount = resultParams.arithmeticLaneCount
  val fpAddPipe = Module(new PipelinedSignedFPAdder(SignedFPAddConfig(
    inExpWidth = matParams.wE,
    inSigWidth = matParams.wF,
    outExpWidth = 8,
    outSigWidth = 24,
    lanes = arithmeticLaneCount
  )))
  // Match the six arithmetic stage slots and keep metadata ready independent
  // of the downstream write-channel ready chain.
  val arithmeticMetaQ = Module(new FastQueue(new BusWriteBlockMeta, 8)).io

  fpAddPipe.io.in.valid := arithmeticInputsValid && arithmeticMetaQ.enq.ready
  arithmeticMetaQ.enq.valid := arithmeticInputsValid && fpAddPipe.io.in.ready
  arithmeticMetaQ.enq.bits := busWriteAddrQ.deq.bits

  val zeroFp = Wire(MatInnerSingedFP(matParams))
  zeroFp.exp := (-(BigInt(1) << (matParams.wE - 1))).S(matParams.wE.W)
  zeroFp.frac := 0.S
  for (row <- 0 until matParams.resultRowsPerBlock; col <- 0 until matParams.cN) {
    val lane = row * matParams.cN + col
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
  atomicWriteIn.bits.commandLast := arithmeticMetaQ.deq.bits.commandLast
  for (row <- 0 until matParams.resultRowsPerBlock) {
    atomicWriteIn.bits.req.addr(row) := arithmeticMetaQ.deq.bits.addr(row)
    atomicWriteIn.bits.req.data(row) := VecInit.tabulate(matParams.cN) { col =>
      fpAddPipe.io.out.bits(row * matParams.cN + col)
    }.asTypeOf(atomicWriteIn.bits.req.data(row))
  }

  writeRespTokenQ.enq.valid := io.busWReq.fire
  writeRespTokenQ.enq.bits.pendingIdx := atomicWritePipe.bits.pendingIdx
  writeRespTokenQ.enq.bits.commandLast := atomicWritePipe.bits.commandLast
  writeRespTokenQ.enq.bits.last := io.busWReq.bits.last
}
