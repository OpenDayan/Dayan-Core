package rvtng.neodma

import chisel3._
import chisel3.util._
import rvtng.neouram.SwizzleAddr
import rvtng.neovec.LoopGenerator
import rvtng.utils.{RVTIntHandler, RVTIntPlacer, URAMRange}

class NeoDMATaskGen(params: NeoDMAParams) extends Module {
  require(
    params.uramParams.addrWidth <= RVTIntHandler.InfoWidth,
    s"URAM fault address must fit in ${RVTIntHandler.InfoWidth} interrupt info bits"
  )

  val taskIn = IO(Flipped(Decoupled(new NeoDMATask(params))))
  val squareOut = IO(Decoupled(new NeoDMASquare(params)))
  val readOut = IO(Decoupled(new NeoDMAReadRequest(params)))
  val release = IO(Flipped(Valid(UInt(params.rowCountBits.W))))

  private class SquareReadContext extends Bundle {
    val firstId = UInt(params.log2MaxOutStanding.W)
    val rows = UInt(params.rowCountBits.W)
    val realRows = UInt(params.rowCountBits.W)
    val transpose = UInt(3.W)
    val requestReadSize = UInt(6.W)
    val paddingValue = Vec(8, UInt(8.W))
    val srcBase = UInt(params.addressBits.W)
    val srcStride = UInt(28.W)
    val srcIsDram = Bool()
    val srcSwizzle = new NeoDMASwizzle
    val uramRange = new URAMRange
  }

  private val taskQueue = Module(
    new Queue(new NeoDMATask(params), entries = 2, pipe = false, flow = false)
  ).io
  taskQueue.enq <> taskIn

  private val taskValid = RegInit(false.B)
  private val task = Reg(new NeoDMATask(params))
  private val side = Reg(UInt(7.W))
  private val sideShift = Reg(UInt(3.W))
  private val realRows = Reg(UInt(params.rowCountBits.W))
  private val roundedRows = Reg(UInt(params.rowCountBits.W))
  private val dim0Extent = Reg(UInt(25.W))
  private val dim0Remaining = Reg(UInt(25.W))
  private val blockRowsRemaining = Reg(UInt(params.rowCountBits.W))
  private val realRowsRemaining = Reg(UInt(params.rowCountBits.W))
  private val useDim0Batch = Reg(Bool())
  private val dim0SrcOffset = Reg(UInt(params.addressBits.W))
  private val dim0DstOffset = Reg(UInt(params.addressBits.W))
  private val blockSrcOffset = Reg(UInt(params.addressBits.W))
  private val blockDstOffset = Reg(UInt(params.addressBits.W))

  private val uramPortBytes = params.beatBytes / 2
  private val uramPortOffsetBits = log2Ceil(uramPortBytes)
  private val uramPortAddressMask = ~((uramPortBytes - 1).U(params.uramParams.addrWidth.W))

  private class URAMAccessStatus extends Bundle {
    val rangeError = Bool()
    val rangeErrorAddress = UInt(params.uramParams.addrWidth.W)
    val alignError = Bool()
    val alignErrorAddress = UInt(params.uramParams.addrWidth.W)
  }

  private class DstURAMCheckContext extends Bundle {
    val base = UInt(params.addressBits.W)
    val stride = UInt(28.W)
    val rowsMinusOne = UInt(params.rowCountBits.W)
    val requestWriteSize = UInt(6.W)
    val swizzle = new NeoDMASwizzle
    val range = new URAMRange
  }

  private class DstURAMCheckMeta extends Bundle {
    val base = UInt(params.addressBits.W)
    val requestWriteSize = UInt(6.W)
    val swizzle = new NeoDMASwizzle
    val range = new URAMRange
  }

  private class ReadURAMCheckS1 extends Bundle {
    val address = UInt(params.addressBits.W)
    val physicalRemaining = UInt(params.rowCountBits.W)
    val swizzle = new NeoDMASwizzle
    val range = new URAMRange
  }

  private class ReadURAMCheckS2 extends Bundle {
    val firstPortAddress = UInt(params.addressBits.W)
    val lastPortAddress = UInt(params.addressBits.W)
    val swizzle = new NeoDMASwizzle
    val range = new URAMRange
  }

  private def swizzledUramAddress(address: UInt, swizzle: NeoDMASwizzle): UInt =
    SwizzleAddr(address, swizzle.s, swizzle.b, swizzle.m)(params.uramParams.addrWidth - 1, 0)

  private def uramRangeError(address: UInt, range: URAMRange): Bool = {
    val rangeIndex = if (params.uramParams.addrWidth <= 15) {
      0.U(range.lo.getWidth.W)
    } else {
      (address >> 15).pad(range.lo.getWidth)
    }
    rangeIndex < range.lo || rangeIndex >= range.hi
  }

  private def checkUramSpan(
    firstPortAddress: UInt,
    lastPortAddress: UInt,
    swizzle: NeoDMASwizzle,
    range: URAMRange
  ): URAMAccessStatus = {
    val firstUramAddress = swizzledUramAddress(firstPortAddress, swizzle)
    val lastUramAddress = swizzledUramAddress(lastPortAddress, swizzle)
    val firstPhysicalAddress = firstUramAddress & uramPortAddressMask
    val lastPhysicalAddress = lastUramAddress & uramPortAddressMask
    val firstRangeError = uramRangeError(firstPhysicalAddress, range)
    val firstAlignError = firstUramAddress(uramPortOffsetBits - 1, 0).orR

    val status = Wire(new URAMAccessStatus)
    status.rangeError := firstRangeError || uramRangeError(lastPhysicalAddress, range)
    status.rangeErrorAddress := Mux(firstRangeError, firstPhysicalAddress, lastPhysicalAddress)
    status.alignError := firstAlignError || lastUramAddress(uramPortOffsetBits - 1, 0).orR
    status.alignErrorAddress := Mux(firstAlignError, firstUramAddress, lastUramAddress)
    status
  }

  private val outerAdvance = Wire(Bool())
  private val outerLoop = LoopGenerator(
    taskQueue.deq.fire,
    outerAdvance,
    Seq(task.control.dim1, task.control.dim2),
    Seq(taskQueue.deq.bits.src, taskQueue.deq.bits.dst),
    Seq(
      Seq(task.control.inDim1Stride, task.control.outDim1Stride),
      Seq(task.control.inDim2Stride, task.control.outDim2Stride)
    )
  )
  private val outerBases = outerLoop._2
  private val outerLast = outerLoop._3

  private val allocateHead = RegInit(0.U(params.log2MaxOutStanding.W))
  private val freeTransactions = RegInit(params.maxOutStanding.U(params.rowCountBits.W))

  // 方阵边长和循环范围在任务装载时计算，运行阶段只维护 remaining 状态。
  // 这与 LoopGenerator 的 lastDim 模式一致，避免每个批次都从 task.control
  // 重建 roundedRows，再通过终止判断扇出到全部地址状态。
  private val incomingControl = taskQueue.deq.bits.control
  private val incomingSide = (params.beatBytes.U(7.W) >> incomingControl.transpose)(6, 0)
  private val incomingRealRows = incomingControl.block +& 1.U
  private val incomingRequestedRows = incomingControl.blockPadding +& 1.U
  private val incomingCoveredRows = Mux(
    incomingRealRows > incomingRequestedRows,
    incomingRealRows,
    incomingRequestedRows
  )
  private val incomingMinimumRows = Mux(
    incomingCoveredRows > incomingSide,
    incomingCoveredRows,
    incomingSide
  )
  private val incomingSideShift = params.maxTranspose.U - incomingControl.transpose
  private val incomingRoundedRows = (
    ((incomingMinimumRows + incomingSide - 1.U) >> incomingSideShift) << incomingSideShift
  )(params.rowCountBits - 1, 0)
  private val incomingDim0Extent = incomingControl.dim0 +& 1.U
  private val incomingUseDim0Batch = incomingControl.transpose === params.maxTranspose.U &&
    incomingControl.block === 0.U && incomingControl.blockPadding === 0.U

  private val srcDimBase = outerBases(0) + dim0SrcOffset
  private val dstDimBase = outerBases(1) + dim0DstOffset

  // 单行方阵允许把连续的零维请求合并为一个批次。
  // 每个无转置批次按一个物理读突发的 ID 容量切分。这样后续批次可在当前批次
  // 从 ROTB 输出时继续填充；非对齐输入预留一个额外的首/尾数据拍。
  private val maxBatchTransactions = params.maxBurstLen.U(params.rowCountBits.W)
  private val maxUnalignedRows = Math.max(1, params.maxBurstLen - 1)
  private val candidateSrcStride = Mux(useDim0Batch, task.control.inDim0Stride, task.control.inBlockStride)
  private val candidateDstStride = Mux(useDim0Batch, task.control.outDim0Stride, task.control.outBlockStride)
  private val candidateSrcBase = srcDimBase + Mux(useDim0Batch, 0.U, blockSrcOffset)
  private val candidateDstBase = dstDimBase + Mux(useDim0Batch, 0.U, blockDstOffset)

  private val candidateHasReal = useDim0Batch || realRowsRemaining =/= 0.U
  private val candidateOffset = candidateSrcBase(params.byteOffsetBits - 1, 0)
  private val candidateUnaligned = candidateHasReal && candidateOffset.orR
  private val logicalRemaining = Mux(useDim0Batch, dim0Remaining, blockRowsRemaining)
  private val logicalLimit = Mux(
    logicalRemaining > maxBatchTransactions,
    maxBatchTransactions,
    logicalRemaining
  )

  // 非对齐输入多占一个物理标识符，且不能与本方阵中的填充行混用。
  private val realLimited = Mux(
    candidateUnaligned && !useDim0Batch && logicalLimit > realRowsRemaining,
    realRowsRemaining,
    logicalLimit
  )
  private val physicalCapacity = Mux(
    candidateUnaligned,
    maxUnalignedRows.U,
    maxBatchTransactions
  )
  private val capacityLimited = Mux(realLimited > physicalCapacity, physicalCapacity, realLimited)

  // 非连续且非对齐的行无法共享首尾数据拍；步长会改变对齐时也逐行重新判定。
  private val strideOffset = candidateSrcStride(params.byteOffsetBits - 1, 0)
  private val canGroupRows = Mux(candidateOffset.orR,
    candidateSrcStride === params.beatBytes.U,
    !strideOffset.orR)
  private val splitsRealFromPadding = candidateUnaligned && !useDim0Batch &&
    logicalLimit > realRowsRemaining
  // 动态 realRows 跳转仅在输入输出均连续时合并；其它 stride 逐行推进地址。
  private val canAdvanceSplit = candidateSrcStride === params.beatBytes.U &&
    candidateDstStride === params.beatBytes.U
  private val forceSingleRow = task.control.transpose === params.maxTranspose.U && candidateHasReal &&
    (!canGroupRows || (splitsRealFromPadding && !canAdvanceSplit))
  private val blockBatchRows = Mux(forceSingleRow, 1.U, capacityLimited)
  private val candidateRows = Mux(
    task.control.transpose === params.maxTranspose.U,
    blockBatchRows,
    side
  )(params.rowCountBits - 1, 0)
  private val blockRealRows = Mux(
    realRowsRemaining > candidateRows,
    candidateRows,
    realRowsRemaining
  )
  private val candidateRealRows = Mux(useDim0Batch, candidateRows, blockRealRows)(params.rowCountBits - 1, 0)
  private val candidateTransactionCount = candidateRows + candidateUnaligned.asUInt

  private val blockEnds = candidateRows === blockRowsRemaining
  private val dim0Ends = candidateRows === dim0Remaining
  private val finishesDim0 = Mux(
    useDim0Batch,
    dim0Ends,
    blockEnds && dim0Remaining === 1.U
  )
  private val candidateLast = finishesDim0 && outerLast

  private val paddingBytes = VecInit.tabulate(8) { i =>
    task.control.paddingValue(8 * i + 7, 8 * i)
  }

  private val readContextQueue = Module(
    // Do not let completion arithmetic feed back into square allocation through
    // Queue's pipe-ready bypass. Two entries still sustain one context per cycle;
    // disabling pipe only adds buffering latency when the FIFO was completely full.
    new Queue(new SquareReadContext, entries = 2, pipe = false, flow = false)
  ).io
  private val releasedTransactions = Mux(release.valid, release.bits, 0.U)
  private val availableTransactions = freeTransactions +& releasedTransactions
  private val hasTransactionSpace = availableTransactions >= candidateTransactionCount

  // Square 描述符和读上下文原子提交，避免两条流水的顺序发生偏离。
  squareOut.valid := taskValid && hasTransactionSpace && readContextQueue.enq.ready
  squareOut.bits.firstId := allocateHead
  squareOut.bits.rows := candidateRows
  squareOut.bits.transactionCount := candidateTransactionCount
  squareOut.bits.transpose := task.control.transpose
  squareOut.bits.requestWriteSize := task.control.requestWriteSize
  squareOut.bits.dstBase := candidateDstBase
  squareOut.bits.dstStride := candidateDstStride
  squareOut.bits.dstIsDram := task.dstIsDram
  squareOut.bits.dstSwizzle.s := task.control.uramWriteSwizzle(7, 0)
  squareOut.bits.dstSwizzle.b := task.control.uramWriteSwizzle(15, 8)
  squareOut.bits.dstSwizzle.m := task.control.uramWriteSwizzle(23, 16)
  squareOut.bits.last := candidateLast && task.notifyCompletion

  // 写侧范围检查独立做成两级满吞吐流水。第一拍切断 candidateRows 的生成
  // 路径，第二拍只计算行偏移乘积，避免把乘法、地址加法和中断判断串联。
  private val dstCheckInput = Wire(new DstURAMCheckContext)
  dstCheckInput.base := candidateDstBase
  dstCheckInput.stride := candidateDstStride
  dstCheckInput.rowsMinusOne := candidateRows - 1.U
  dstCheckInput.requestWriteSize := task.control.requestWriteSize
  dstCheckInput.swizzle := squareOut.bits.dstSwizzle
  dstCheckInput.range := task.uramRange

  private val dstCheckIssue = squareOut.fire && !task.dstIsDram
  private val dstCheckS1Valid = RegNext(dstCheckIssue, false.B)
  private val dstCheckS1 = RegEnable(dstCheckInput, dstCheckIssue)

  private val dstRowOffsetS1 = Wire(UInt(params.addressBits.W))
  dstRowOffsetS1 := dstCheckS1.rowsMinusOne * dstCheckS1.stride
  private val dstRowOffsetS2 = RegEnable(dstRowOffsetS1, dstCheckS1Valid)
  private val dstCheckMetaS1 = Wire(new DstURAMCheckMeta)
  dstCheckMetaS1.base := dstCheckS1.base
  dstCheckMetaS1.requestWriteSize := dstCheckS1.requestWriteSize
  dstCheckMetaS1.swizzle := dstCheckS1.swizzle
  dstCheckMetaS1.range := dstCheckS1.range
  private val dstCheckMetaS2 = RegEnable(dstCheckMetaS1, dstCheckS1Valid)
  private val dstCheckS2Valid = RegNext(dstCheckS1Valid, false.B)

  // URAM 输出按 32-byte Port 发射，检查方阵首尾实际覆盖的 Port。
  private val lastDstRowAddress = dstCheckMetaS2.base + dstRowOffsetS2
  private val firstDstPortAddress =
    dstCheckMetaS2.base & ~((uramPortBytes - 1).U(params.addressBits.W))
  private val lastDstByteAddress = Wire(UInt(params.addressBits.W))
  lastDstByteAddress := lastDstRowAddress + dstCheckMetaS2.requestWriteSize
  private val lastDstPortAddress =
    lastDstByteAddress & ~((uramPortBytes - 1).U(params.addressBits.W))
  private val dstUramAccess = checkUramSpan(
    firstDstPortAddress,
    lastDstPortAddress,
    dstCheckMetaS2.swizzle,
    dstCheckMetaS2.range
  )

  readContextQueue.enq.valid := squareOut.fire
  readContextQueue.enq.bits.firstId := squareOut.bits.firstId
  readContextQueue.enq.bits.rows := candidateRows
  readContextQueue.enq.bits.realRows := candidateRealRows
  readContextQueue.enq.bits.transpose := task.control.transpose
  readContextQueue.enq.bits.requestReadSize := task.control.requestReadSize
  readContextQueue.enq.bits.paddingValue := paddingBytes
  readContextQueue.enq.bits.srcBase := candidateSrcBase
  readContextQueue.enq.bits.srcStride := candidateSrcStride
  readContextQueue.enq.bits.srcIsDram := task.srcIsDram
  readContextQueue.enq.bits.srcSwizzle.s := task.control.uramReadSwizzle(7, 0)
  readContextQueue.enq.bits.srcSwizzle.b := task.control.uramReadSwizzle(15, 8)
  readContextQueue.enq.bits.srcSwizzle.m := task.control.uramReadSwizzle(23, 16)
  readContextQueue.enq.bits.uramRange := task.uramRange

  private val squareIssue = squareOut.fire
  private val taskFinishes = squareIssue && candidateLast
  taskQueue.deq.ready := !taskValid || taskFinishes
  outerAdvance := squareIssue && finishesDim0

  private val srcBlockStride = Wire(UInt(params.addressBits.W))
  private val dstBlockStride = Wire(UInt(params.addressBits.W))
  private val srcDim0Stride = Wire(UInt(params.addressBits.W))
  private val dstDim0Stride = Wire(UInt(params.addressBits.W))
  srcBlockStride := candidateSrcStride
  dstBlockStride := candidateDstStride
  srcDim0Stride := task.control.inDim0Stride
  dstDim0Stride := task.control.outDim0Stride

  // 非末批只占一个最大突发；非对齐批次少一个逻辑行，为额外物理拍留出 ID。
  private val srcFullBatchAdvance = Wire(UInt(params.addressBits.W))
  private val dstFullBatchAdvance = Wire(UInt(params.addressBits.W))
  private val srcDim0FullBatchAdvance = Wire(UInt(params.addressBits.W))
  private val dstDim0FullBatchAdvance = Wire(UInt(params.addressBits.W))
  private val srcUnalignedBatchAdvance = Wire(UInt(params.addressBits.W))
  private val dstUnalignedBatchAdvance = Wire(UInt(params.addressBits.W))
  private val srcDim0UnalignedBatchAdvance = Wire(UInt(params.addressBits.W))
  private val dstDim0UnalignedBatchAdvance = Wire(UInt(params.addressBits.W))
  srcFullBatchAdvance := srcBlockStride * params.maxBurstLen.U
  dstFullBatchAdvance := dstBlockStride * params.maxBurstLen.U
  srcDim0FullBatchAdvance := srcDim0Stride * params.maxBurstLen.U
  dstDim0FullBatchAdvance := dstDim0Stride * params.maxBurstLen.U
  srcUnalignedBatchAdvance := srcBlockStride * maxUnalignedRows.U
  dstUnalignedBatchAdvance := dstBlockStride * maxUnalignedRows.U
  srcDim0UnalignedBatchAdvance := srcDim0Stride * maxUnalignedRows.U
  dstDim0UnalignedBatchAdvance := dstDim0Stride * maxUnalignedRows.U

  private val srcSideAdvance = Wire(UInt(params.addressBits.W))
  private val dstSideAdvance = Wire(UInt(params.addressBits.W))
  private val contiguousSplitAdvance = Wire(UInt(params.addressBits.W))
  srcSideAdvance := srcBlockStride << sideShift
  dstSideAdvance := dstBlockStride << sideShift
  contiguousSplitAdvance := candidateRows << params.byteOffsetBits

  private val blockSrcAdvance = Mux(
    task.control.transpose =/= params.maxTranspose.U,
    srcSideAdvance,
    Mux(
      forceSingleRow,
      srcBlockStride,
      Mux(
        splitsRealFromPadding,
        contiguousSplitAdvance,
        Mux(candidateUnaligned, srcUnalignedBatchAdvance, srcFullBatchAdvance)
      )
    )
  )
  private val blockDstAdvance = Mux(
    task.control.transpose =/= params.maxTranspose.U,
    dstSideAdvance,
    Mux(
      forceSingleRow,
      dstBlockStride,
      Mux(
        splitsRealFromPadding,
        contiguousSplitAdvance,
        Mux(candidateUnaligned, dstUnalignedBatchAdvance, dstFullBatchAdvance)
      )
    )
  )
  private val dim0SrcAdvance = Mux(
    forceSingleRow,
    srcDim0Stride,
    Mux(candidateUnaligned, srcDim0UnalignedBatchAdvance, srcDim0FullBatchAdvance)
  )
  private val dim0DstAdvance = Mux(
    forceSingleRow,
    dstDim0Stride,
    Mux(candidateUnaligned, dstDim0UnalignedBatchAdvance, dstDim0FullBatchAdvance)
  )

  when(taskQueue.deq.fire) {
    taskValid := true.B
    task := taskQueue.deq.bits
    side := incomingSide
    sideShift := incomingSideShift
    realRows := incomingRealRows
    roundedRows := incomingRoundedRows
    dim0Extent := incomingDim0Extent
    dim0Remaining := incomingDim0Extent
    blockRowsRemaining := incomingRoundedRows
    realRowsRemaining := incomingRealRows
    useDim0Batch := incomingUseDim0Batch
    dim0SrcOffset := 0.U
    dim0DstOffset := 0.U
    blockSrcOffset := 0.U
    blockDstOffset := 0.U
    assert(taskQueue.deq.bits.control.transpose <= params.maxTranspose.U)
  }.elsewhen(squareIssue) {
    when(candidateLast) {
      taskValid := false.B
    }.elsewhen(useDim0Batch) {
      when(dim0Ends) {
        dim0Remaining := dim0Extent
        dim0SrcOffset := 0.U
        dim0DstOffset := 0.U
      }.otherwise {
        dim0Remaining := dim0Remaining - candidateRows
        dim0SrcOffset := dim0SrcOffset + dim0SrcAdvance
        dim0DstOffset := dim0DstOffset + dim0DstAdvance
      }
    }.elsewhen(blockEnds) {
      blockRowsRemaining := roundedRows
      realRowsRemaining := realRows
      blockSrcOffset := 0.U
      blockDstOffset := 0.U
      when(dim0Remaining === 1.U) {
        dim0Remaining := dim0Extent
        dim0SrcOffset := 0.U
        dim0DstOffset := 0.U
      }.otherwise {
        dim0Remaining := dim0Remaining - 1.U
        dim0SrcOffset := dim0SrcOffset + srcDim0Stride
        dim0DstOffset := dim0DstOffset + dstDim0Stride
      }
    }.otherwise {
      blockRowsRemaining := blockRowsRemaining - candidateRows
      realRowsRemaining := realRowsRemaining - candidateRealRows
      blockSrcOffset := blockSrcOffset + blockSrcAdvance
      blockDstOffset := blockDstOffset + blockDstAdvance
    }
  }

  when(squareIssue) {
    allocateHead := allocateHead + candidateTransactionCount

    when(useDim0Batch) {
      assert(candidateRows <= dim0Remaining)
    }.otherwise {
      assert(candidateRows <= blockRowsRemaining)
      assert(candidateRealRows <= realRowsRemaining)
    }

    when(useDim0Batch && !dim0Ends && !forceSingleRow) {
      assert(candidateRows === Mux(
        candidateUnaligned,
        maxUnalignedRows.U,
        params.maxBurstLen.U
      ))
    }
    when(!useDim0Batch && !blockEnds && task.control.transpose === params.maxTranspose.U && !forceSingleRow) {
      when(splitsRealFromPadding) {
        assert(canAdvanceSplit)
      }.otherwise {
        assert(candidateRows === Mux(
          candidateUnaligned,
          maxUnalignedRows.U,
          params.maxBurstLen.U
        ))
      }
    }

    when(task.control.transpose =/= params.maxTranspose.U) {
      assert(candidateSrcBase(params.byteOffsetBits - 1, 0) === 0.U)
      assert(candidateDstBase(params.byteOffsetBits - 1, 0) === 0.U)
      assert(candidateSrcStride(params.byteOffsetBits - 1, 0) === 0.U)
      assert(candidateDstStride(params.byteOffsetBits - 1, 0) === 0.U)
    }
  }

  private val context = readContextQueue.deq
  private val issueRow = Reg(UInt(params.rowCountBits.W))
  private val issuePhysical = Reg(UInt(params.rowCountBits.W))
  private val issueAddress = Reg(UInt(params.addressBits.W))

  // 连续地址合并为长请求，非连续地址仍保证单行的非对齐访问成组发出。
  private val sourceContiguous = context.bits.srcStride === params.beatBytes.U
  private val runAddress = Mux(sourceContiguous || issueRow === 0.U, context.bits.srcBase, issueAddress)
  private val runOffset = runAddress(params.byteOffsetBits - 1, 0)
  private val runRows = Mux(sourceContiguous, context.bits.realRows, 1.U)
  private val runPhysicalBeats = runRows + runOffset.orR
  private val alignedRunAddress = Cat(
    runAddress(params.addressBits - 1, params.byteOffsetBits),
    0.U(params.byteOffsetBits.W)
  )
  private val physicalAddress = alignedRunAddress + (issuePhysical << params.byteOffsetBits)
  private val physicalRemaining = runPhysicalBeats - issuePhysical
  private val beatsToPage = 64.U(7.W) - physicalAddress(11, params.byteOffsetBits)
  private val burstLimit = params.maxBurstLen.U(params.burstCountBits.W)
  private val pageLimited = Mux(physicalRemaining < beatsToPage, physicalRemaining, beatsToPage)
  private val requestBeats = Mux(pageLimited < burstLimit, pageLimited, burstLimit)
  private val paddingRemaining = context.bits.rows - issueRow
  private val paddingBeats = Mux(paddingRemaining < burstLimit, paddingRemaining, burstLimit)

  private val hasMemoryRead = context.valid && issueRow < context.bits.realRows
  private val hasPaddingRead = context.valid && !hasMemoryRead && issueRow < context.bits.rows
  readOut.valid := hasMemoryRead || hasPaddingRead
  readOut.bits.addr := physicalAddress
  readOut.bits.beatsMinusOne := requestBeats - 1.U
  readOut.bits.firstTransactionId := context.bits.firstId + Mux(
    sourceContiguous,
    issuePhysical,
    issueRow + issuePhysical
  )
  readOut.bits.meta.requestReadSize := context.bits.requestReadSize
  readOut.bits.meta.paddingValue := context.bits.paddingValue
  readOut.bits.meta.transpose := context.bits.transpose
  readOut.bits.meta.firstId := context.bits.firstId
  readOut.bits.meta.offset := runOffset
  readOut.bits.source := Mux(context.bits.srcIsDram, NeoDMAReadSource.dram, NeoDMAReadSource.uram)
  readOut.bits.swizzle := context.bits.srcSwizzle

  when(hasPaddingRead) {
    readOut.bits.addr := 0.U
    readOut.bits.beatsMinusOne := paddingBeats - 1.U
    readOut.bits.firstTransactionId := context.bits.firstId + issueRow
    readOut.bits.meta.offset := 0.U
    readOut.bits.source := NeoDMAReadSource.padding
    readOut.bits.swizzle := 0.U.asTypeOf(readOut.bits.swizzle)
  }

  private val uramReadFire = readOut.fire && readOut.bits.source === NeoDMAReadSource.uram

  // 读请求生成、末 Port 地址计算和 swizzle 检查分为三段。异常流水不参与
  // readOut 反压，因此连续 URAM 请求仍可保持每周期一项。
  private val readCheckS1Input = Wire(new ReadURAMCheckS1)
  readCheckS1Input.address := physicalAddress
  readCheckS1Input.physicalRemaining := physicalRemaining
  readCheckS1Input.swizzle := context.bits.srcSwizzle
  readCheckS1Input.range := context.bits.uramRange
  private val readCheckS1Valid = RegNext(uramReadFire, false.B)
  private val readCheckS1 = RegEnable(readCheckS1Input, uramReadFire)

  private val readCheckBeatsToPage =
    64.U(7.W) - readCheckS1.address(11, params.byteOffsetBits)
  private val readCheckPageLimited = Mux(
    readCheckS1.physicalRemaining < readCheckBeatsToPage,
    readCheckS1.physicalRemaining,
    readCheckBeatsToPage
  )
  private val readCheckRequestBeats = Mux(
    readCheckPageLimited < burstLimit,
    readCheckPageLimited,
    burstLimit
  )
  private val readCheckS2Input = Wire(new ReadURAMCheckS2)
  readCheckS2Input.firstPortAddress := readCheckS1.address
  readCheckS2Input.lastPortAddress := readCheckS1.address +
    ((readCheckRequestBeats - 1.U) << params.byteOffsetBits) + uramPortBytes.U
  readCheckS2Input.swizzle := readCheckS1.swizzle
  readCheckS2Input.range := readCheckS1.range
  private val readCheckS2Valid = RegNext(readCheckS1Valid, false.B)
  private val readCheckS2 = RegEnable(readCheckS2Input, readCheckS1Valid)

  private val readUramAccess = checkUramSpan(
    readCheckS2.firstPortAddress,
    readCheckS2.lastPortAddress,
    readCheckS2.swizzle,
    readCheckS2.range
  )

  private val uramWriteFire = dstCheckS2Valid
  RVTIntPlacer(
    "neodma_uram_read_range",
    readCheckS2Valid && readUramAccess.rangeError,
    readUramAccess.rangeErrorAddress
  )
  RVTIntPlacer(
    "neodma_uram_read_align",
    readCheckS2Valid && readUramAccess.alignError,
    readUramAccess.alignErrorAddress
  )
  RVTIntPlacer(
    "neodma_uram_write_range",
    uramWriteFire && dstUramAccess.rangeError,
    dstUramAccess.rangeErrorAddress
  )
  RVTIntPlacer(
    "neodma_uram_write_align",
    uramWriteFire && dstUramAccess.alignError,
    dstUramAccess.alignErrorAddress
  )

  private val nextPhysical = issuePhysical + requestBeats
  private val finishesRun = nextPhysical === runPhysicalBeats
  private val nextMemoryRow = Mux(sourceContiguous, context.bits.realRows, issueRow + 1.U)
  private val finishesMemoryContext = finishesRun && nextMemoryRow === context.bits.rows
  private val nextPaddingRow = issueRow + paddingBeats
  private val finishesPaddingContext = nextPaddingRow === context.bits.rows
  private val finishesContext = Mux(
    hasMemoryRead,
    finishesMemoryContext,
    hasPaddingRead && finishesPaddingContext
  )
  context.ready := readOut.ready && finishesContext

  when(!context.valid || context.fire) {
    issueRow := 0.U
    issuePhysical := 0.U
  }.elsewhen(readOut.fire) {
    when(hasMemoryRead) {
      when(finishesRun) {
        issueRow := nextMemoryRow
        issuePhysical := 0.U
        when(!sourceContiguous) {
          issueAddress := runAddress + context.bits.srcStride
        }
      }.otherwise {
        issuePhysical := nextPhysical
      }
    }.otherwise {
      issueRow := nextPaddingRow
      issuePhysical := 0.U
    }
  }

  when(context.valid) {
    assert(hasMemoryRead || hasPaddingRead)
  }
  when(squareIssue) {
    assert(readContextQueue.enq.fire)
  }

  private val allocatedTransactions = Mux(squareIssue, candidateTransactionCount, 0.U)
  freeTransactions := availableTransactions - allocatedTransactions
}
