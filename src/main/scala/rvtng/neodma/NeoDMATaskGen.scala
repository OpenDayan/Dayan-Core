package rvtng.neodma

import chisel3._
import chisel3.util._

class NeoDMATaskGen(params: NeoDMAParams) extends Module {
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
  }

  private val taskQueue = Module(
    new Queue(new NeoDMATask(params), entries = 2, pipe = true, flow = true)
  ).io
  taskQueue.enq <> taskIn

  private val taskValid = RegInit(false.B)
  private val task = Reg(new NeoDMATask(params))
  private val dim0 = Reg(UInt(24.W))
  private val dim1 = Reg(UInt(24.W))
  private val dim2 = Reg(UInt(24.W))
  private val squareOffset = Reg(UInt(params.rowCountBits.W))

  private val allocateHead = RegInit(0.U(params.log2MaxOutStanding.W))
  private val freeTransactions = RegInit(params.maxOutStanding.U(params.rowCountBits.W))

  // 方阵边长和元素宽度均为二的幂。
  private val side = (params.beatBytes.U(7.W) >> task.control.transpose)(6, 0)
  private val realRows = task.control.block +& 1.U
  private val requestedRows = task.control.blockPadding +& 1.U
  private val coveredRows = Mux(realRows > requestedRows, realRows, requestedRows)
  private val minimumRows = Mux(coveredRows > side, coveredRows, side)
  private val sideShift = params.maxTranspose.U - task.control.transpose
  private val roundedRows = (((minimumRows + side - 1.U) >> sideShift) << sideShift)(params.rowCountBits - 1, 0)

  private val srcDimBase = task.src +
    dim0 * task.control.inDim0Stride + dim1 * task.control.inDim1Stride + dim2 * task.control.inDim2Stride
  private val dstDimBase = task.dst +
    dim0 * task.control.outDim0Stride + dim1 * task.control.outDim1Stride + dim2 * task.control.outDim2Stride

  // 单行方阵允许把连续的零维请求合并为一个批次。
  private val useDim0Batch = task.control.transpose === params.maxTranspose.U &&
    task.control.block === 0.U && task.control.blockPadding === 0.U
  private val dim0Remaining = (task.control.dim0 - dim0) +& 1.U
  private val blockRemaining = roundedRows - squareOffset
  private val maxBatchRows = params.maxOutStanding.U(params.rowCountBits.W)
  private val candidateSrcStride = Mux(useDim0Batch, task.control.inDim0Stride, task.control.inBlockStride)
  private val candidateDstStride = Mux(useDim0Batch, task.control.outDim0Stride, task.control.outBlockStride)
  private val candidateSrcBase = Mux(useDim0Batch, srcDimBase,
    srcDimBase + squareOffset * task.control.inBlockStride)
  private val candidateDstBase = Mux(useDim0Batch, dstDimBase,
    dstDimBase + squareOffset * task.control.outBlockStride)

  private val realRemaining = Mux(realRows > squareOffset, realRows - squareOffset, 0.U)
  private val candidateHasReal = useDim0Batch || realRemaining =/= 0.U
  private val candidateOffset = candidateSrcBase(params.byteOffsetBits - 1, 0)
  private val candidateUnaligned = candidateHasReal && candidateOffset.orR
  private val logicalRemaining = Mux(useDim0Batch, dim0Remaining, blockRemaining)
  private val logicalLimit = Mux(logicalRemaining > maxBatchRows, maxBatchRows, logicalRemaining)

  // 非对齐输入多占一个物理标识符，且不能与本方阵中的填充行混用。
  private val realLimited = Mux(
    candidateUnaligned && !useDim0Batch && logicalLimit > realRemaining,
    realRemaining,
    logicalLimit
  )
  private val physicalCapacity = maxBatchRows - candidateUnaligned.asUInt
  private val capacityLimited = Mux(realLimited > physicalCapacity, physicalCapacity, realLimited)

  // 非连续且非对齐的行无法共享首尾数据拍；步长会改变对齐时也逐行重新判定。
  private val strideOffset = candidateSrcStride(params.byteOffsetBits - 1, 0)
  private val canGroupRows = Mux(candidateOffset.orR,
    candidateSrcStride === params.beatBytes.U,
    !strideOffset.orR)
  private val forceSingleRow = task.control.transpose === params.maxTranspose.U && candidateHasReal && !canGroupRows
  private val blockBatchRows = Mux(forceSingleRow, 1.U, capacityLimited)
  private val candidateRows = Mux(
    task.control.transpose === params.maxTranspose.U,
    blockBatchRows,
    side
  )(params.rowCountBits - 1, 0)
  private val blockRealRows = Mux(realRemaining > candidateRows, candidateRows, realRemaining)
  private val candidateRealRows = Mux(useDim0Batch, candidateRows, blockRealRows)(params.rowCountBits - 1, 0)
  private val candidateTransactionCount = candidateRows + candidateUnaligned.asUInt

  private val blockEnds = squareOffset + candidateRows === roundedRows
  private val dim0Ends = dim0 + candidateRows === task.control.dim0 +& 1.U
  private val candidateLast = Mux(useDim0Batch, dim0Ends, blockEnds && dim0 === task.control.dim0) &&
    dim1 === task.control.dim1 && dim2 === task.control.dim2

  private val paddingBytes = VecInit.tabulate(8) { i =>
    task.control.paddingValue(8 * i + 7, 8 * i)
  }

  private val readContextQueue = Module(
    new Queue(new SquareReadContext, entries = 2, pipe = true, flow = false)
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

  private val squareIssue = squareOut.fire
  private val taskFinishes = squareIssue && candidateLast
  taskQueue.deq.ready := !taskValid || taskFinishes

  when(taskQueue.deq.fire) {
    taskValid := true.B
    task := taskQueue.deq.bits
    dim0 := 0.U
    dim1 := 0.U
    dim2 := 0.U
    squareOffset := 0.U
    assert(taskQueue.deq.bits.control.transpose <= params.maxTranspose.U)
  }.elsewhen(squareIssue) {
    when(candidateLast) {
      taskValid := false.B
    }.elsewhen(useDim0Batch) {
      when(dim0Ends) {
        dim0 := 0.U
        when(dim1 === task.control.dim1) {
          dim1 := 0.U
          dim2 := dim2 + 1.U
        }.otherwise {
          dim1 := dim1 + 1.U
        }
      }.otherwise {
        dim0 := dim0 + candidateRows
      }
    }.elsewhen(blockEnds) {
      squareOffset := 0.U
      when(dim0 === task.control.dim0) {
        dim0 := 0.U
        when(dim1 === task.control.dim1) {
          dim1 := 0.U
          dim2 := dim2 + 1.U
        }.otherwise {
          dim1 := dim1 + 1.U
        }
      }.otherwise {
        dim0 := dim0 + 1.U
      }
    }.otherwise {
      squareOffset := squareOffset + candidateRows
    }
  }

  when(squareIssue) {
    allocateHead := allocateHead + candidateTransactionCount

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

  // 连续地址合并为长请求，非连续地址仍保证单行的非对齐访问成组发出。
  private val sourceContiguous = context.bits.srcStride === params.beatBytes.U
  private val rowAddress = context.bits.srcBase + issueRow * context.bits.srcStride
  private val runAddress = Mux(sourceContiguous, context.bits.srcBase, rowAddress)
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
