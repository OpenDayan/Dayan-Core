package rvtng.neodma

import chisel3._
import chisel3.util._

class NeoDMAROTB(params: NeoDMAParams) extends Module {
  val squareIn = IO(Flipped(Decoupled(new NeoDMASquare(params))))
  val transactionIn = IO(Flipped(Decoupled(new NeoDMAInputTransaction(params))))
  val writeOut = IO(Decoupled(new NeoDMAWriteData(params)))
  val release = IO(Valid(UInt(params.rowCountBits.W)))

  // 每个存储体保存同一字节位置在不同事务行中的数据。
  private val banks = Seq.fill(params.bankCount)(Mem(params.bankDepth, UInt(8.W)))
  private val squareQueue = Module(new Queue(new NeoDMASquare(params), params.maxOutStanding, false, false)).io
  squareQueue.enq <> squareIn

  private val completedTransactions = Reg(Vec(params.maxOutStanding, UInt(params.rowCountBits.W)))
  private val expectedTransactions = Reg(Vec(params.maxOutStanding, UInt(params.rowCountBits.W)))
  private val squareReady = Reg(Vec(params.maxOutStanding, Bool()))

  when(squareIn.fire) {
    completedTransactions(squareIn.bits.firstId) := 0.U
    expectedTransactions(squareIn.bits.firstId) := squareIn.bits.transactionCount
    squareReady(squareIn.bits.firstId) := false.B
  }

  // 输入旋转把同一列元素分散到不同存储体，读出时再做逆向旋转。
  private val inputRotate = Module(new NeoDMARotateRight(UInt(8.W), params.beatBytes))
  inputRotate.in := transactionIn.bits.data

  private val physicalIndex = transactionIn.bits.id - transactionIn.bits.meta.firstId
  private val physicalRow = Cat(0.U(1.W), physicalIndex)
  private val alignedRow = physicalRow
  private val side = (params.beatBytes.U(7.W) >> transactionIn.bits.meta.transpose)(6, 0)
  private val localRow = alignedRow & (side - 1.U)
  private val skewBytes = (localRow << transactionIn.bits.meta.transpose)(params.byteOffsetBits - 1, 0)
  private val unalignedInput = transactionIn.bits.meta.offset.orR
  private val alignedShift = (0.U(params.byteOffsetBits.W) - skewBytes)(params.byteOffsetBits - 1, 0)
  inputRotate.amount := Mux(unalignedInput, transactionIn.bits.meta.offset, alignedShift)

  private val splitPoint = params.beatBytes.U(7.W) - transactionIn.bits.meta.offset

  transactionIn.ready := true.B
  when(transactionIn.fire) {
    when(unalignedInput) {
      assert(transactionIn.bits.meta.transpose === params.maxTranspose.U)
    }

    for (bank <- 0 until params.bankCount) {
      val lowPart = bank.U < splitPoint
      val firstPhysical = physicalIndex === 0.U
      val lastPhysical = physicalRow + 1.U === expectedTransactions(transactionIn.bits.meta.firstId)
      val unalignedValid = Mux(lowPart, !lastPhysical, !firstPhysical)
      val writeValid = transactionIn.bits.padding || !unalignedInput || unalignedValid
      val unalignedRow = Mux(
        lowPart,
        physicalRow,
        physicalRow - 1.U
      )
      val targetRow = Mux(unalignedInput, unalignedRow, alignedRow)
      val logicalColumn = Mux(
        unalignedInput,
        bank.U(params.byteOffsetBits.W),
        (bank.U(params.byteOffsetBits.W) - skewBytes)(params.byteOffsetBits - 1, 0)
      )
      val laneData = Mux(
        transactionIn.bits.padding || logicalColumn > transactionIn.bits.meta.requestPad,
        transactionIn.bits.meta.paddingValue(logicalColumn(2, 0)),
        inputRotate.out(bank)
      )
      when(writeValid) {
        banks(bank).write((transactionIn.bits.meta.firstId + targetRow)(params.log2MaxOutStanding - 1, 0), laneData)
      }
    }

    val nextCompleted = completedTransactions(transactionIn.bits.meta.firstId) + 1.U
    completedTransactions(transactionIn.bits.meta.firstId) := nextCompleted
    when(nextCompleted === expectedTransactions(transactionIn.bits.meta.firstId)) {
      squareReady(transactionIn.bits.meta.firstId) := true.B
    }
    assert(nextCompleted <= expectedTransactions(transactionIn.bits.meta.firstId))
  }

  private val sWait :: sSend :: Nil = Enum(2)
  private val outputState = RegInit(sWait)
  private val outputRow = RegInit(0.U(params.rowCountBits.W))
  private val runRows = Reg(UInt(params.rowCountBits.W))
  private val runPhysicalBeats = Reg(UInt(params.rowCountBits.W))
  private val runBurstBeats = Reg(UInt(params.burstCountBits.W))
  private val runBaseAddress = Reg(UInt(params.addressBits.W))
  private val runOffset = Reg(UInt(params.byteOffsetBits.W))
  private val runPhysicalIndex = RegInit(0.U(params.rowCountBits.W))

  private val currentSquare = squareQueue.deq.bits
  private val rowsRemaining = currentSquare.rows - outputRow
  private val currentAddress = currentSquare.dstBase + outputRow * currentSquare.dstStride
  private val currentOffset = currentAddress(params.byteOffsetBits - 1, 0)
  private val alignedAddress = Cat(currentAddress(params.addressBits - 1, params.byteOffsetBits), 0.U(params.byteOffsetBits.W))
  private val beatsToPage = 64.U(7.W) - alignedAddress(11, params.byteOffsetBits)
  private val maxPhysicalBeats = Mux(
    beatsToPage < params.maxBurstLen.U,
    beatsToPage,
    params.maxBurstLen.U
  )
  private val continuousOutput = currentSquare.dstIsDram && currentSquare.dstStride === params.beatBytes.U
  private val roomAfterExtraBeat = Mux(maxPhysicalBeats > currentOffset.orR, maxPhysicalBeats - currentOffset.orR, 0.U)
  private val continuousRows = Mux(rowsRemaining < roomAfterExtraBeat, rowsRemaining, roomAfterExtraBeat)
  private val selectedRows = Mux(continuousOutput && continuousRows =/= 0.U, continuousRows, 1.U)
  private val selectedPhysicalBeats = selectedRows + currentOffset.orR
  private val selectedFitsPage = selectedPhysicalBeats <= beatsToPage
  private val selectedBurstBeats = Mux(
    currentSquare.dstIsDram && selectedFitsPage,
    selectedPhysicalBeats,
    1.U
  )

  // 每次先确定一个不跨页的输出突发，再逐数据拍读取存储体。
  when(outputState === sWait && squareQueue.deq.valid && squareReady(currentSquare.firstId)) {
    when(currentSquare.transpose =/= params.maxTranspose.U) {
      assert(currentOffset === 0.U)
    }
    runRows := selectedRows
    runPhysicalBeats := selectedPhysicalBeats
    runBurstBeats := selectedBurstBeats
    runBaseAddress := alignedAddress
    runOffset := currentOffset
    runPhysicalIndex := 0.U
    outputState := sSend
  }

  private val outputRotate = Module(new NeoDMARotateRight(UInt(8.W), params.beatBytes))
  private val outputMaskRotate = Module(new NeoDMARotateRight(Bool(), params.beatBytes))
  private val assembledData = Wire(Vec(params.beatBytes, UInt(8.W)))
  private val assembledMask = Wire(Vec(params.beatBytes, Bool()))
  private val outputIsUnaligned = runOffset.orR
  private val outputSplitPoint = params.beatBytes.U(7.W) - runOffset
  private val outputLogicalRow = outputRow + runPhysicalIndex
  private val outputSide = (params.beatBytes.U(7.W) >> currentSquare.transpose)(6, 0)
  private val outputLocalRow = outputLogicalRow & (outputSide - 1.U)
  private val outputSquareBase = outputLogicalRow - outputLocalRow
  private val outputSkewBytes = (outputLocalRow << currentSquare.transpose)(params.byteOffsetBits - 1, 0)

  for (bank <- 0 until params.bankCount) {
    val lowPart = bank.U < outputSplitPoint
    val currentValid = lowPart && runPhysicalIndex < runRows
    val previousValid = !lowPart && runPhysicalIndex =/= 0.U
    val unalignedRow = Mux(
      lowPart,
      outputRow + runPhysicalIndex,
      outputRow + runPhysicalIndex - 1.U
    )
    val elementIndex = bank.U >> currentSquare.transpose
    val transposedRow = (elementIndex - outputLocalRow) & (outputSide - 1.U)
    val selectedRow = Mux(outputIsUnaligned, unalignedRow, outputSquareBase + transposedRow)
    assembledData(bank) := banks(bank).read(
      (currentSquare.firstId + selectedRow)(params.log2MaxOutStanding - 1, 0)
    )
    assembledMask(bank) := Mux(outputIsUnaligned, currentValid || previousValid, true.B)
  }

  outputRotate.in := assembledData
  outputMaskRotate.in := assembledMask
  outputRotate.amount := Mux(
    outputIsUnaligned,
    (0.U(params.byteOffsetBits.W) - runOffset)(params.byteOffsetBits - 1, 0),
    outputSkewBytes
  )
  outputMaskRotate.amount := outputRotate.amount

  writeOut.valid := outputState === sSend
  writeOut.bits.addr := runBaseAddress + (runPhysicalIndex << params.byteOffsetBits)
  writeOut.bits.data := outputRotate.out
  writeOut.bits.mask := outputMaskRotate.out.asUInt
  writeOut.bits.burstBeats := Mux(runPhysicalIndex === 0.U, runBurstBeats, 1.U)
  writeOut.bits.isDram := currentSquare.dstIsDram
  writeOut.bits.swizzle := currentSquare.dstSwizzle
  writeOut.bits.last := currentSquare.last && outputRow + runRows === currentSquare.rows &&
    runPhysicalIndex + 1.U === runPhysicalBeats

  squareQueue.deq.ready := false.B
  release.valid := false.B
  release.bits := currentSquare.transactionCount

  when(writeOut.fire) {
    when(runPhysicalIndex + 1.U === runPhysicalBeats) {
      val nextOutputRow = outputRow + runRows
      runPhysicalIndex := 0.U
      outputState := sWait
      when(nextOutputRow === currentSquare.rows) {
        outputRow := 0.U
        squareQueue.deq.ready := true.B
        squareReady(currentSquare.firstId) := false.B
        release.valid := true.B
      }.otherwise {
        outputRow := nextOutputRow
      }
    }.otherwise {
      runPhysicalIndex := runPhysicalIndex + 1.U
    }
  }
}
