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
  private val inputControlQueue = Module(
    new Queue(new NeoDMAROTBInputControl(params), 1, pipe = true, flow = false)
  ).io

  private val incomingPhysicalIndex = transactionIn.bits.id - transactionIn.bits.meta.firstId
  private val incomingPhysicalRow = Cat(0.U(1.W), incomingPhysicalIndex)
  private val incomingSide = (params.beatBytes.U(7.W) >> transactionIn.bits.meta.transpose)(6, 0)
  private val incomingLocalRow = incomingPhysicalRow & (incomingSide - 1.U)
  private val incomingSkewBytes =
    (incomingLocalRow << transactionIn.bits.meta.transpose)(params.byteOffsetBits - 1, 0)
  private val incomingUnaligned = transactionIn.bits.meta.offset.orR
  private val incomingAlignedShift =
    (0.U(params.byteOffsetBits.W) - incomingSkewBytes)(params.byteOffsetBits - 1, 0)

  inputRotate.in.bits.data := transactionIn.bits.data
  inputRotate.in.bits.amount := Mux(
    incomingUnaligned,
    transactionIn.bits.meta.offset,
    incomingAlignedShift
  )
  inputRotate.in.valid := transactionIn.valid && inputControlQueue.enq.ready

  inputControlQueue.enq.bits.id := transactionIn.bits.id
  inputControlQueue.enq.bits.requestReadSize := transactionIn.bits.meta.requestReadSize
  inputControlQueue.enq.bits.paddingValue := transactionIn.bits.meta.paddingValue
  inputControlQueue.enq.bits.transpose := transactionIn.bits.meta.transpose
  inputControlQueue.enq.bits.firstId := transactionIn.bits.meta.firstId
  inputControlQueue.enq.bits.offset := transactionIn.bits.meta.offset
  inputControlQueue.enq.bits.padding := transactionIn.bits.padding
  inputControlQueue.enq.valid := transactionIn.valid && inputRotate.in.ready

  transactionIn.ready := inputRotate.in.ready && inputControlQueue.enq.ready

  private val inputControl = inputControlQueue.deq.bits
  private val inputWrite = inputRotate.out.valid && inputControlQueue.deq.valid
  inputRotate.out.ready := inputControlQueue.deq.valid
  inputControlQueue.deq.ready := inputRotate.out.valid

  private val physicalIndex = inputControl.id - inputControl.firstId
  private val physicalRow = Cat(0.U(1.W), physicalIndex)
  private val alignedRow = physicalRow
  private val side = (params.beatBytes.U(7.W) >> inputControl.transpose)(6, 0)
  private val localRow = alignedRow & (side - 1.U)
  private val skewBytes = (localRow << inputControl.transpose)(params.byteOffsetBits - 1, 0)
  private val unalignedInput = inputControl.offset.orR
  private val splitPoint = params.beatBytes.U(7.W) - inputControl.offset

  when(inputWrite) {
    when(unalignedInput) {
      assert(inputControl.transpose === params.maxTranspose.U)
    }

    for (bank <- 0 until params.bankCount) {
      val lowPart = bank.U < splitPoint
      val firstPhysical = physicalIndex === 0.U
      val lastPhysical = physicalRow + 1.U === expectedTransactions(inputControl.firstId)
      val unalignedValid = Mux(lowPart, !lastPhysical, !firstPhysical)
      val writeValid = inputControl.padding || !unalignedInput || unalignedValid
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
        inputControl.padding || logicalColumn > inputControl.requestReadSize,
        inputControl.paddingValue(logicalColumn(2, 0)),
        inputRotate.out.bits(bank)
      )
      when(writeValid) {
        banks(bank).write((inputControl.firstId + targetRow)(params.log2MaxOutStanding - 1, 0), laneData)
      }
    }

    val nextCompleted = completedTransactions(inputControl.firstId) + 1.U
    completedTransactions(inputControl.firstId) := nextCompleted
    when(nextCompleted === expectedTransactions(inputControl.firstId)) {
      squareReady(inputControl.firstId) := true.B
    }
    assert(nextCompleted <= expectedTransactions(inputControl.firstId))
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
  private val planningRow = Mux(outputState === sWait, outputRow, outputRow + runRows)
  private val rowsRemaining = currentSquare.rows - planningRow
  private val currentAddress = currentSquare.dstBase + planningRow * currentSquare.dstStride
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
  private val uramCrossesBeat = currentOffset +& currentSquare.requestWriteSize >= params.beatBytes.U
  private val needsExtraBeat = Mux(currentSquare.dstIsDram, currentOffset.orR, uramCrossesBeat)
  private val selectedPhysicalBeats = selectedRows + needsExtraBeat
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

  private val bufferedBeat = Module(
    new Queue(new NeoDMAROTBBufferedBeat(params), 1, pipe = true, flow = false)
  ).io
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
    val logicalColumn = Mux(
      outputIsUnaligned,
      bank.U(params.byteOffsetBits.W),
      (bank.U(params.byteOffsetBits.W) - outputSkewBytes)(params.byteOffsetBits - 1, 0)
    )
    val writeSizeValid = currentSquare.dstIsDram || logicalColumn <= currentSquare.requestWriteSize
    assembledData(bank) := banks(bank).read(
      (currentSquare.firstId + selectedRow)(params.log2MaxOutStanding - 1, 0)
    )
    assembledMask(bank) := Mux(outputIsUnaligned, currentValid || previousValid, true.B) && writeSizeValid
  }

  bufferedBeat.enq.valid := outputState === sSend
  bufferedBeat.enq.bits.amount := Mux(
    outputIsUnaligned,
    (0.U(params.byteOffsetBits.W) - runOffset)(params.byteOffsetBits - 1, 0),
    outputSkewBytes
  )
  for (bank <- 0 until params.bankCount) {
    bufferedBeat.enq.bits.lanes(bank).data := assembledData(bank)
    bufferedBeat.enq.bits.lanes(bank).mask := assembledMask(bank)
  }
  bufferedBeat.enq.bits.control.addr := runBaseAddress + (runPhysicalIndex << params.byteOffsetBits)
  bufferedBeat.enq.bits.control.burstBeats := Mux(runPhysicalIndex === 0.U, runBurstBeats, 1.U)
  bufferedBeat.enq.bits.control.isDram := currentSquare.dstIsDram
  bufferedBeat.enq.bits.control.swizzle := currentSquare.dstSwizzle
  bufferedBeat.enq.bits.control.last := currentSquare.last && outputRow + runRows === currentSquare.rows &&
    runPhysicalIndex + 1.U === runPhysicalBeats

  // 存储体读数先进入一级寄存，再送入带输出寄存的桶形移位器。
  private val outputRotate = Module(new NeoDMARotateRight(new NeoDMAROTBLane, params.beatBytes))
  private val outputControl = Module(
    new Queue(new NeoDMAROTBWriteControl(params), 1, pipe = true, flow = false)
  ).io

  outputRotate.in.bits.data := bufferedBeat.deq.bits.lanes
  outputRotate.in.bits.amount := bufferedBeat.deq.bits.amount
  outputRotate.in.valid := bufferedBeat.deq.valid && outputControl.enq.ready
  outputControl.enq.bits := bufferedBeat.deq.bits.control
  outputControl.enq.valid := bufferedBeat.deq.valid && outputRotate.in.ready
  bufferedBeat.deq.ready := outputRotate.in.ready && outputControl.enq.ready

  writeOut.valid := outputRotate.out.valid && outputControl.deq.valid
  for (bank <- 0 until params.bankCount) {
    writeOut.bits.data(bank) := outputRotate.out.bits(bank).data
  }
  writeOut.bits.mask := VecInit(outputRotate.out.bits.map(_.mask)).asUInt
  writeOut.bits.addr := outputControl.deq.bits.addr
  writeOut.bits.burstBeats := outputControl.deq.bits.burstBeats
  writeOut.bits.isDram := outputControl.deq.bits.isDram
  writeOut.bits.swizzle := outputControl.deq.bits.swizzle
  writeOut.bits.last := outputControl.deq.bits.last
  outputRotate.out.ready := writeOut.ready && outputControl.deq.valid
  outputControl.deq.ready := writeOut.ready && outputRotate.out.valid

  squareQueue.deq.ready := false.B
  release.valid := false.B
  release.bits := currentSquare.transactionCount

  when(bufferedBeat.enq.fire) {
    when(runPhysicalIndex + 1.U === runPhysicalBeats) {
      val nextOutputRow = outputRow + runRows
      runPhysicalIndex := 0.U
      when(nextOutputRow === currentSquare.rows) {
        outputRow := 0.U
        outputState := sWait
        squareQueue.deq.ready := true.B
        squareReady(currentSquare.firstId) := false.B
        release.valid := true.B
      }.otherwise {
        when(currentSquare.transpose =/= params.maxTranspose.U) {
          assert(currentOffset === 0.U)
        }
        outputRow := nextOutputRow
        runRows := selectedRows
        runPhysicalBeats := selectedPhysicalBeats
        runBurstBeats := selectedBurstBeats
        runBaseAddress := alignedAddress
        runOffset := currentOffset
        outputState := sSend
      }
    }.otherwise {
      runPhysicalIndex := runPhysicalIndex + 1.U
    }
  }

  assert(outputRotate.out.valid === outputControl.deq.valid)
}
