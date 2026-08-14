package rvtng.neodma

import chisel3._
import chisel3.util._
import rvtng.utils.SramQueueV3
import xs.utils.mbist.MbistPipeline
import xs.utils.sram.SRAMTemplate

class NeoDMAROTB(params: NeoDMAParams) extends Module {
  val squareIn = IO(Flipped(Decoupled(new NeoDMASquare(params))))
  val transactionIn = IO(Flipped(Decoupled(new NeoDMAInputTransaction(params))))
  val writeOut = IO(Decoupled(new NeoDMAWriteData(params)))
  val release = IO(Valid(UInt(params.rowCountBits.W)))

  // 每个存储体保存同一字节位置在不同事务行中的数据。
  private val banks = Seq.fill(params.bankCount) {
    Module(new SRAMTemplate(
      gen = UInt(8.W),
      set = params.bankDepth,
      way = 1,
      singlePort = false,
      holdRead = false,
      hasMbist = true
    ))
  }
  MbistPipeline.PlaceMbistPipeline(2, "RTBuffer", true)

  // SRAM 保存 maxOutStanding 项；额外的单项输出 pipe 只承担预取。
  private val squareQueue = Module(new SramQueueV3(
    gen = new NeoDMASquare(params),
    entries = params.maxOutStanding,
    hasMbist = true
  )).io
  squareQueue.enq <> squareIn

  private val leftTransactions = Reg(Vec(params.maxOutStanding, UInt(params.rowCountBits.W)))

  when(squareIn.fire) {
    leftTransactions(squareIn.bits.firstId) := squareIn.bits.transactionCount
    assert(squareIn.bits.transactionCount =/= 0.U)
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
  private val physicalIndex = inputControl.id - inputControl.firstId
  private val physicalRow = Cat(0.U(1.W), physicalIndex)
  private val alignedRow = physicalRow
  private val side = (params.beatBytes.U(7.W) >> inputControl.transpose)(6, 0)
  private val localRow = alignedRow & (side - 1.U)
  private val skewBytes = (localRow << inputControl.transpose)(params.byteOffsetBits - 1, 0)
  private val unalignedInput = inputControl.offset.orR
  private val splitPoint = params.beatBytes.U(7.W) - inputControl.offset

  private val bankWriteEnable = Wire(Vec(params.bankCount, Bool()))
  private val bankWriteAddress = Wire(Vec(params.bankCount, UInt(params.log2MaxOutStanding.W)))
  private val bankWriteData = Wire(Vec(params.bankCount, UInt(8.W)))
  for (bank <- 0 until params.bankCount) {
    val lowPart = bank.U < splitPoint
    val firstPhysical = physicalIndex === 0.U
    // 末拍的 low part 落入本 square 已预留但不会读出的尾行，无需额外保存总拍数。
    val unalignedValid = lowPart || !firstPhysical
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

    bankWriteEnable(bank) := inputControl.padding || !unalignedInput || unalignedValid
    bankWriteAddress(bank) :=
      (inputControl.firstId + targetRow)(params.log2MaxOutStanding - 1, 0)
    bankWriteData(bank) := Mux(
      inputControl.padding || logicalColumn > inputControl.requestReadSize,
      inputControl.paddingValue(logicalColumn(2, 0)),
      inputRotate.out.bits(bank)
    )
  }

  private val allBankWritesReady = VecInit.tabulate(params.bankCount) { bank =>
    !bankWriteEnable(bank) || banks(bank).io.w.req.ready
  }.asUInt.andR
  private val inputWrite = inputRotate.out.valid && inputControlQueue.deq.valid && allBankWritesReady
  inputRotate.out.ready := inputControlQueue.deq.valid && allBankWritesReady
  inputControlQueue.deq.ready := inputRotate.out.valid && allBankWritesReady

  for (bank <- 0 until params.bankCount) {
    banks(bank).io.w.req.valid := inputWrite && bankWriteEnable(bank)
    banks(bank).io.w.req.bits(bankWriteData(bank), bankWriteAddress(bank), 1.U)
  }

  when(inputWrite) {
    when(unalignedInput) {
      assert(inputControl.transpose === params.maxTranspose.U)
    }

    val left = leftTransactions(inputControl.firstId)
    leftTransactions(inputControl.firstId) := left - 1.U
    assert(left =/= 0.U)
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

  // 当前输出方阵单独锁存，使队列能够提前暴露下一项。当前方阵最后一次 bank read
  // 发出时即可装载并规划已就绪的下一方阵，避免在方阵边界插入空拍。
  private val activeSquare = Reg(new NeoDMASquare(params))
  private val activeSquareValid = RegInit(false.B)
  private val currentSquare = activeSquare
  private val currentSquareReady = activeSquareValid &&
    leftTransactions(currentSquare.firstId) === 0.U

  private class OutputRun extends Bundle {
    val rows = UInt(params.rowCountBits.W)
    val physicalBeats = UInt(params.rowCountBits.W)
    val burstBeats = UInt(params.burstCountBits.W)
    val baseAddress = UInt(params.addressBits.W)
    val offset = UInt(params.byteOffsetBits.W)
  }

  private def planOutput(square: NeoDMASquare, row: UInt): OutputRun = {
    val result = Wire(new OutputRun)
    val rowsRemaining = square.rows - row
    val address = square.dstBase + row * square.dstStride
    val offset = address(params.byteOffsetBits - 1, 0)
    val alignedAddress = Cat(
      address(params.addressBits - 1, params.byteOffsetBits),
      0.U(params.byteOffsetBits.W)
    )
    val beatsToPage = 64.U(7.W) - alignedAddress(11, params.byteOffsetBits)
    val maxPhysicalBeats = Mux(
      beatsToPage < params.maxBurstLen.U,
      beatsToPage,
      params.maxBurstLen.U
    )
    val extraWriteBeat =
      (offset +& square.requestWriteSize >= params.beatBytes.U).asUInt
    val continuousOutput = square.dstIsDram && square.dstStride === params.beatBytes.U
    val roomAfterExtraBeat = Mux(
      maxPhysicalBeats > extraWriteBeat,
      maxPhysicalBeats - extraWriteBeat,
      0.U
    )
    val continuousRows = Mux(rowsRemaining < roomAfterExtraBeat, rowsRemaining, roomAfterExtraBeat)
    val selectedRows = Mux(continuousOutput && continuousRows =/= 0.U, continuousRows, 1.U)
    val selectedPhysicalBeats = selectedRows + extraWriteBeat
    val selectedFitsPage = selectedPhysicalBeats <= beatsToPage

    result.rows := selectedRows
    result.physicalBeats := selectedPhysicalBeats
    result.burstBeats := Mux(
      square.dstIsDram && selectedFitsPage,
      selectedPhysicalBeats,
      1.U
    )
    result.baseAddress := alignedAddress
    result.offset := offset
    result
  }

  private val planningRow = Mux(outputState === sWait, outputRow, outputRow + runRows)
  private val currentRun = planOutput(currentSquare, planningRow)
  private val queuedSquare = squareQueue.deq.bits
  private val queuedSquareReady = squareQueue.deq.valid &&
    leftTransactions(queuedSquare.firstId) === 0.U
  private val queuedRun = planOutput(queuedSquare, 0.U)

  private def loadRun(run: OutputRun): Unit = {
    runRows := run.rows
    runPhysicalBeats := run.physicalBeats
    runBurstBeats := run.burstBeats
    runBaseAddress := run.baseAddress
    runOffset := run.offset
    runPhysicalIndex := 0.U
  }

  // 流水冷启动时若下一方阵已经入队，先等它收齐。这样首个方阵开始输出后，
  // 下一方阵也能无缝接续；已分配的事务不依赖当前方阵释放 ID，因此不会死锁。
  private val waitForLookahead = outputRow === 0.U && squareQueue.deq.valid && !queuedSquareReady

  // 每次先确定一个不跨页的输出突发，再逐数据拍读取存储体。
  when(outputState === sWait && currentSquareReady && !waitForLookahead) {
    when(currentSquare.transpose =/= params.maxTranspose.U) {
      assert(currentRun.offset === 0.U)
    }
    loadRun(currentRun)
    outputState := sSend
  }

  private val bufferedBeatEntries = 2
  private val bufferedBeat = Module(
    new Queue(new NeoDMAROTBBufferedBeat(params), bufferedBeatEntries, pipe = true, flow = false)
  ).io
  private val assembledMask = Wire(Vec(params.beatBytes, Bool()))
  private val bankReadAddress = Wire(Vec(params.bankCount, UInt(params.log2MaxOutStanding.W)))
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
    val writeSizeValid = logicalColumn <= currentSquare.requestWriteSize
    bankReadAddress(bank) :=
      (currentSquare.firstId + selectedRow)(params.log2MaxOutStanding - 1, 0)
    assembledMask(bank) := Mux(outputIsUnaligned, currentValid || previousValid, true.B) && writeSizeValid
  }

  // 每个已发出的同步读预留一个响应槽；消费 buffered beat 时归还槽位。
  private val freeBufferedBeats = RegInit(bufferedBeatEntries.U(log2Ceil(bufferedBeatEntries + 1).W))
  private val hasBufferedBeatCredit = freeBufferedBeats =/= 0.U || bufferedBeat.deq.fire
  private val bankRead = outputState === sSend && hasBufferedBeatCredit

  for (bank <- 0 until params.bankCount) {
    banks(bank).io.r.req.valid := bankRead
    banks(bank).io.r.req.bits(bankReadAddress(bank))
  }
  when(bankRead) {
    assert(VecInit(banks.map(_.io.r.req.ready)).asUInt.andR)
  }

  when(bankRead && !bufferedBeat.deq.fire) {
    freeBufferedBeats := freeBufferedBeats - 1.U
  }.elsewhen(!bankRead && bufferedBeat.deq.fire) {
    freeBufferedBeats := freeBufferedBeats + 1.U
  }

  private val requestedAmount = Mux(
    outputIsUnaligned,
    (0.U(params.byteOffsetBits.W) - runOffset)(params.byteOffsetBits - 1, 0),
    outputSkewBytes
  )
  private val requestedControl = Wire(new NeoDMAROTBWriteControl(params))
  requestedControl.addr := runBaseAddress + (runPhysicalIndex << params.byteOffsetBits)
  requestedControl.burstBeats := Mux(runPhysicalIndex === 0.U, runBurstBeats, 1.U)
  requestedControl.isDram := currentSquare.dstIsDram
  requestedControl.swizzle := currentSquare.dstSwizzle
  requestedControl.uramRange := currentSquare.uramRange
  requestedControl.last := currentSquare.last && outputRow + runRows === currentSquare.rows &&
    runPhysicalIndex + 1.U === runPhysicalBeats

  private val responseAmount = RegEnable(requestedAmount, bankRead)
  private val responseMask = RegEnable(assembledMask, bankRead)
  private val responseControl = RegEnable(requestedControl, bankRead)

  private val bankResponseValid = banks.head.io.r.resp.valid
  bufferedBeat.enq.valid := bankResponseValid
  bufferedBeat.enq.bits.amount := responseAmount
  bufferedBeat.enq.bits.control := responseControl
  for (bank <- 0 until params.bankCount) {
    bufferedBeat.enq.bits.lanes(bank).data := banks(bank).io.r.resp.data(0)
    bufferedBeat.enq.bits.lanes(bank).mask := responseMask(bank)
  }
  when(bankResponseValid) {
    assert(bufferedBeat.enq.ready)
    assert(VecInit(banks.map(_.io.r.resp.valid)).asUInt.andR)
  }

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
  writeOut.bits.uramRange := outputControl.deq.bits.uramRange
  writeOut.bits.last := outputControl.deq.bits.last
  outputRotate.out.ready := writeOut.ready && outputControl.deq.valid
  outputControl.deq.ready := writeOut.ready && outputRotate.out.valid

  squareQueue.deq.ready := false.B
  release.valid := false.B
  release.bits := currentSquare.transactionCount

  // 方阵进入活动寄存器后立即弹出队列，让下一描述符在当前方阵输出期间完成预取。
  when(!activeSquareValid && squareQueue.deq.valid) {
    activeSquare := queuedSquare
    activeSquareValid := true.B
    squareQueue.deq.ready := true.B
    outputRow := 0.U
    // 下一拍队列才会暴露后继描述符，统一由 sWait 的前瞻判定启动。
    outputState := sWait
  }

  when(bankRead) {
    when(runPhysicalIndex + 1.U === runPhysicalBeats) {
      val nextOutputRow = outputRow + runRows
      runPhysicalIndex := 0.U
      when(nextOutputRow === currentSquare.rows) {
        outputRow := 0.U
        release.valid := true.B
        when(squareQueue.deq.valid) {
          activeSquare := queuedSquare
          activeSquareValid := true.B
          squareQueue.deq.ready := true.B
          when(queuedSquareReady) {
            when(queuedSquare.transpose =/= params.maxTranspose.U) {
              assert(queuedRun.offset === 0.U)
            }
            loadRun(queuedRun)
            outputState := sSend
          }.otherwise {
            outputState := sWait
          }
        }.otherwise {
          activeSquareValid := false.B
          outputState := sWait
        }
      }.otherwise {
        when(currentSquare.transpose =/= params.maxTranspose.U) {
          assert(currentRun.offset === 0.U)
        }
        outputRow := nextOutputRow
        loadRun(currentRun)
        outputState := sSend
      }
    }.otherwise {
      runPhysicalIndex := runPhysicalIndex + 1.U
    }
  }

  assert(outputRotate.out.valid === outputControl.deq.valid)
}
