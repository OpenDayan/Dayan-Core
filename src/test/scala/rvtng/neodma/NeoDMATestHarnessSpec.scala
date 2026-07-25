package rvtng.neodma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.neouram.URAMParms

import scala.util.Random

class NeoDMATestHarnessSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoDMATestHarness"

  private val uramParams = URAMParms(
    uramWord = 32,
    uramBank = 8,
    uramBankSize = 4 * 1024
  )
  private val params = NeoDMAParams(
    log2MaxOutStanding = 6,
    maxBurstLen = 8,
    uramParams = uramParams
  )

  private case class RandomTransfer(
    source: BigInt,
    destination: BigInt,
    realRows: Int,
    paddedRows: Int,
    requestPadding: Int,
    paddingBytes: Seq[Int],
    paddingValue: BigInt,
    sourceAligned: BigInt,
    sourceImage: Seq[Int],
    destinationAligned: BigInt,
    destinationImage: Seq[Int],
    expectedDestination: Seq[Int],
    issueDelay: Int
  )

  private def initialize(dut: NeoDMATestHarness, memory: NeoDMAAXIMemoryModel): Unit = {
    dut.instReq.valid.poke(false.B)
    memory.initialize()
    dut.reset.poke(true.B)
    dut.clock.step(5)
    dut.reset.poke(false.B)
    dut.clock.step(4)
  }

  private def pokeControl(
    dut: NeoDMATestHarness,
    rows: Int,
    inputStride: Int,
    outputStride: Int,
    paddedRows: Int = -1,
    requestPadding: Int = 63,
    paddingValue: BigInt = 0
  ): Unit = {
    val control = dut.control
    val outputRows = if (paddedRows < 0) rows else paddedRows
    control.block.poke((rows - 1).U)
    control.dim0.poke(0.U)
    control.dim1.poke(0.U)
    control.dim2.poke(0.U)
    control.inBlockStride.poke(inputStride.U)
    control.inDim0Stride.poke(inputStride.U)
    control.inDim1Stride.poke(0.U)
    control.inDim2Stride.poke(0.U)
    control.outBlockStride.poke(outputStride.U)
    control.outDim0Stride.poke(outputStride.U)
    control.outDim1Stride.poke(0.U)
    control.outDim2Stride.poke(0.U)
    control.transpose.poke(6.U)
    control.blockPadding.poke((outputRows - 1).U)
    control.requestPadding.poke(requestPadding.U)
    control.paddingValue.poke(paddingValue.U)
    control.uramReadSwizzle.poke(0.U)
    control.uramWriteSwizzle.poke(0.U)
  }

  private def pushTask(
    dut: NeoDMATestHarness,
    memory: NeoDMAAXIMemoryModel,
    source: BigInt,
    destination: BigInt,
    sourceIsDram: Boolean,
    destinationIsDram: Boolean
  ): Unit = {
    val instruction =
      (if (sourceIsDram) BigInt(1) << 13 else BigInt(0)) |
        (if (destinationIsDram) BigInt(1) << 12 else BigInt(0))

    dut.instReq.valid.poke(true.B)
    dut.instReq.bits.instWord.poke(instruction.U)
    dut.instReq.bits.rs1Data.poke(source.U)
    dut.instReq.bits.rs2Data.poke(0.U)
    dut.instReq.bits.rdData.poke(destination.U)

    var accepted = false
    var guard = 0
    while (!accepted && guard < 100) {
      memory.drive()
      accepted = dut.instReq.ready.peek().litToBoolean
      memory.advance()
      guard += 1
    }
    assert(accepted, "DMA command was not accepted")
    dut.instReq.valid.poke(false.B)
  }

  private def waitForTaskDone(
    dut: NeoDMATestHarness,
    memory: NeoDMAAXIMemoryModel,
    limit: Int
  ): Unit = {
    var done = false
    var guard = 0
    while (!done && guard < limit) {
      memory.drive()
      done = dut.taskDone.valid.peek().litToBoolean
      memory.advance()
      guard += 1
    }
    assert(done, s"DMA task did not complete in $limit cycles")
  }

  private def hasInterleavedBursts(ids: Seq[Int]): Boolean =
    ids.indices.exists { first =>
      val id = ids(first)
      (first + 1 until ids.length).find(ids(_) != id).exists { different =>
        ids.drop(different + 1).contains(id)
      }
    }

  private def physicalReadBurstCount(address: BigInt, rows: Int): Int = {
    var currentAddress = address - address % params.beatBytes
    var beatsRemaining = rows + 1
    var bursts = 0
    while (beatsRemaining != 0) {
      val beatsToPage = ((4096 - currentAddress % 4096) / params.beatBytes).toInt
      val beats = Seq(beatsRemaining, beatsToPage, params.maxBurstLen).min
      currentAddress += beats * params.beatBytes
      beatsRemaining -= beats
      bursts += 1
    }
    bursts
  }

  private def physicalWriteBurstCount(address: BigInt, rows: Int): Int = {
    var outputRow = 0
    var bursts = 0
    while (outputRow != rows) {
      val currentAddress = address + outputRow * params.beatBytes
      val alignedAddress = currentAddress - currentAddress % params.beatBytes
      val beatsToPage = ((4096 - alignedAddress % 4096) / params.beatBytes).toInt
      val maxPhysicalBeats = Math.min(beatsToPage, params.maxBurstLen)
      val availableRows = maxPhysicalBeats - 1
      if (availableRows == 0) {
        outputRow += 1
        bursts += 2
      } else {
        outputRow += Math.min(rows - outputRow, availableRows)
        bursts += 1
      }
    }
    bursts
  }

  private def alignedImageBytes(offset: Int, rows: Int): Int =
    ((offset + rows * params.beatBytes + params.beatBytes - 1) / params.beatBytes) * params.beatBytes

  private def packBytes(bytes: Seq[Int]): BigInt =
    bytes.zipWithIndex.foldLeft(BigInt(0)) { case (word, (byte, lane)) =>
      word | (BigInt(byte & 0xff) << (lane * 8))
    }

  private def expectedDestinationImage(
    sourceImage: Seq[Int],
    sourceOffset: Int,
    destinationImage: Seq[Int],
    destinationOffset: Int,
    realRows: Int,
    paddedRows: Int,
    requestPadding: Int,
    paddingBytes: Seq[Int]
  ): Seq[Int] = {
    val expected = destinationImage.toArray
    for (row <- 0 until paddedRows; lane <- 0 until params.beatBytes) {
      expected(destinationOffset + row * params.beatBytes + lane) =
        if (row < realRows && lane <= requestPadding) {
          sourceImage(sourceOffset + row * params.beatBytes + lane)
        } else {
          paddingBytes(lane % paddingBytes.length)
        }
    }
    expected.toSeq
  }

  it should "move data through real URAM with randomized interleaved AXI responses" in {
    val config = NeoDMAAXIMemoryModel.Config(
      seed = 0x4e454f444d41L,
      arReadyPercent = 70,
      awReadyPercent = 65,
      wReadyPercent = 60,
      minReadLatency = 2,
      maxReadLatency = 10,
      maxReadBeatGap = 2,
      minWriteResponseLatency = 2,
      maxWriteResponseLatency = 10,
      readReleaseAfterBursts = 4,
      writeReleaseAfterBursts = 4,
      forceReadInterleaving = true
    )

    simulate(new NeoDMATestHarness(params)) { dut =>
      val memory = new NeoDMAAXIMemoryModel(dut.axi, dut.clock, params.beatBytes, config)
      initialize(dut, memory)

      val sourceAddress = BigInt(0x10000)
      val uramAddress = BigInt(0)
      val destinationAddress = BigInt(0x20000)
      val transferBytes = 32 * params.beatBytes
      val sourceBytes = Seq.tabulate(transferBytes)(index => (index * 29 + index / 7 + 0x31) & 0xff)
      memory.load(sourceAddress, sourceBytes)

      pokeControl(dut, rows = 32, inputStride = 64, outputStride = 64)
      pushTask(
        dut,
        memory,
        sourceAddress,
        uramAddress,
        sourceIsDram = true,
        destinationIsDram = false
      )
      waitForTaskDone(dut, memory, limit = 5000)

      assert(memory.readAddresses.size == 4)
      assert(memory.readAddresses.forall(_.beats == 8))
      val readIssueOrder = memory.readAddresses.map(_.id).toSeq
      val readCompletionOrder = memory.readData.filter(_.last).map(_.id).toSeq
      assert(readCompletionOrder != readIssueOrder, "AXI read bursts did not complete out of order")
      assert(hasInterleavedBursts(memory.readData.map(_.id).toSeq), "AXI read bursts were not interleaved")

      pushTask(
        dut,
        memory,
        uramAddress,
        destinationAddress,
        sourceIsDram = false,
        destinationIsDram = true
      )
      waitForTaskDone(dut, memory, limit = 5000)

      assert(memory.bytes(destinationAddress, transferBytes) == sourceBytes)
      assert(memory.writeAddresses.size == 4)
      assert(memory.writeAddresses.forall(_.beats == 8))
      val writeIssueOrder = memory.writeAddresses.map(_.id).toSeq
      val writeCompletionOrder = memory.writeResponses.map(_.id).toSeq
      assert(writeCompletionOrder != writeIssueOrder, "AXI write responses did not complete out of order")
    }
  }

  it should "sustain peak read issue and write data throughput" in {
    val config = NeoDMAAXIMemoryModel.Config(
      seed = 0x50455246L,
      arReadyPercent = 100,
      awReadyPercent = 100,
      wReadyPercent = 100,
      minReadLatency = 0,
      maxReadLatency = 0,
      maxReadBeatGap = 0,
      minWriteResponseLatency = 0,
      maxWriteResponseLatency = 0,
      readReleaseAfterBursts = params.maxOutStanding,
      writeReleaseAfterBursts = params.maxOutStanding / params.maxBurstLen
    )

    simulate(new NeoDMATestHarness(params)) { dut =>
      val memory = new NeoDMAAXIMemoryModel(dut.axi, dut.clock, params.beatBytes, config)
      initialize(dut, memory)

      val sourceAddress = BigInt(0x40000)
      val destinationAddress = BigInt(0x80000)
      val expectedBytes = (0 until params.maxOutStanding).flatMap { row =>
        val rowBytes = Seq.tabulate(params.beatBytes)(lane => (row * 17 + lane * 5 + 3) & 0xff)
        memory.load(sourceAddress + row * 128, rowBytes)
        rowBytes
      }

      pokeControl(dut, rows = params.maxOutStanding, inputStride = 128, outputStride = 64)
      pushTask(
        dut,
        memory,
        sourceAddress,
        destination = destinationAddress,
        sourceIsDram = true,
        destinationIsDram = true
      )

      var guard = 0
      while (memory.readAddresses.size < params.maxOutStanding && guard < 300) {
        memory.tick()
        guard += 1
      }

      assert(memory.readAddresses.size == params.maxOutStanding)
      assert(memory.readAddresses.forall(_.beats == 1))
      assert(memory.readAddresses.map(_.id).toSeq == (0 until params.maxOutStanding))
      assert(memory.readAddresses.map(_.address).toSeq ==
        (0 until params.maxOutStanding).map(index => sourceAddress + index * 128))
      val issueCycles = memory.readAddresses.map(_.cycle).toSeq
      assert(issueCycles.zip(issueCycles.drop(1)).forall { case (left, right) => right == left + 1L })
      assert(memory.readData.isEmpty)

      guard = 0
      while (memory.writeData.size < params.maxOutStanding && guard < 3000) {
        memory.tick()
        guard += 1
      }

      val expectedWriteBursts = params.maxOutStanding / params.maxBurstLen
      assert(memory.writeAddresses.size == expectedWriteBursts)
      assert(memory.writeAddresses.forall(_.beats == params.maxBurstLen))
      assert(memory.writeData.size == params.maxOutStanding)
      assert(memory.writeResponses.isEmpty)

      val writeCycles = memory.writeData.map(_.cycle).toSeq
      assert(writeCycles.zip(writeCycles.drop(1)).forall { case (left, right) => right == left + 1L })

      memory.writeAddresses.foreach { address =>
        val beats = memory.writeData.filter(_.id == address.id).toSeq
        assert(beats.map(_.beat) == (0 until params.maxBurstLen))
        assert(beats.head.cycle == address.cycle)
        val cycles = beats.map(_.cycle)
        assert(cycles.zip(cycles.drop(1)).forall { case (left, right) => right == left + 1L })
      }
      assert(memory.bytes(destinationAddress, expectedBytes.length) == expectedBytes)

      waitForTaskDone(dut, memory, limit = 1000)
      assert(memory.writeResponses.size == expectedWriteBursts)
    }
  }

  it should "preserve randomized unaligned transfers under fully interleaved bursts" in {
    val requestRandom = new Random(0x554e414c49474eL)
    val transfers = (0 until 3).map { index =>
      val realRows = 9 + requestRandom.nextInt(5)
      val paddedRows = realRows + 1 + requestRandom.nextInt(4)
      val requestPadding = 16 + requestRandom.nextInt(47)
      val sourceOffset = 1 + requestRandom.nextInt(params.beatBytes - 1)
      val destinationOffset = 1 + requestRandom.nextInt(params.beatBytes - 1)
      val sourceAligned = BigInt(0x100000 + index * 0x10000 + 0x180)
      val destinationAligned = BigInt(0x200000 + index * 0x10000 + 0x800)
      val sourcePhysicalBytes = alignedImageBytes(sourceOffset, realRows)
      val destinationPhysicalBytes = alignedImageBytes(destinationOffset, paddedRows)
      val sourceImage = Seq.fill(sourcePhysicalBytes)(requestRandom.nextInt(256))
      val destinationImage = Seq.fill(destinationPhysicalBytes)(requestRandom.nextInt(256))
      val paddingBytes = Seq.fill(8)(requestRandom.nextInt(256))
      val expectedDestination = expectedDestinationImage(
        sourceImage,
        sourceOffset,
        destinationImage,
        destinationOffset,
        realRows,
        paddedRows,
        requestPadding,
        paddingBytes
      )

      RandomTransfer(
        source = sourceAligned + sourceOffset,
        destination = destinationAligned + destinationOffset,
        realRows = realRows,
        paddedRows = paddedRows,
        requestPadding = requestPadding,
        paddingBytes = paddingBytes,
        paddingValue = packBytes(paddingBytes),
        sourceAligned = sourceAligned,
        sourceImage = sourceImage,
        destinationAligned = destinationAligned,
        destinationImage = destinationImage,
        expectedDestination = expectedDestination,
        issueDelay = requestRandom.nextInt(7)
      )
    }

    val physicalTransactions = transfers.map(_.paddedRows + 1).sum
    val expectedReadBeats = transfers.map(_.realRows + 1).sum
    val expectedReadBursts = transfers.map(transfer =>
      physicalReadBurstCount(transfer.source, transfer.realRows)
    ).sum
    val expectedWriteBursts = transfers.map { transfer =>
      physicalWriteBurstCount(transfer.destination, transfer.realRows) +
        physicalWriteBurstCount(
          transfer.destination + transfer.realRows * params.beatBytes,
          transfer.paddedRows - transfer.realRows
        )
    }.sum
    require(physicalTransactions <= params.maxOutStanding)
    require(transfers.forall(transfer =>
      transfer.paddedRows > transfer.realRows && transfer.requestPadding < params.beatBytes - 1
    ))

    val config = NeoDMAAXIMemoryModel.Config(
      seed = 0x42555253544d4958L,
      arReadyPercent = 62,
      awReadyPercent = 67,
      wReadyPercent = 59,
      minReadLatency = 1,
      maxReadLatency = 15,
      maxReadBeatGap = 3,
      minWriteResponseLatency = 1,
      maxWriteResponseLatency = 15,
      readReleaseAfterBursts = expectedReadBursts,
      writeReleaseAfterBursts = expectedWriteBursts,
      forceReadInterleaving = true
    )

    simulate(new NeoDMATestHarness(params)) { dut =>
      val memory = new NeoDMAAXIMemoryModel(dut.axi, dut.clock, params.beatBytes, config)
      initialize(dut, memory)
      transfers.foreach { transfer =>
        memory.load(transfer.sourceAligned, transfer.sourceImage)
        memory.load(transfer.destinationAligned, transfer.destinationImage)
      }

      transfers.foreach { transfer =>
        (0 until transfer.issueDelay).foreach(_ => memory.tick())
        pokeControl(
          dut,
          rows = transfer.realRows,
          inputStride = params.beatBytes,
          outputStride = params.beatBytes,
          paddedRows = transfer.paddedRows,
          requestPadding = transfer.requestPadding,
          paddingValue = transfer.paddingValue
        )
        pushTask(
          dut,
          memory,
          transfer.source,
          transfer.destination,
          sourceIsDram = true,
          destinationIsDram = true
        )
      }

      var completedTasks = 0
      var guard = 0
      while (completedTasks != transfers.size && guard < 10000) {
        memory.drive()
        if (dut.taskDone.valid.peek().litToBoolean) completedTasks += 1
        memory.advance()
        guard += 1
      }
      assert(completedTasks == transfers.size)

      assert(memory.readAddresses.size == expectedReadBursts)
      assert(memory.readAddresses.count(_.beats == params.maxBurstLen) >= transfers.size)
      assert(memory.readData.size == expectedReadBeats)
      val readIds = memory.readData.map(_.id).toSeq
      assert(hasInterleavedBursts(readIds), "no read burst was interleaved")
      val fullBurstIds = memory.readAddresses.filter(_.beats == params.maxBurstLen).map(_.id).toSet
      assert(fullBurstIds.exists { id =>
        val positions = readIds.zipWithIndex.collect { case (`id`, position) => position }
        positions.last - positions.head + 1 > positions.size
      }, "no complete eight-beat burst was interrupted by another burst")

      val transactionStarts = transfers.scanLeft(0)((start, transfer) => start + transfer.paddedRows + 1)
      def commandFor(id: Int): Int =
        transfers.indices.find(index => id >= transactionStarts(index) && id < transactionStarts(index + 1)).get
      val responseCommands = readIds.map(commandFor)
      assert(hasInterleavedBursts(responseCommands), "responses from different commands were not interleaved")

      val readIssueOrder = memory.readAddresses.map(_.id).toSeq
      val readCompletionOrder = memory.readData.filter(_.last).map(_.id).toSeq
      assert(readCompletionOrder != readIssueOrder)
      assert(memory.writeAddresses.size == expectedWriteBursts)
      assert(memory.writeResponses.map(_.id).toSeq != memory.writeAddresses.map(_.id).toSeq)

      transfers.foreach { transfer =>
        assert(
          memory.bytes(transfer.destinationAligned, transfer.expectedDestination.length) ==
            transfer.expectedDestination
        )
      }
    }
  }

  it should "generate padding at one row per cycle and sustain continuous writes" in {
    val realRows = 1
    val paddedRows = 32
    val requestPadding = 23
    val sourceOffset = 5
    val destinationOffset = 11
    val sourceAligned = BigInt(0x300180)
    val destinationAligned = BigInt(0x380800)
    val sourceAddress = sourceAligned + sourceOffset
    val destinationAddress = destinationAligned + destinationOffset
    val paddingBytes = Seq(0x91, 0x27, 0xe3, 0x5a, 0x0d, 0xbc, 0x76, 0x48)
    val sourceImage = Seq.tabulate(alignedImageBytes(sourceOffset, realRows))(index => (index * 37 + 11) & 0xff)
    val destinationImage = Seq.tabulate(alignedImageBytes(destinationOffset, paddedRows)) { index =>
      (index * 19 + 0x53) & 0xff
    }
    val expectedDestination = expectedDestinationImage(
      sourceImage,
      sourceOffset,
      destinationImage,
      destinationOffset,
      realRows,
      paddedRows,
      requestPadding,
      paddingBytes
    )
    val expectedReadBursts = physicalReadBurstCount(sourceAddress, realRows)
    val paddingRows = paddedRows - realRows
    val expectedPaddingWriteBursts = physicalWriteBurstCount(
      destinationAddress + realRows * params.beatBytes,
      paddingRows
    )
    val expectedWriteBursts = physicalWriteBurstCount(destinationAddress, realRows) +
      expectedPaddingWriteBursts

    val config = NeoDMAAXIMemoryModel.Config(
      seed = 0x50414444494e47L,
      arReadyPercent = 100,
      awReadyPercent = 100,
      wReadyPercent = 100,
      minReadLatency = 0,
      maxReadLatency = 0,
      maxReadBeatGap = 0,
      minWriteResponseLatency = 0,
      maxWriteResponseLatency = 0,
      readReleaseAfterBursts = expectedReadBursts,
      writeReleaseAfterBursts = expectedWriteBursts,
      forceReadInterleaving = false
    )

    simulate(new NeoDMATestHarness(params)) { dut =>
      val memory = new NeoDMAAXIMemoryModel(dut.axi, dut.clock, params.beatBytes, config)
      initialize(dut, memory)
      memory.load(sourceAligned, sourceImage)
      memory.load(destinationAligned, destinationImage)

      pokeControl(
        dut,
        rows = realRows,
        inputStride = params.beatBytes,
        outputStride = params.beatBytes,
        paddedRows = paddedRows,
        requestPadding = requestPadding,
        paddingValue = packBytes(paddingBytes)
      )
      pushTask(
        dut,
        memory,
        sourceAddress,
        destinationAddress,
        sourceIsDram = true,
        destinationIsDram = true
      )
      waitForTaskDone(dut, memory, limit = 2000)

      val paddingAddress = destinationAddress + realRows * params.beatBytes
      val paddingAlignedAddress = paddingAddress - paddingAddress % params.beatBytes
      val paddingAddresses = memory.writeAddresses.filter(_.address >= paddingAlignedAddress).toSeq
      val paddingWriteIds = paddingAddresses.map(_.id).toSet
      val paddingData = memory.writeData.filter(beat => paddingWriteIds.contains(beat.id)).toSeq

      assert(memory.readAddresses.size == expectedReadBursts)
      assert(memory.writeAddresses.size == expectedWriteBursts)
      assert(paddingAddresses.size == expectedPaddingWriteBursts)
      assert(paddingData.size == paddingAddresses.map(_.beats).sum)
      assert(paddingData.map(_.cycle).sliding(2).forall {
        case Seq(left, right) => right == left + 1L
        case _ => true
      }, "padding write data did not remain continuous across burst boundaries")

      val paddingStartLatency = paddingAddresses.head.cycle - memory.readAddresses.last.cycle
      assert(
        paddingStartLatency <= paddingRows + 16,
        s"padding generation exceeded one row per cycle: latency=$paddingStartLatency rows=$paddingRows"
      )
      assert(memory.bytes(destinationAligned, expectedDestination.length) == expectedDestination)
    }
  }
}
