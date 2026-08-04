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
    requestReadSize: Int,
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
    dut.instResp.ready.poke(true.B)
    dut.sbComp.ready.poke(true.B)
    memory.initialize()
    dut.reset.poke(true.B)
    dut.clock.step(5)
    dut.reset.poke(false.B)
    dut.clock.step(4)
  }

  private def pushInstruction(
    dut: NeoDMATestHarness,
    memory: NeoDMAAXIMemoryModel,
    instruction: BigInt,
    rs1: BigInt = 0,
    rs2: BigInt = 0,
    rdData: BigInt = 0
  ): Unit = {
    dut.instReq.valid.poke(true.B)
    dut.instReq.bits.instWord.poke(instruction.U)
    dut.instReq.bits.rs1Data.poke(rs1.U)
    dut.instReq.bits.rs2Data.poke(rs2.U)
    dut.instReq.bits.rdData.poke(rdData.U)

    var accepted = false
    var guard = 0
    while (!accepted && guard < 100) {
      memory.drive()
      accepted = dut.instReq.ready.peek().litToBoolean
      memory.advance()
      guard += 1
    }
    assert(accepted, "DMA instruction was not accepted")
    dut.instReq.valid.poke(false.B)
  }

  private def programControl(
    dut: NeoDMATestHarness,
    memory: NeoDMAAXIMemoryModel,
    rows: Int,
    inputStride: Int,
    outputStride: Int,
    paddedRows: Int = -1,
    requestReadSize: Int = 63,
    paddingValue: BigInt = 0,
    requestWriteSize: Int = 63,
    tableSize: Int = 0,
    tableStride: Int = 64,
    bank: Int = 0
  ): Unit = {
    val outputRows = if (paddedRows < 0) rows else paddedRows
    val values = Seq[BigInt](
      rows - 1,
      0,
      0,
      0,
      inputStride,
      inputStride,
      0,
      0,
      outputStride,
      outputStride,
      0,
      0,
      6,
      outputRows - 1,
      requestReadSize,
      paddingValue,
      0,
      0,
      requestWriteSize,
      tableSize,
      tableStride
    )
    values.zipWithIndex.foreach { case (value, offset) =>
      val address = bank * 32 + offset
      val instruction = (BigInt(1) << 23) | (BigInt(address) << 13) | 0x0b
      pushInstruction(dut, memory, instruction, rdData = value)
    }
  }

  private def pushTask(
    dut: NeoDMATestHarness,
    memory: NeoDMAAXIMemoryModel,
    source: BigInt,
    destination: BigInt,
    sourceIsDram: Boolean,
    destinationIsDram: Boolean,
    gatherTable: Boolean = false,
    scatterTable: Boolean = false
  ): Unit = {
    val instruction =
      (BigInt(4) << 25) |
        (BigInt(if (gatherTable) 1 else 0) << 23) |
        (BigInt(if (scatterTable) 1 else 0) << 14) |
        (if (sourceIsDram) BigInt(1) << 13 else BigInt(0)) |
        (if (destinationIsDram) BigInt(1) << 12 else BigInt(0)) |
        0x0b

    pushInstruction(dut, memory, instruction, rs1 = source, rdData = destination)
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

  private def squareBatches(rows: Int, capacity: Int): Seq[(Int, Int)] = {
    require(capacity > 0)
    Iterator.iterate(0)(_ + capacity).takeWhile(_ < rows).map { firstRow =>
      firstRow -> Math.min(capacity, rows - firstRow)
    }.toSeq
  }

  private def realSquareCapacity(address: BigInt): Int =
    params.maxBurstLen - (if (address % params.beatBytes == 0) 0 else 1)

  private def physicalReadBurstCountForSquare(address: BigInt, rows: Int): Int = {
    var currentAddress = address - address % params.beatBytes
    var beatsRemaining = rows + (if (address % params.beatBytes == 0) 0 else 1)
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

  private def physicalReadBurstCount(address: BigInt, rows: Int): Int = {
    val capacity = realSquareCapacity(address)
    squareBatches(rows, capacity).map { case (firstRow, batchRows) =>
      physicalReadBurstCountForSquare(address + firstRow * params.beatBytes, batchRows)
    }.sum
  }

  private def physicalReadBeatCount(address: BigInt, rows: Int): Int = {
    val capacity = realSquareCapacity(address)
    squareBatches(rows, capacity).map { case (firstRow, batchRows) =>
      val batchAddress = address + firstRow * params.beatBytes
      batchRows + (if (batchAddress % params.beatBytes == 0) 0 else 1)
    }.sum
  }

  private def physicalWriteBurstCountForSquare(address: BigInt, rows: Int): Int = {
    var outputRow = 0
    var bursts = 0
    while (outputRow != rows) {
      val currentAddress = address + outputRow * params.beatBytes
      val alignedAddress = currentAddress - currentAddress % params.beatBytes
      val beatsToPage = ((4096 - alignedAddress % 4096) / params.beatBytes).toInt
      val maxPhysicalBeats = Math.min(beatsToPage, params.maxBurstLen)
      val extraWriteBeat = if (currentAddress % params.beatBytes == 0) 0 else 1
      val availableRows = maxPhysicalBeats - extraWriteBeat
      if (availableRows == 0) {
        outputRow += 1
        bursts += 1 + extraWriteBeat
      } else {
        outputRow += Math.min(rows - outputRow, availableRows)
        bursts += 1
      }
    }
    bursts
  }

  private def physicalWriteBurstCount(address: BigInt, rows: Int, squareCapacity: Int): Int =
    squareBatches(rows, squareCapacity).map { case (firstRow, batchRows) =>
      physicalWriteBurstCountForSquare(address + firstRow * params.beatBytes, batchRows)
    }.sum

  private def alignedImageBytes(offset: Int, rows: Int): Int =
    ((offset + rows * params.beatBytes + params.beatBytes - 1) / params.beatBytes) * params.beatBytes

  private def packBytes(bytes: Seq[Int]): BigInt =
    bytes.zipWithIndex.foldLeft(BigInt(0)) { case (word, (byte, lane)) =>
      word | (BigInt(byte & 0xff) << (lane * 8))
    }

  private def pointerBytes(pointer: BigInt): Seq[Int] =
    Seq.tabulate(8)(byte => ((pointer >> (byte * 8)) & 0xff).toInt)

  private def expectedDestinationImage(
    sourceImage: Seq[Int],
    sourceOffset: Int,
    destinationImage: Seq[Int],
    destinationOffset: Int,
    realRows: Int,
    paddedRows: Int,
    requestReadSize: Int,
    paddingBytes: Seq[Int]
  ): Seq[Int] = {
    val expected = destinationImage.toArray
    for (row <- 0 until paddedRows; lane <- 0 until params.beatBytes) {
      expected(destinationOffset + row * params.beatBytes + lane) =
        if (row < realRows && lane <= requestReadSize) {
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

      programControl(dut, memory, rows = 32, inputStride = 64, outputStride = 64)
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

  it should "preserve bytes beyond requestWriteSize in real URAM" in {
    val config = NeoDMAAXIMemoryModel.Config(
      seed = 0x575249544553495aL,
      arReadyPercent = 100,
      awReadyPercent = 100,
      wReadyPercent = 100,
      minReadLatency = 0,
      maxReadLatency = 0,
      maxReadBeatGap = 0,
      minWriteResponseLatency = 0,
      maxWriteResponseLatency = 0,
      forceReadInterleaving = false
    )

    simulate(new NeoDMATestHarness(params)) { dut =>
      val memory = new NeoDMAAXIMemoryModel(dut.axi, dut.clock, params.beatBytes, config)
      initialize(dut, memory)

      val initialSource = BigInt(0x400000)
      val updateSource = BigInt(0x410000)
      val destination = BigInt(0x420000)
      val uramAddress = BigInt(0)
      val initialBytes = Seq.tabulate(params.beatBytes)(lane => (lane * 5 + 0x21) & 0xff)
      val updateBytes = Seq.tabulate(params.beatBytes)(lane => (lane * 11 + 0x73) & 0xff)
      memory.load(initialSource, initialBytes)
      memory.load(updateSource, updateBytes)
      memory.load(destination, Seq.fill(params.beatBytes)(0xcc))

      programControl(dut, memory, rows = 1, inputStride = 64, outputStride = 64)
      pushTask(dut, memory, initialSource, uramAddress, sourceIsDram = true, destinationIsDram = false)
      waitForTaskDone(dut, memory, limit = 1000)

      programControl(
        dut,
        memory,
        rows = 1,
        inputStride = 64,
        outputStride = 64,
        requestWriteSize = 23
      )
      pushTask(dut, memory, updateSource, uramAddress, sourceIsDram = true, destinationIsDram = false)
      waitForTaskDone(dut, memory, limit = 1000)

      programControl(
        dut,
        memory,
        rows = 1,
        inputStride = 64,
        outputStride = 64,
        requestWriteSize = 63
      )
      pushTask(dut, memory, uramAddress, destination, sourceIsDram = false, destinationIsDram = true)
      waitForTaskDone(dut, memory, limit = 1000)

      assert(memory.readAddresses.size == 2)
      assert(memory.writeAddresses.size == 1)
      assert(memory.bytes(destination, params.beatBytes) == updateBytes.take(24) ++ initialBytes.drop(24))
    }
  }

  it should "preserve bytes outside an unaligned partial DRAM write" in {
    val config = NeoDMAAXIMemoryModel.Config(
      seed = 0x4452414d50415254L,
      arReadyPercent = 100,
      awReadyPercent = 100,
      wReadyPercent = 100,
      minReadLatency = 0,
      maxReadLatency = 0,
      maxReadBeatGap = 0,
      minWriteResponseLatency = 0,
      maxWriteResponseLatency = 0,
      forceReadInterleaving = false
    )

    simulate(new NeoDMATestHarness(params)) { dut =>
      val memory = new NeoDMAAXIMemoryModel(dut.axi, dut.clock, params.beatBytes, config)
      initialize(dut, memory)

      val source = BigInt(0x430000)
      val destinationBase = BigInt(0x440000)
      val destinationOffset = 20
      val sourceBytes = Seq.tabulate(params.beatBytes)(lane => (lane * 17 + 0x39) & 0xff)
      val destinationBytes = Seq.fill(params.beatBytes)(0xa5)
      val expected = destinationBytes.indices.map { lane =>
        if (lane >= destinationOffset && lane < destinationOffset + 4) {
          sourceBytes(lane - destinationOffset)
        } else {
          destinationBytes(lane)
        }
      }
      memory.load(source, sourceBytes)
      memory.load(destinationBase, destinationBytes)

      programControl(
        dut,
        memory,
        rows = 1,
        inputStride = params.beatBytes,
        outputStride = params.beatBytes,
        requestReadSize = 3,
        requestWriteSize = 3
      )
      pushTask(
        dut,
        memory,
        source,
        destinationBase + destinationOffset,
        sourceIsDram = true,
        destinationIsDram = true
      )
      waitForTaskDone(dut, memory, limit = 1000)

      assert(memory.writeAddresses.map(write => (write.address, write.beats)).toSeq ==
        Seq((destinationBase, 1)))
      assert(memory.bytes(destinationBase, params.beatBytes) == expected)
    }
  }

  it should "execute gather and scatter tables and report only their final expanded task" in {
    val config = NeoDMAAXIMemoryModel.Config(
      seed = 0x53434154544552L,
      arReadyPercent = 73,
      awReadyPercent = 71,
      wReadyPercent = 67,
      minReadLatency = 1,
      maxReadLatency = 7,
      maxReadBeatGap = 2,
      minWriteResponseLatency = 1,
      maxWriteResponseLatency = 7,
      forceReadInterleaving = true
    )

    simulate(new NeoDMATestHarness(params)) { dut =>
      val memory = new NeoDMAAXIMemoryModel(dut.axi, dut.clock, params.beatBytes, config)
      initialize(dut, memory)

      val tableSource = BigInt(0x500000)
      val tableBase = BigInt(0)
      val gatherBase = tableBase
      val scatterBase = tableBase + 32
      val gatherPointers = (0 until 4).map(index => BigInt(0x600000 + index * 0x1000))
      val scatterPointers = (0 until 4).map(index => BigInt(0x700000 + index * 0x1000))
      val sourceRows = gatherPointers.indices.map { index =>
        Seq.tabulate(params.beatBytes)(lane => (index * 41 + lane * 13 + 0x25) & 0xff)
      }

      memory.load(tableSource, gatherPointers.flatMap(pointerBytes) ++ scatterPointers.flatMap(pointerBytes))
      gatherPointers.zip(sourceRows).foreach { case (address, data) => memory.load(address, data) }

      programControl(dut, memory, rows = 1, inputStride = 64, outputStride = 64)
      pushTask(
        dut,
        memory,
        tableSource,
        tableBase,
        sourceIsDram = true,
        destinationIsDram = false
      )
      waitForTaskDone(dut, memory, limit = 1000)

      programControl(
        dut,
        memory,
        rows = 1,
        inputStride = 64,
        outputStride = 64,
        tableSize = 3,
        tableStride = 64
      )
      dut.sbComp.ready.poke(false.B)
      pushTask(
        dut,
        memory,
        gatherBase,
        scatterBase,
        sourceIsDram = true,
        destinationIsDram = true,
        gatherTable = true,
        scatterTable = true
      )
      pushInstruction(dut, memory, (BigInt(1) << 13) | 0x0b, rdData = 0x2468ace0)

      var reports = 0
      var guard = 0
      while ((!dut.sbComp.valid.peek().litToBoolean || memory.writeResponses.size < 4) && guard < 3000) {
        memory.drive()
        if (dut.taskDone.valid.peek().litToBoolean) reports += 1
        memory.advance()
        guard += 1
      }
      for (_ <- 0 until 5) {
        memory.drive()
        if (dut.taskDone.valid.peek().litToBoolean) reports += 1
        memory.advance()
      }

      assert(dut.sbComp.valid.peek().litToBoolean)
      assert(dut.sbComp.bits.entryId.peek().litValue == BigInt(0x2468ace0L))
      assert(reports == 1)
      scatterPointers.zip(sourceRows).foreach { case (address, expected) =>
        assert(memory.bytes(address, params.beatBytes) == expected)
      }

      dut.sbComp.ready.poke(true.B)
      memory.tick()
    }
  }

  it should "copy randomized four-byte elements from DDR to URAM and back through gather-scatter tables" in {
    val requestRandom = new Random(0x34425441424c45L)
    val elementCount = 9 + requestRandom.nextInt(3)
    val tableRows = (elementCount * 8 + params.beatBytes - 1) / params.beatBytes
    val tableImageBytes = tableRows * params.beatBytes

    val ddrSlots = (0 until elementCount).map { index =>
      BigInt(0xa00000 + index * 0x200 + (1 + requestRandom.nextInt(15)) * 4)
    }
    val uramSlots = (0 until elementCount).map(index => BigInt(0x1000 + index * 0x80))
    val gatherPointers = requestRandom.shuffle(ddrSlots)
    val scatterPointers = requestRandom.shuffle(uramSlots)
    val elements = Seq.fill(elementCount)(Seq.fill(4)(1 + requestRandom.nextInt(254)))

    require(elementCount % 4 != 0)
    require(gatherPointers.forall(pointer => pointer % 4 == 0 && pointer % params.beatBytes != 0))
    require(scatterPointers.forall(_ % params.beatBytes == 0))

    val config = NeoDMAAXIMemoryModel.Config(
      seed = 0x4455414c544142L,
      arReadyPercent = 63,
      awReadyPercent = 69,
      wReadyPercent = 61,
      minReadLatency = 1,
      maxReadLatency = 11,
      maxReadBeatGap = 3,
      minWriteResponseLatency = 1,
      maxWriteResponseLatency = 11,
      forceReadInterleaving = true
    )

    simulate(new NeoDMATestHarness(params)) { dut =>
      val memory = new NeoDMAAXIMemoryModel(dut.axi, dut.clock, params.beatBytes, config)
      initialize(dut, memory)

      val gatherTableSource = BigInt(0x800000)
      val scatterTableSource = BigInt(0x810000)
      val gatherTableBase = BigInt(0)
      val scatterTableBase = BigInt(0x200)

      def preloadTable(source: BigInt, destination: BigInt, pointers: Seq[BigInt]): Unit = {
        val tableImage = pointers.flatMap(pointerBytes).padTo(tableImageBytes, 0)
        memory.load(source, tableImage)
        programControl(
          dut,
          memory,
          rows = tableRows,
          inputStride = params.beatBytes,
          outputStride = params.beatBytes
        )
        pushTask(
          dut,
          memory,
          source,
          destination,
          sourceIsDram = true,
          destinationIsDram = false
        )
        waitForTaskDone(dut, memory, limit = 2000)
      }

      gatherPointers.zip(elements).foreach { case (pointer, data) => memory.load(pointer, data) }
      preloadTable(gatherTableSource, gatherTableBase, gatherPointers)
      preloadTable(scatterTableSource, scatterTableBase, scatterPointers)

      programControl(
        dut,
        memory,
        rows = 1,
        inputStride = params.beatBytes,
        outputStride = params.beatBytes,
        requestReadSize = 3,
        requestWriteSize = 3,
        tableSize = elementCount - 1
      )
      pushTask(
        dut,
        memory,
        gatherTableBase,
        scatterTableBase,
        sourceIsDram = true,
        destinationIsDram = false,
        gatherTable = true,
        scatterTable = true
      )
      waitForTaskDone(dut, memory, limit = 5000)

      gatherPointers.foreach { pointer =>
        val aligned = pointer - pointer % params.beatBytes
        memory.load(aligned, Seq.fill(params.beatBytes * 2)(0xa5))
      }

      programControl(
        dut,
        memory,
        rows = 1,
        inputStride = params.beatBytes,
        outputStride = params.beatBytes,
        requestReadSize = 3,
        requestWriteSize = 3,
        tableSize = elementCount - 1
      )
      pushTask(
        dut,
        memory,
        scatterTableBase,
        gatherTableBase,
        sourceIsDram = false,
        destinationIsDram = true,
        gatherTable = true,
        scatterTable = true
      )
      waitForTaskDone(dut, memory, limit = 5000)

      gatherPointers.zip(elements).foreach { case (pointer, expected) =>
        val aligned = pointer - pointer % params.beatBytes
        val offset = (pointer - aligned).toInt
        val expectedBeat = Seq.tabulate(params.beatBytes) { lane =>
          if (lane >= offset && lane < offset + expected.length) expected(lane - offset) else 0xa5
        }
        assert(memory.bytes(aligned, params.beatBytes) == expectedBeat)
      }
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

      programControl(
        dut,
        memory,
        rows = params.maxOutStanding,
        inputStride = 128,
        outputStride = 64
      )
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
      assert(
        writeCycles.zip(writeCycles.drop(1)).forall { case (left, right) => right == left + 1L },
        s"write data was not continuous: ${writeCycles.mkString(", ")}; " +
          s"AW cycles: ${memory.writeAddresses.map(_.cycle).mkString(", ")}"
      )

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
      val requestReadSize = 16 + requestRandom.nextInt(47)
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
        requestReadSize,
        paddingBytes
      )

      RandomTransfer(
        source = sourceAligned + sourceOffset,
        destination = destinationAligned + destinationOffset,
        realRows = realRows,
        paddedRows = paddedRows,
        requestReadSize = requestReadSize,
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

    val realSquareCounts = transfers.map { transfer =>
      squareBatches(transfer.realRows, realSquareCapacity(transfer.source)).size
    }
    val physicalTransactions = transfers.zip(realSquareCounts).map {
      case (transfer, realSquares) => transfer.paddedRows + realSquares
    }.sum
    val expectedReadBeats = transfers.map(transfer =>
      physicalReadBeatCount(transfer.source, transfer.realRows)
    ).sum
    val expectedReadBursts = transfers.map(transfer =>
      physicalReadBurstCount(transfer.source, transfer.realRows)
    ).sum
    val expectedWriteBursts = transfers.map { transfer =>
      val realCapacity = realSquareCapacity(transfer.source)
      physicalWriteBurstCount(transfer.destination, transfer.realRows, realCapacity) +
        physicalWriteBurstCount(
          transfer.destination + transfer.realRows * params.beatBytes,
          transfer.paddedRows - transfer.realRows,
          params.maxBurstLen
        )
    }.sum
    require(physicalTransactions <= params.maxOutStanding)
    require(transfers.forall(transfer =>
      transfer.paddedRows > transfer.realRows && transfer.requestReadSize < params.beatBytes - 1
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
        programControl(
          dut,
          memory,
          rows = transfer.realRows,
          inputStride = params.beatBytes,
          outputStride = params.beatBytes,
          paddedRows = transfer.paddedRows,
          requestReadSize = transfer.requestReadSize,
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

      val transactionStarts = transfers.zip(realSquareCounts).scanLeft(0) {
        case (start, (transfer, realSquares)) => start + transfer.paddedRows + realSquares
      }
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

  it should "preserve unaligned rows with non-64-byte input and output strides" in {
    val rows = 12
    val sourceStride = 96
    val destinationStride = 80
    val sourceOffset = 13
    val destinationOffset = 7
    val sourceBase = BigInt(0x480000)
    val destinationBase = BigInt(0x580800)
    val sourceAddress = sourceBase + sourceOffset
    val destinationAddress = destinationBase + destinationOffset
    val sourceImage = Array.fill(sourceOffset + (rows - 1) * sourceStride + 128)(0xa5)
    val destinationImage = Array.fill(destinationOffset + (rows - 1) * destinationStride + 128)(0x5a)
    val expectedDestination = destinationImage.clone()
    val rowData = Seq.tabulate(rows) { row =>
      Seq.tabulate(params.beatBytes)(lane => (row * 41 + lane * 13 + 7) & 0xff)
    }
    rowData.zipWithIndex.foreach { case (data, row) =>
      data.zipWithIndex.foreach { case (byte, lane) =>
        sourceImage(sourceOffset + row * sourceStride + lane) = byte
        expectedDestination(destinationOffset + row * destinationStride + lane) = byte
      }
    }

    val config = NeoDMAAXIMemoryModel.Config(
      seed = 0x535452494445L,
      arReadyPercent = 100,
      awReadyPercent = 73,
      wReadyPercent = 67,
      minReadLatency = 1,
      maxReadLatency = 15,
      maxReadBeatGap = 3,
      minWriteResponseLatency = 1,
      maxWriteResponseLatency = 12,
      readReleaseAfterBursts = rows,
      writeReleaseAfterBursts = rows,
      forceReadInterleaving = true
    )

    simulate(new NeoDMATestHarness(params)) { dut =>
      val memory = new NeoDMAAXIMemoryModel(dut.axi, dut.clock, params.beatBytes, config)
      initialize(dut, memory)
      memory.load(sourceBase, sourceImage.toSeq)
      memory.load(destinationBase, destinationImage.toSeq)

      programControl(
        dut,
        memory,
        rows = rows,
        inputStride = sourceStride,
        outputStride = destinationStride
      )
      pushTask(
        dut,
        memory,
        sourceAddress,
        destinationAddress,
        sourceIsDram = true,
        destinationIsDram = true
      )
      waitForTaskDone(dut, memory, limit = 5000)

      assert(memory.readAddresses.size == rows)
      assert(memory.readAddresses.forall(_.beats == 2))
      assert(memory.readAddresses.map(_.address).toSeq == (0 until rows).map { row =>
        val address = sourceAddress + row * sourceStride
        address - address % params.beatBytes
      })
      val readIssueCycles = memory.readAddresses.map(_.cycle).toSeq
      assert(readIssueCycles.zip(readIssueCycles.drop(1)).forall {
        case (left, right) => right == left + 2L
      })
      assert(memory.readData.size == rows * 2)

      assert(memory.writeAddresses.size == rows)
      assert(memory.writeAddresses.forall(_.beats == 2))
      assert(memory.writeData.size == rows * 2)
      assert(memory.bytes(destinationBase, expectedDestination.length) == expectedDestination.toSeq)
    }
  }

  it should "generate padding at one row per cycle and sustain continuous writes" in {
    val realRows = 1
    val paddedRows = 32
    val requestReadSize = 23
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
      requestReadSize,
      paddingBytes
    )
    val expectedReadBursts = physicalReadBurstCount(sourceAddress, realRows)
    val paddingRows = paddedRows - realRows
    val expectedPaddingWriteBursts = physicalWriteBurstCount(
      destinationAddress + realRows * params.beatBytes,
      paddingRows,
      params.maxBurstLen
    )
    val expectedWriteBursts = physicalWriteBurstCount(
      destinationAddress,
      realRows,
      realSquareCapacity(sourceAddress)
    ) +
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

      programControl(
        dut,
        memory,
        rows = realRows,
        inputStride = params.beatBytes,
        outputStride = params.beatBytes,
        paddedRows = paddedRows,
        requestReadSize = requestReadSize,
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
