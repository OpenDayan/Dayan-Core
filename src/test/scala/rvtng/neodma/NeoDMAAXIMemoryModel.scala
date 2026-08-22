package rvtng.neodma

import chisel3._
import chisel3.simulator.PeekPokeAPI._
import freechips.rocketchip.amba.axi4.AXI4Bundle

import scala.collection.mutable
import scala.util.Random

private[neodma] object NeoDMAAXIMemoryModel {
  final case class Config(
    seed: Long,
    arReadyPercent: Int = 75,
    awReadyPercent: Int = 75,
    wReadyPercent: Int = 75,
    minReadLatency: Int = 1,
    maxReadLatency: Int = 12,
    maxReadBeatGap: Int = 2,
    minWriteResponseLatency: Int = 1,
    maxWriteResponseLatency: Int = 12,
    readReleaseAfterBursts: Int = 0,
    writeReleaseAfterBursts: Int = 0,
    forceReadInterleaving: Boolean = true,
    readResponsesEnabled: Boolean = true,
    writeResponsesEnabled: Boolean = true
  ) {
    Seq(arReadyPercent, awReadyPercent, wReadyPercent).foreach(percent => require(percent >= 0 && percent <= 100))
    require(minReadLatency >= 0 && maxReadLatency >= minReadLatency)
    require(maxReadBeatGap >= 0)
    require(minWriteResponseLatency >= 0 && maxWriteResponseLatency >= minWriteResponseLatency)
    require(readReleaseAfterBursts >= 0 && writeReleaseAfterBursts >= 0)
  }

  final case class ReadAddress(cycle: Long, id: Int, address: BigInt, beats: Int)
  final case class ReadData(cycle: Long, id: Int, beat: Int, last: Boolean)
  final case class WriteAddress(cycle: Long, id: Int, address: BigInt, beats: Int)
  final case class WriteData(cycle: Long, id: Int, beat: Int, last: Boolean)
  final case class WriteResponse(cycle: Long, id: Int)

  private final class PendingRead(
    val issue: ReadAddress,
    var nextBeat: Int,
    var readyCycle: Long
  )

  private final class PendingWrite(
    val issue: WriteAddress,
    var nextBeat: Int
  )

  private final case class PendingWriteData(
    cycle: Long,
    data: BigInt,
    strobe: BigInt,
    last: Boolean
  )

  private final case class PendingWriteResponse(id: Int, readyCycle: Long)
}

private[neodma] final class NeoDMAAXIMemoryModel(
  axi: AXI4Bundle,
  clock: Clock,
  beatBytes: Int,
  config: NeoDMAAXIMemoryModel.Config
) {
  import NeoDMAAXIMemoryModel._

  require(beatBytes > 0 && (beatBytes & (beatBytes - 1)) == 0)

  val readAddresses = mutable.ArrayBuffer.empty[ReadAddress]
  val readData = mutable.ArrayBuffer.empty[ReadData]
  val writeAddresses = mutable.ArrayBuffer.empty[WriteAddress]
  val writeData = mutable.ArrayBuffer.empty[WriteData]
  val writeResponses = mutable.ArrayBuffer.empty[WriteResponse]

  private val random = new Random(config.seed)
  private val memory = mutable.Map.empty[BigInt, Int].withDefaultValue(0)
  private val pendingReads = mutable.ArrayBuffer.empty[PendingRead]
  private val pendingWrites = mutable.ArrayBuffer.empty[PendingWrite]
  private val pendingWriteData = mutable.ArrayBuffer.empty[PendingWriteData]
  private val pendingWriteResponses = mutable.ArrayBuffer.empty[PendingWriteResponse]

  private var activeRead: Option[PendingRead] = None
  private var activeWriteResponse: Option[PendingWriteResponse] = None
  private var lastReadId: Option[Int] = None
  private var completedWriteBursts = 0
  private var driven = false
  private var currentCycle = 0L

  private var heldAr: Option[(Int, BigInt, Int)] = None
  private var heldAw: Option[(Int, BigInt, Int)] = None
  private var heldW: Option[(BigInt, BigInt, Boolean)] = None

  def cycle: Long = currentCycle

  def load(address: BigInt, bytes: Seq[Int]): Unit = {
    bytes.zipWithIndex.foreach { case (byte, index) =>
      memory(address + index) = byte & 0xff
    }
  }

  def bytes(address: BigInt, length: Int): Seq[Int] =
    Seq.tabulate(length)(index => memory(address + index))

  def initialize(): Unit = {
    axi.ar.ready.poke(false.B)
    axi.r.valid.poke(false.B)
    axi.r.bits.id.poke(0.U)
    axi.r.bits.data.poke(0.U)
    axi.r.bits.resp.poke(0.U)
    axi.r.bits.last.poke(false.B)
    axi.aw.ready.poke(false.B)
    axi.w.ready.poke(false.B)
    axi.b.valid.poke(false.B)
    axi.b.bits.id.poke(0.U)
    axi.b.bits.resp.poke(0.U)
  }

  def drive(): Unit = {
    require(!driven, "AXI model was driven twice without advancing the clock")

    axi.ar.ready.poke(randomReady(config.arReadyPercent).B)
    axi.aw.ready.poke(randomReady(config.awReadyPercent).B)
    axi.w.ready.poke(randomReady(config.wReadyPercent).B)

    if (activeRead.isEmpty && readGateOpen) {
      val eligible = pendingReads.filter(_.readyCycle <= currentCycle)
      val candidates = if (config.forceReadInterleaving && eligible.size > 1) {
        lastReadId.map(id => eligible.filter(_.issue.id != id)).filter(_.nonEmpty).getOrElse(eligible)
      } else {
        eligible
      }
      if (candidates.nonEmpty) {
        activeRead = Some(candidates(random.nextInt(candidates.size)))
      }
    }

    activeRead match {
      case Some(burst) =>
        val beat = burst.nextBeat
        axi.r.valid.poke(true.B)
        axi.r.bits.id.poke(burst.issue.id.U)
        axi.r.bits.data.poke(readWord(burst.issue.address + beat * beatBytes).U)
        axi.r.bits.resp.poke(0.U)
        axi.r.bits.last.poke((beat + 1 == burst.issue.beats).B)
      case None =>
        axi.r.valid.poke(false.B)
        axi.r.bits.id.poke(0.U)
        axi.r.bits.data.poke(0.U)
        axi.r.bits.resp.poke(0.U)
        axi.r.bits.last.poke(false.B)
    }

    if (activeWriteResponse.isEmpty && writeResponseGateOpen) {
      val eligible = pendingWriteResponses.filter(_.readyCycle <= currentCycle)
      if (eligible.nonEmpty) {
        activeWriteResponse = Some(eligible(random.nextInt(eligible.size)))
      }
    }

    activeWriteResponse match {
      case Some(response) =>
        axi.b.valid.poke(true.B)
        axi.b.bits.id.poke(response.id.U)
        axi.b.bits.resp.poke(0.U)
      case None =>
        axi.b.valid.poke(false.B)
        axi.b.bits.id.poke(0.U)
        axi.b.bits.resp.poke(0.U)
    }

    driven = true
  }

  def advance(): Unit = {
    require(driven, "AXI model must be driven before advancing the clock")

    val arValid = axi.ar.valid.peek().litToBoolean
    val arReady = axi.ar.ready.peek().litToBoolean
    val arSnapshot = if (arValid) Some((
      axi.ar.bits.id.peek().litValue.toInt,
      axi.ar.bits.addr.peek().litValue,
      axi.ar.bits.len.peek().litValue.toInt + 1
    )) else None
    heldAr.foreach(previous => assert(arValid && arSnapshot.contains(previous), "AR changed while stalled"))
    heldAr = if (arValid && !arReady) arSnapshot else None

    val awValid = axi.aw.valid.peek().litToBoolean
    val awReady = axi.aw.ready.peek().litToBoolean
    val awSnapshot = if (awValid) Some((
      axi.aw.bits.id.peek().litValue.toInt,
      axi.aw.bits.addr.peek().litValue,
      axi.aw.bits.len.peek().litValue.toInt + 1
    )) else None
    heldAw.foreach(previous => assert(awValid && awSnapshot.contains(previous), "AW changed while stalled"))
    heldAw = if (awValid && !awReady) awSnapshot else None

    val wValid = axi.w.valid.peek().litToBoolean
    val wReady = axi.w.ready.peek().litToBoolean
    val wSnapshot = if (wValid) Some((
      axi.w.bits.data.peek().litValue,
      axi.w.bits.strb.peek().litValue,
      axi.w.bits.last.peek().litToBoolean
    )) else None
    heldW.foreach(previous => assert(wValid && wSnapshot.contains(previous), "W changed while stalled"))
    heldW = if (wValid && !wReady) wSnapshot else None

    val arFire = arValid && arReady
    val awFire = awValid && awReady
    val wFire = wValid && wReady
    val rFire = activeRead.nonEmpty && axi.r.ready.peek().litToBoolean
    val bFire = activeWriteResponse.nonEmpty && axi.b.ready.peek().litToBoolean

    if (arFire) {
      assert(axi.ar.bits.size.peek().litValue.toInt == Integer.numberOfTrailingZeros(beatBytes))
      assert(axi.ar.bits.burst.peek().litValue == 1)
    }
    if (awFire) {
      assert(axi.aw.bits.size.peek().litValue.toInt == Integer.numberOfTrailingZeros(beatBytes))
      assert(axi.aw.bits.burst.peek().litValue == 1)
    }

    val firedRead = if (rFire) activeRead else None
    val firedWriteResponse = if (bFire) activeWriteResponse else None
    val firedWriteData = if (wFire) wSnapshot else None

    clock.step()

    if (arFire) {
      val (id, address, beats) = arSnapshot.get
      assert(address % beatBytes == 0, s"unaligned AR address 0x${address.toString(16)}")
      assert((address & 0xfff) + beats * beatBytes <= 4096, "AR burst crossed a four-kilobyte boundary")
      assert(!pendingReads.exists(_.issue.id == id), s"AR id $id was reused before completion")
      val issue = ReadAddress(currentCycle, id, address, beats)
      readAddresses += issue
      pendingReads += new PendingRead(issue, 0, currentCycle + randomLatency(
        config.minReadLatency,
        config.maxReadLatency
      ))
    }

    if (awFire) {
      val (id, address, beats) = awSnapshot.get
      assert(address % beatBytes == 0, s"unaligned AW address 0x${address.toString(16)}")
      assert((address & 0xfff) + beats * beatBytes <= 4096, "AW burst crossed a four-kilobyte boundary")
      assert(!pendingWrites.exists(_.issue.id == id), s"AW id $id was reused before completion")
      assert(!pendingWriteResponses.exists(_.id == id), s"AW id $id was reused before its response")
      val issue = WriteAddress(currentCycle, id, address, beats)
      writeAddresses += issue
      pendingWrites += new PendingWrite(issue, 0)
    }

    firedWriteData.foreach { case (data, strobe, last) =>
      pendingWriteData += PendingWriteData(currentCycle, data, strobe, last)
    }

    while (pendingWrites.nonEmpty && pendingWriteData.nonEmpty) {
      val burst = pendingWrites.head
      val beat = pendingWriteData.remove(0)
      val expectedLast = burst.nextBeat + 1 == burst.issue.beats
      assert(beat.last == expectedLast, s"W.last mismatch for id ${burst.issue.id}")
      writeWord(burst.issue.address + burst.nextBeat * beatBytes, beat.data, beat.strobe)
      writeData += WriteData(beat.cycle, burst.issue.id, burst.nextBeat, beat.last)
      burst.nextBeat += 1
      if (expectedLast) {
        pendingWrites.remove(0)
        completedWriteBursts += 1
        pendingWriteResponses += PendingWriteResponse(
          burst.issue.id,
          currentCycle + randomLatency(config.minWriteResponseLatency, config.maxWriteResponseLatency)
        )
      }
    }

    firedRead.foreach { burst =>
      val last = burst.nextBeat + 1 == burst.issue.beats
      readData += ReadData(currentCycle, burst.issue.id, burst.nextBeat, last)
      lastReadId = Some(burst.issue.id)
      if (last) {
        pendingReads -= burst
      } else {
        burst.nextBeat += 1
        burst.readyCycle = currentCycle + 1 + random.nextInt(config.maxReadBeatGap + 1)
      }
      activeRead = None
    }

    firedWriteResponse.foreach { response =>
      writeResponses += WriteResponse(currentCycle, response.id)
      pendingWriteResponses -= response
      activeWriteResponse = None
    }

    currentCycle += 1
    driven = false
  }

  def tick(): Unit = {
    drive()
    advance()
  }

  private def readGateOpen: Boolean =
    config.readResponsesEnabled && readAddresses.size >= config.readReleaseAfterBursts

  private def writeResponseGateOpen: Boolean =
    config.writeResponsesEnabled && completedWriteBursts >= config.writeReleaseAfterBursts

  private def randomReady(percent: Int): Boolean =
    percent == 100 || (percent != 0 && random.nextInt(100) < percent)

  private def randomLatency(minimum: Int, maximum: Int): Int =
    minimum + random.nextInt(maximum - minimum + 1)

  private def readWord(address: BigInt): BigInt =
    (0 until beatBytes).foldLeft(BigInt(0)) { case (word, lane) =>
      word | (BigInt(memory(address + lane)) << (lane * 8))
    }

  private def writeWord(address: BigInt, data: BigInt, strobe: BigInt): Unit = {
    for (lane <- 0 until beatBytes if strobe.testBit(lane)) {
      memory(address + lane) = ((data >> (lane * 8)) & 0xff).toInt
    }
  }
}
