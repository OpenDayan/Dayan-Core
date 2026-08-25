package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.TensorInst

import scala.collection.mutable

/**
  * Scheduling/address-generation projection of the FlashAttention configuration
  * B=1, Hq=1, Hkv=1, Nq=192, Nk=128, D=64, causal=false.
  *
  * FlashAttentionVecFlowSpec checks the complete 73/6/5-instruction arithmetic
  * dependency chains. This test stresses their real block shape: three 64-row Q
  * consumers, two KV iterations (online-softmax plus O update), and one final
  * normalization block per consumer. A two-instruction load/store body keeps the
  * test focused on VFork row expansion, iterator address generation, block-slot
  * reuse, VecGroup arbitration, and the 128-byte LSU over four 32-byte URAM channels.
  */
class FlashAttentionPipelineShapeSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "FlashAttention FlexVec pipeline shape"

  private val params = VecParams(
    maxInstCount = 64,
    maxInflightBlock = 4,
    maxThreadCount = 8,
    maxVecGroup = 2,
    maxVecSubCore = 4,
    laneWidth = 64,
    subRegLaneWidth = 16,
    lsuPortBytes = 128
  )

  private val batch = 1
  private val qHeads = 1
  private val kvHeads = 1
  private val qLength = 192
  private val kvLength = 128
  private val headDim = 64
  private val causal = false
  private val qTileRows = 64
  private val kvTileCols = 64
  private val qTiles = (qLength + qTileRows - 1) / qTileRows
  private val kvTiles = (kvLength + kvTileCols - 1) / kvTileCols
  private val vectorBytes = params.laneWidth * 4
  private val u32Mask = (BigInt(1) << 32) - 1
  private val fullByteMask = (BigInt(1) << params.uramChannelBytes) - 1

  private case class UramResponse(id: BigInt, data: Vector[BigInt])

  private final class UramModel {
    private val words = mutable.Map.empty[Long, BigInt].withDefaultValue(BigInt(0))

    def writeWord(address: Long, value: BigInt): Unit =
      words(address) = value & u32Mask

    def readWord(address: Long): BigInt = words(address)

    def accept(address: Long, isWrite: Boolean, data: BigInt): BigInt = {
      if (isWrite) {
        for (lane <- 0 until params.uramChannelLaneWidth) {
          writeWord(address + lane * 4L, data >> (lane * 32))
        }
        BigInt(0)
      } else {
        (0 until params.uramChannelLaneWidth).foldLeft(BigInt(0)) { (packed, lane) =>
          packed | (readWord(address + lane * 4L) << (lane * 32))
        }
      }
    }
  }

  private def raw(op6: Int, body: BigInt = 0): BigInt =
    (BigInt(op6 & 0x3f) << 26) | body | 0x0b

  private def tcsrInst(addr: Int, read: Boolean, rd: Int = 1): BigInt =
    BigInt(3) << 23 |
      BigInt(addr) << 13 |
      BigInt(if (read) 1 else 0) << 12 |
      BigInt(rd & 0x1f) << 7 |
      0x0b

  private def vforkPayload(instructions: Int): BigInt = {
    val count = BigInt(instructions & 0xff)
    count | count << 8 | count << 16 | count << 24 | count << 32
  }

  private def clearInputs(dut: FlexVecTop): Unit = {
    dut.io.instReq.valid.poke(false.B)
    dut.io.instReq.bits.poke(0.U.asTypeOf(new TensorInst))
    dut.io.instResp.ready.poke(true.B)
    dut.io.sbComp.ready.poke(true.B)
    dut.io.uramIfs.foreach { uram =>
      uram.a.ready.poke(false.B)
      uram.d.valid.poke(false.B)
      uram.d.bits.id.poke(0.U)
      uram.d.bits.data.get.foreach(_.poke(0.U))
    }
  }

  private def waitFor(dut: FlexVecTop, clue: String, maxCycles: Int = 2000)(cond: => Boolean): Unit = {
    var cycles = 0
    while (!cond) {
      assert(cycles < maxCycles, s"timeout waiting for $clue")
      dut.clock.step()
      cycles += 1
    }
  }

  private def sendInst(dut: FlexVecTop, instWord: BigInt, rdData: BigInt = 0): Unit = {
    dut.io.instReq.valid.poke(true.B)
    dut.io.instReq.bits.instWord.poke(instWord.U)
    dut.io.instReq.bits.rs1Data.poke(0.U)
    dut.io.instReq.bits.rs2Data.poke(0.U)
    dut.io.instReq.bits.rdData.poke(rdData.U)
    waitFor(dut, "instReq.ready") {
      dut.io.instReq.ready.peek().litToBoolean
    }
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
  }

  private def writeTcsr(dut: FlexVecTop, address: Int, value: Long): Unit =
    sendInst(dut, tcsrInst(address, read = false), BigInt(value))

  private def readIqFree(dut: FlexVecTop): BigInt = {
    dut.io.instResp.ready.poke(false.B)
    sendInst(dut, tcsrInst(addr = 0, read = true, rd = 7))
    waitFor(dut, "TCSR0 read response") {
      dut.io.instResp.valid.peek().litToBoolean
    }
    dut.io.instResp.bits.rd.expect(7.U)
    val result = dut.io.instResp.bits.data.peek().litValue
    dut.io.instResp.ready.poke(true.B)
    dut.clock.step()
    result
  }

  private def waitForRetirement(dut: FlexVecTop): Unit = {
    var attempts = 0
    var free = BigInt(-1)
    while (free != params.maxInstCount) {
      assert(attempts < 100, s"blocks did not retire; iq_free=$free")
      dut.clock.step(10)
      free = readIqFree(dut)
      attempts += 1
    }
  }

  private def sourceBase(phase: Int, consumer: Int): Long =
    phase * 0xc000L + consumer * 0x4000L

  private def destinationBase(phase: Int, consumer: Int): Long =
    0x50000L + phase * 0xc000L + consumer * 0x4000L

  private def sourceValue(phase: Int, consumer: Int, row: Int, lane: Int): BigInt =
    BigInt(0x10000000L + phase * 0x01000000L + consumer * 0x00100000L + row * 0x100L + lane)

  private def configureRows(dut: FlexVecTop): Unit = {
    // DIM0/1/3/4/5 and all unused iterator fields reset to zero.
    writeTcsr(dut, address = 4, value = qTileRows - 1) // DIM2
    writeTcsr(dut, address = 37, value = 0) // V0 base
    writeTcsr(dut, address = 40, value = vectorBytes) // V0 DIM2 stride
  }

  private def enqueueConsumerBlocks(dut: FlexVecTop, phase: Int): Unit = {
    dut.io.uramIfs.foreach(_.a.ready.poke(false.B))
    for (consumer <- 0 until qTiles) {
      sendInst(dut, raw(0x10), sourceBase(phase, consumer))
      sendInst(dut, raw(0x11), destinationBase(phase, consumer))
      sendInst(dut, tcsrInst(addr = 0, read = false), vforkPayload(instructions = 2))
    }
  }

  private def runPhase(dut: FlexVecTop, memory: UramModel, phase: Int): Unit = {
    val expectedReads = mutable.Set.empty[Long]
    val expectedWrites = mutable.Set.empty[Long]
    for {
      consumer <- 0 until qTiles
      row <- 0 until qTileRows
      lane <- 0 until params.laneWidth
    } {
      val source = sourceBase(phase, consumer) + row * vectorBytes + lane * 4L
      memory.writeWord(source, sourceValue(phase, consumer, row, lane))
    }
    for {
      consumer <- 0 until qTiles
      row <- 0 until qTileRows
      beat <- 0 until params.lsuBeatCount
      channel <- 0 until params.uramChannelsPerGroup
    } {
      val beatOffset = beat * params.lsuPortBytes + channel * params.uramChannelBytes
      expectedReads += sourceBase(phase, consumer) + row * vectorBytes + beatOffset
      expectedWrites += destinationBase(phase, consumer) + row * vectorBytes + beatOffset
    }

    enqueueConsumerBlocks(dut, phase)

    val responses = Array.fill(params.maxVecGroup)(mutable.Queue.empty[UramResponse])
    val observedReads = mutable.Set.empty[Long]
    val observedWrites = mutable.Set.empty[Long]
    val expectedRequests = expectedReads.size + expectedWrites.size
    var acceptedRequests = 0
    var cycles = 0
    dut.io.uramIfs.foreach(_.a.ready.poke(true.B))

    while (acceptedRequests < expectedRequests || responses.exists(_.nonEmpty)) {
      assert(cycles < 100000,
        s"phase $phase timed out after $acceptedRequests/$expectedRequests URAM requests")

      for (group <- 0 until params.maxVecGroup) {
        val uram = dut.io.uramIfs(group)
        uram.d.valid.poke(responses(group).nonEmpty.B)
        if (responses(group).nonEmpty) {
          val response = responses(group).front
          uram.d.bits.id.poke(response.id.U)
          uram.d.bits.data.get.zip(response.data).foreach { case (port, data) =>
            port.poke(data.U)
          }
        }
      }

      val responseFires = Array.tabulate(params.maxVecGroup) { group =>
        responses(group).nonEmpty && dut.io.uramIfs(group).d.ready.peek().litToBoolean
      }
      val accepted = (0 until params.maxVecGroup).flatMap { group =>
        val uram = dut.io.uramIfs(group)
        if (uram.a.valid.peek().litToBoolean) {
          val responseData = uram.a.bits.port.map { port =>
            port.valid.expect(true.B)
            port.bits.byteEnable.expect(fullByteMask.U)
            val address = port.bits.address.peek().litValue.toLong
            val isWrite = port.bits.writeEnable.get.peek().litToBoolean
            val data = port.bits.data.get.peek().litValue
            val addresses = if (isWrite) observedWrites else observedReads
            assert(addresses.add(address),
              f"phase $phase saw duplicate ${if (isWrite) "write" else "read"} address 0x$address%x")
            memory.accept(address, isWrite, data)
          }.toVector
          Some(group -> UramResponse(
            uram.a.bits.id.peek().litValue,
            responseData))
        } else None
      }

      dut.clock.step()

      for (group <- 0 until params.maxVecGroup) {
        if (responseFires(group)) responses(group).dequeue()
      }
      accepted.foreach { case (group, response) => responses(group).enqueue(response) }
      acceptedRequests += accepted.size * params.uramChannelsPerGroup
      assert(acceptedRequests <= expectedRequests,
        s"phase $phase issued more than $expectedRequests requests")
      cycles += 1
    }

    dut.io.uramIfs.foreach(_.d.valid.poke(false.B))
    assert(observedReads == expectedReads,
      s"phase $phase read-address mismatch: missing=${expectedReads -- observedReads}, extra=${observedReads -- expectedReads}")
    assert(observedWrites == expectedWrites,
      s"phase $phase write-address mismatch: missing=${expectedWrites -- observedWrites}, extra=${observedWrites -- expectedWrites}")

    for {
      consumer <- 0 until qTiles
      row <- 0 until qTileRows
      lane <- 0 until params.laneWidth
    } {
      val actual = memory.readWord(destinationBase(phase, consumer) + row * vectorBytes + lane * 4L)
      val expected = sourceValue(phase, consumer, row, lane)
      assert(actual == expected,
        s"phase $phase consumer $consumer row $row lane $lane: got 0x${actual.toString(16)}, expected 0x${expected.toString(16)}")
    }

    waitForRetirement(dut)
  }

  it should "execute the B1-Hq1-Hkv1-Nq192-Nk128-D64 noncausal block shape" in {
    assert(batch == 1 && qHeads == 1 && kvHeads == 1 && !causal)
    assert(qLength == 192 && kvLength == 128 && headDim == params.laneWidth)
    assert(qTiles == 3)
    assert(kvTiles == 2)
    val phases = (0 until kvTiles).flatMap(tile => Seq(s"kv$tile-online", s"kv$tile-update-o")) :+
      "normalize-o"
    assert(phases.size == 5)

    simulate(new FlexVecTop(params)) { dut =>
      clearInputs(dut)
      configureRows(dut)
      val memory = new UramModel
      phases.indices.foreach(phase => runPhase(dut, memory, phase))
    }
  }
}
