package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.TensorInst

class FlexVecTopSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "FlexVecTop"

  private val params = VecParams(
    maxInstCount = 16,
    maxInflightBlock = 4,
    maxThreadCount = 4,
    maxVecGroup = 2,
    maxVecSubCore = 4,
    laneWidth = 64,
    subRegLaneWidth = 16,
    lsuPortBytes = 128
  )
  private lazy val compiled = compileCached(
    cacheKey = "flexvec-full-top",
    module = new FlexVecTop(params)
  )
  private val channelBytes = 32
  private val channelLanes = channelBytes / 4

  private def raw(op6: Int, body: BigInt = 0): BigInt =
    (BigInt(op6 & 0x3f) << 26) | body

  private def tcsrInst(addr: Int, read: Boolean, rd: Int = 1): BigInt =
    BigInt(3) << 23 |
      BigInt(addr) << 13 |
      BigInt(if (read) 1 else 0) << 12 |
      BigInt(rd & 0x1f) << 7 |
      0x0b

  private def vforkPayload(epi0End: Int): BigInt =
    BigInt(epi0End & 0xff) << 32

  private def laneData(base: Int): Vector[BigInt] =
    Vector.tabulate(params.laneWidth)(lane => BigInt(base + lane))

  private def packLanes(lanes: Seq[BigInt]): BigInt =
    lanes.zipWithIndex.foldLeft(BigInt(0)) { case (value, (lane, idx)) =>
      value | ((lane & ((BigInt(1) << 32) - 1)) << (idx * 32))
    }

  private def clearInputs(dut: FlexVecTop): Unit = {
    dut.io.instReq.valid.poke(false.B)
    dut.io.instReq.bits.poke(0.U.asTypeOf(new TensorInst))
    dut.io.instResp.ready.poke(true.B)
    dut.io.sbComp.ready.poke(true.B)
    dut.io.uramIfs.foreach { uram =>
      uram.a.ready.poke(true.B)
      uram.d.valid.poke(false.B)
      uram.d.bits.id.poke(0.U)
      uram.d.bits.data.get.foreach(_.poke(0.U))
    }
  }

  private def waitFor(dut: FlexVecTop, clue: String, maxCycles: Int = 1000)(cond: => Boolean): Unit = {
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

  private def issueLoadResponses(
    dut: FlexVecTop,
    group: Int,
    baseAddr: Int,
    data: Vector[BigInt],
    channelStride: Int = channelBytes
  ): Unit = {
    val uram = dut.io.uramIfs(group)
    val ids = collection.mutable.ArrayBuffer.empty[BigInt]
    for (beat <- 0 until params.lsuBeatCount) {
      waitFor(dut, s"group $group load beat $beat request") {
        uram.a.valid.peek().litToBoolean
      }
      val id = uram.a.bits.id.peek().litValue
      uram.a.bits.port.zipWithIndex.foreach { case (port, channel) =>
        port.valid.expect(true.B)
        port.bits.writeEnable.get.expect(false.B)
        port.bits.address.expect(
          (baseAddr + (beat * params.uramChannelsPerGroup + channel) * channelStride).U)
        port.bits.byteEnable.expect(((BigInt(1) << channelBytes) - 1).U)
      }
      ids += id
      dut.clock.step()
    }

    for (beat <- 0 until params.lsuBeatCount) {
      uram.d.valid.poke(true.B)
      uram.d.bits.id.poke(ids(beat).U)
      uram.d.bits.data.get.zipWithIndex.foreach { case (channelData, channel) =>
        val laneStart = beat * params.lsuBeatLaneWidth + channel * channelLanes
        channelData.poke(packLanes(data.slice(laneStart, laneStart + channelLanes)).U)
      }
      dut.clock.step()
    }
    uram.d.valid.poke(false.B)
  }

  private def expectStoreRequests(dut: FlexVecTop, group: Int, expected: Vector[BigInt], baseAddr: Int): Vector[BigInt] = {
    val uram = dut.io.uramIfs(group)
    val ids = collection.mutable.ArrayBuffer.empty[BigInt]
    for (beat <- 0 until params.lsuBeatCount) {
      waitFor(dut, s"group $group store beat $beat request") {
        uram.a.valid.peek().litToBoolean
      }
      val id = uram.a.bits.id.peek().litValue
      uram.a.bits.port.zipWithIndex.foreach { case (port, channel) =>
        val laneStart = beat * params.lsuBeatLaneWidth + channel * channelLanes
        port.valid.expect(true.B)
        port.bits.writeEnable.get.expect(true.B)
        port.bits.address.expect(
          (baseAddr + beat * params.lsuPortBytes + channel * channelBytes).U)
        port.bits.byteEnable.expect(((BigInt(1) << channelBytes) - 1).U)
        port.bits.data.get.expect(
          packLanes(expected.slice(laneStart, laneStart + channelLanes)).U)
      }
      ids += id
      dut.clock.step()
    }
    ids.toVector
  }

  private def completeStore(dut: FlexVecTop, group: Int, ids: Vector[BigInt]): Unit = {
    val uram = dut.io.uramIfs(group)
    ids.foreach { id =>
      uram.d.valid.poke(true.B)
      uram.d.bits.id.poke(id.U)
      uram.d.bits.data.get.foreach(_.poke(0.U))
      dut.clock.step()
    }
    uram.d.valid.poke(false.B)
  }

  private def runLoadStoreBlock(dut: FlexVecTop, expectedGroup: Int, loadBase: Int, storeBase: Int, data: Vector[BigInt]): Unit = {
    sendInst(dut, raw(0x10), loadBase)
    sendInst(dut, raw(0x11), storeBase)
    val uram = dut.io.uramIfs(expectedGroup)
    uram.a.ready.poke(false.B)
    sendInst(dut, tcsrInst(addr = 0, read = false), vforkPayload(epi0End = 2))

    waitFor(dut, s"group $expectedGroup atomically blocked load request") {
      uram.a.valid.peek().litToBoolean
    }
    uram.a.bits.port.foreach(_.valid.expect(true.B))
    uram.a.ready.poke(true.B)

    issueLoadResponses(dut, expectedGroup, loadBase, data)
    completeStore(dut, expectedGroup, expectStoreRequests(dut, expectedGroup, data, storeBase))
  }

  it should "cover cross-group dispatch and programmable URAM stride through the full top" in {
    compiled.run("cross-group-uram-stride") { dut =>
      clearInputs(dut)
      def scenario(name: String)(body: => Unit): Unit = {
        dut.reset.poke(true.B)
        dut.clock.step(2)
        dut.reset.poke(false.B)
        clearInputs(dut)
        dut.clock.step(2)
        withClue(s"$name: ")(body)
      }

      scenario("vfork dispatch across groups") {
      dut.io.uramIfs.foreach { uram =>
        assert(uram.params.portBytes == 32)
        assert(uram.params.portCount == params.uramChannelsPerGroup)
      }
      assert(dut.io.uramIfs.length == params.maxVecGroup)

      runLoadStoreBlock(dut, expectedGroup = 0, loadBase = 0x1000, storeBase = 0x2000, data = laneData(0x500))
      runLoadStoreBlock(dut, expectedGroup = 1, loadBase = 0x3000, storeBase = 0x4000, data = laneData(0x900))

      dut.clock.step(20)
      sendInst(dut, tcsrInst(addr = 0, read = true, rd = 5))
      waitFor(dut, "TCSR0 read response") {
        dut.io.instResp.valid.peek().litToBoolean
      }
      dut.io.instResp.bits.rd.expect(5.U)
      dut.io.instResp.bits.data.expect(params.maxInstCount.U)
      }

      scenario("selected programmable URAM stride") {
      val baseAddr = 0x1000
      val rowStride = 512
      val sel = 2

      sendInst(dut, tcsrInst(addr = 65 + sel, read = false), rowStride)
      sendInst(dut, raw(0x10, BigInt(sel) << 15), baseAddr)
      sendInst(dut, tcsrInst(addr = 0, read = false), vforkPayload(epi0End = 1))

      issueLoadResponses(
        dut,
        group = 0,
        baseAddr = baseAddr,
        data = laneData(0x700),
        channelStride = rowStride
      )

      dut.clock.step(20)
      sendInst(dut, tcsrInst(addr = 0, read = true, rd = 6))
      waitFor(dut, "strided load retirement") {
        dut.io.instResp.valid.peek().litToBoolean
      }
      dut.io.instResp.bits.rd.expect(6.U)
      dut.io.instResp.bits.data.expect(params.maxInstCount.U)
      }
    }
  }
}
