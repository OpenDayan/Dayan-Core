package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable

class VecSubRegieterFileSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "SubRegisterFile"

  private val params = VecParams(
    maxThreadCount = 8,
    subRegLaneWidth = 16,
    vecRegCount = 32,
    subRegBankCount = 4,
    aluGroupCount = 2
  )

  private val laneCount = params.subRegLaneWidth
  private val registerCount = params.maxThreadCount * params.vecRegCount
  private val zeroData = Vector.fill(laneCount)(BigInt(0))

  private case class ReadCase(
    vrs1Addr: Int,
    vrs1Valid: Boolean,
    vrs2Addr: Int,
    vrs2Valid: Boolean
  )

  private def dataPattern(tag: Int): Vector[BigInt] =
    Vector.tabulate(laneCount) { lane =>
      (BigInt(tag & 0xffff) << 16) | BigInt(lane)
    }

  private def pokeData(target: Vec[UInt], data: Vector[BigInt]): Unit = {
    require(data.length == laneCount)
    data.zipWithIndex.foreach { case (value, lane) =>
      target(lane).poke((value & BigInt("ffffffff", 16)).U)
    }
  }

  private def clearRead(dut: SubRegisterFile): Unit = {
    dut.readReq.valid.poke(false.B)
    dut.readReq.bits.vrs1Addr.poke(0.U)
    dut.readReq.bits.vrs1Valid.poke(false.B)
    dut.readReq.bits.vrs2Addr.poke(0.U)
    dut.readReq.bits.vrs2Valid.poke(false.B)
  }

  private def driveRead(dut: SubRegisterFile, request: ReadCase): Unit = {
    dut.readReq.valid.poke(true.B)
    dut.readReq.bits.vrs1Addr.poke(request.vrs1Addr.U)
    dut.readReq.bits.vrs1Valid.poke(request.vrs1Valid.B)
    dut.readReq.bits.vrs2Addr.poke(request.vrs2Addr.U)
    dut.readReq.bits.vrs2Valid.poke(request.vrs2Valid.B)
  }

  private def clearNbWrites(dut: SubRegisterFile): Unit = {
    for (port <- 0 until params.aluGroupCount) {
      dut.nbWriteReq(port).valid.poke(false.B)
      dut.nbWriteReq(port).bits.addr.poke(0.U)
      pokeData(dut.nbWriteReq(port).bits.data, zeroData)
    }
  }

  private def driveNbWrite(
    dut: SubRegisterFile,
    port: Int,
    addr: Int,
    data: Vector[BigInt]
  ): Unit = {
    dut.nbWriteReq(port).valid.poke(true.B)
    dut.nbWriteReq(port).bits.addr.poke(addr.U)
    pokeData(dut.nbWriteReq(port).bits.data, data)
  }

  private def clearBlockWrite(dut: SubRegisterFile): Unit = {
    dut.blockWriteReq.valid.poke(false.B)
    dut.blockWriteReq.bits.addr.poke(0.U)
    pokeData(dut.blockWriteReq.bits.data, zeroData)
  }

  private def driveBlockWrite(
    dut: SubRegisterFile,
    addr: Int,
    data: Vector[BigInt]
  ): Unit = {
    dut.blockWriteReq.valid.poke(true.B)
    dut.blockWriteReq.bits.addr.poke(addr.U)
    pokeData(dut.blockWriteReq.bits.data, data)
  }

  private def expectData(
    actual: Vec[UInt],
    expected: Vector[BigInt],
    source: String
  ): Unit = {
    expected.zipWithIndex.foreach { case (value, lane) =>
      val got = actual(lane).peek().litValue
      assert(
        got == value,
        s"$source lane $lane: got 0x${got.toString(16)}, expected 0x${value.toString(16)}"
      )
    }
  }

  private def expectedRead(
    model: Array[Vector[BigInt]],
    request: ReadCase
  ): (Vector[BigInt], Vector[BigInt]) = {
    val vrs1 = if (request.vrs1Valid) model(request.vrs1Addr) else zeroData
    val vrs2 = if (request.vrs2Valid) model(request.vrs2Addr) else zeroData
    vrs1 -> vrs2
  }

  private def runReadStream(
    dut: SubRegisterFile,
    model: Array[Vector[BigInt]],
    requests: Seq[ReadCase],
    perCycle: Int => Unit = _ => ()
  ): Unit = {
    val expected = mutable.Queue.from(requests.map(expectedRead(model, _)))
    var received = 0
    var outputStarted = false

    def checkOutput(): Unit = {
      val valid = dut.readResp.valid.peek().litToBoolean
      if (outputStarted && received < requests.length) {
        assert(valid, s"read pipeline bubble before response $received")
      }
      if (valid) {
        outputStarted = true
        assert(expected.nonEmpty, "received an unexpected read response")
        val (vrs1Expected, vrs2Expected) = expected.dequeue()
        expectData(dut.readResp.bits.vrs1Data, vrs1Expected, s"response $received vrs1")
        expectData(dut.readResp.bits.vrs2Data, vrs2Expected, s"response $received vrs2")
        received += 1
      }
    }

    requests.zipWithIndex.foreach { case (request, cycle) =>
      driveRead(dut, request)
      perCycle(cycle)
      checkOutput()
      dut.clock.step()
    }

    clearRead(dut)
    clearNbWrites(dut)
    var drainCycles = 0
    while (received < requests.length) {
      checkOutput()
      dut.clock.step()
      drainCycles += 1
      assert(drainCycles < 20, "timed out waiting for read responses")
    }
    checkOutput()
  }

  private def writeWithBlockPort(
    dut: SubRegisterFile,
    model: Array[Vector[BigInt]],
    addr: Int,
    data: Vector[BigInt]
  ): Unit = {
    driveBlockWrite(dut, addr, data)
    var waitCycles = 0
    while (!dut.blockWriteReq.ready.peek().litToBoolean) {
      dut.clock.step()
      waitCycles += 1
      assert(waitCycles < 20, s"block write to address $addr was never accepted")
    }
    dut.clock.step()
    model(addr) = data
    clearBlockWrite(dut)
  }

  it should "return a read response at the shared FlexVec RF latency" in {
    simulate(new SubRegisterFile(params)) { dut =>
      clearRead(dut)
      clearNbWrites(dut)
      clearBlockWrite(dut)

      driveRead(dut, ReadCase(0, vrs1Valid = false, 0, vrs2Valid = false))
      for (_ <- 1 until FlexVecTiming.subCoreRfReadLatency) {
        dut.clock.step()
        dut.readResp.valid.expect(false.B)
      }
      dut.clock.step()
      dut.readResp.valid.expect(true.B)
    }
  }

  it should "reuse one RF read for identical source addresses" in {
    simulate(new SubRegisterFile(params)) { dut =>
      val model = Array.fill(registerCount)(zeroData)
      clearRead(dut)
      clearNbWrites(dut)
      clearBlockWrite(dut)
      dut.clock.step(5)

      val sourceAddresses = Seq(0, 4, 8, 12)
      sourceAddresses.foreach { addr =>
        writeWithBlockPort(dut, model, addr, dataPattern(0x180 + addr))
      }
      runReadStream(
        dut,
        model,
        sourceAddresses.map(addr =>
          ReadCase(addr, vrs1Valid = true, addr, vrs2Valid = true))
      )
    }
  }

  it should "support conflict-free fully pipelined reads and both write interfaces" in {
    simulate(new SubRegisterFile(params)) { dut =>
      val model = Array.fill(registerCount)(zeroData)

      clearRead(dut)
      clearNbWrites(dut)
      clearBlockWrite(dut)
      dut.clock.step(5)

      // Initialize source registers through the blockable LSU/load writeback port.
      val sourceAddresses = Seq(0, 1, 4, 5, 8, 9, 12, 13, 32, 33, 36, 37)
      sourceAddresses.foreach { addr =>
        writeWithBlockPort(dut, model, addr, dataPattern(0x100 + addr))
      }

      // Every cycle reads bank 0 as vrs1 and bank 1 as vrs2. At the same time,
      // the two non-blocking ports write banks 2 and 3, so all accesses are legal.
      val readRequests = Seq(
        ReadCase(0,  vrs1Valid = true, 1,  vrs2Valid = true),
        ReadCase(4,  vrs1Valid = true, 5,  vrs2Valid = true),
        ReadCase(8,  vrs1Valid = true, 9,  vrs2Valid = false),
        ReadCase(12, vrs1Valid = false, 13, vrs2Valid = true),
        ReadCase(32, vrs1Valid = true, 33, vrs2Valid = true),
        ReadCase(36, vrs1Valid = true, 37, vrs2Valid = true)
      )
      val nbWriteAddresses = Seq(2 -> 3, 6 -> 7, 10 -> 11, 14 -> 15, 34 -> 35, 38 -> 39)

      runReadStream(
        dut,
        model,
        readRequests,
        cycle => {
          val (addr0, addr1) = nbWriteAddresses(cycle)
          val data0 = dataPattern(0x200 + addr0)
          val data1 = dataPattern(0x200 + addr1)
          driveNbWrite(dut, port = 0, addr0, data0)
          driveNbWrite(dut, port = 1, addr1, data1)
          model(addr0) = data0
          model(addr1) = data1
        }
      )

      // Read back every value written by the two non-blocking ports.
      val nbReadback = nbWriteAddresses.map { case (bank2Addr, bank3Addr) =>
        ReadCase(bank2Addr, vrs1Valid = true, bank3Addr, vrs2Valid = true)
      }
      runReadStream(dut, model, nbReadback)

      // A blockable write targeting the same bank as a non-blocking write must wait.
      val conflictAddr = 18 // bank 2
      val nbConflictData = dataPattern(0x300)
      val blockConflictData = dataPattern(0x301)
      driveNbWrite(dut, port = 0, conflictAddr, nbConflictData)
      driveBlockWrite(dut, conflictAddr, blockConflictData)
      dut.blockWriteReq.ready.expect(false.B)
      dut.clock.step()
      model(conflictAddr) = nbConflictData

      // The producer keeps valid and bits stable. Once the fixed access leaves,
      // the blockable request is accepted and overwrites the earlier value.
      clearNbWrites(dut)
      dut.blockWriteReq.ready.expect(true.B)
      dut.clock.step()
      model(conflictAddr) = blockConflictData
      clearBlockWrite(dut)

      runReadStream(
        dut,
        model,
        Seq(ReadCase(conflictAddr, vrs1Valid = true, 0, vrs2Valid = false))
      )
    }
  }
}
