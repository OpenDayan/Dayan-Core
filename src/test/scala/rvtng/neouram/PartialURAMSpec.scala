package rvtng.neouram

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

private object PartialURAMSpecFixture {
  val channelParams: Vector[URAMChannelParms] = Vector(
    URAMChannelParms(portCount = 8, portBytes = 32, writeable = false),
    URAMChannelParms(portCount = 8, portBytes = 32, writeable = false),
    URAMChannelParms(portCount = 1, portBytes = 32, readable = false),
    URAMChannelParms(portCount = 1, portBytes = 32, writeable = false),
    URAMChannelParms(portCount = 2, portBytes = 32, writeable = false),
    URAMChannelParms(portCount = 2, portBytes = 32, readable = false),
    URAMChannelParms(portCount = 1, portBytes = 32, writeable = false),
    URAMChannelParms(portCount = 1, portBytes = 32, writeable = false),
    URAMChannelParms(portCount = 2, portBytes = 32, readable = false),
    URAMChannelParms(portCount = 1, portBytes = 64)
  )

  val cStoreIdx = 2
  val cLoadIdx = 3
  val dmaLoadIdx = 4
  val dmaStoreIdx = 5
  val directIdx = 9

  def fullMask(bytes: Int): BigInt = (BigInt(1) << bytes) - 1

  def bytesToWord(bytes: Seq[Int]): BigInt =
    BigInt(bytes.reverse.map(byte => f"${byte & 0xff}%02x").mkString, 16)

  def mergeBytes(base: Seq[Int], update: Seq[Int], byteEnable: BigInt): Seq[Int] =
    base.indices.map(idx => if (byteEnable.testBit(idx)) update(idx) else base(idx))
}

class PartialURAMSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  import PartialURAMSpecFixture._

  private case class WritePort(address: BigInt, byteEnable: BigInt, data: BigInt)
  private case class ReadPort(address: BigInt, byteEnable: BigInt)

  behavior of "PartialURAMHarness"

  private def ifc(dut: PartialURAMHarness, index: Int): URAMIf = dut.io.ifs(index)

  private def clearRequest(ifc: URAMIf, params: URAMChannelParms): Unit = {
    ifc.a.valid.poke(false.B)
    ifc.a.bits.id.poke(0.U)
    for (port <- 0 until params.portCount) {
      ifc.a.bits.port(port).valid.poke(false.B)
      ifc.a.bits.port(port).bits.address.poke(0.U)
      ifc.a.bits.port(port).bits.byteEnable.poke(0.U)
      if (params.readable && params.writeable) {
        ifc.a.bits.port(port).bits.writeEnable.get.poke(false.B)
      }
      if (params.writeable) {
        ifc.a.bits.port(port).bits.data.get.poke(0.U)
      }
    }
  }

  private def initializeInterface(ifc: URAMIf, params: URAMChannelParms): Unit = {
    clearRequest(ifc, params)
    ifc.d.ready.poke(true.B)
  }

  private def initializeDut(dut: PartialURAMHarness): Unit = {
    channelParams.indices.foreach { index =>
      initializeInterface(ifc(dut, index), channelParams(index))
    }
    dut.reset.poke(true.B)
    dut.clock.step(5)
    dut.reset.poke(false.B)
    dut.clock.step(4)
  }

  private def stepUntil(dut: PartialURAMHarness, clue: String, limit: Int = 100)(cond: => Boolean): Unit = {
    var cycles = 0
    while (!cond) {
      assert(cycles < limit, clue)
      dut.clock.step()
      cycles += 1
    }
  }

  private def issueWrite(
    dut: PartialURAMHarness,
    channelIndex: Int,
    id: Int,
    ports: Seq[WritePort],
    clue: String
  ): Unit = {
    val interface = ifc(dut, channelIndex)
    val params = channelParams(channelIndex)
    require(params.writeable)
    require(ports.length <= params.portCount)

    clearRequest(interface, params)
    interface.a.valid.poke(true.B)
    interface.a.bits.id.poke(id.U)
    ports.zipWithIndex.foreach { case (port, portIndex) =>
      interface.a.bits.port(portIndex).valid.poke(true.B)
      interface.a.bits.port(portIndex).bits.address.poke(port.address.U)
      interface.a.bits.port(portIndex).bits.byteEnable.poke(port.byteEnable.U)
      if (params.readable && params.writeable) {
        interface.a.bits.port(portIndex).bits.writeEnable.get.poke(true.B)
      }
      interface.a.bits.port(portIndex).bits.data.get.poke(port.data.U)
    }

    stepUntil(dut, s"$clue request was not accepted") {
      interface.a.ready.peek().litToBoolean
    }
    dut.clock.step()
    clearRequest(interface, params)
  }

  private def issueRead(
    dut: PartialURAMHarness,
    channelIndex: Int,
    id: Int,
    ports: Seq[ReadPort],
    clue: String
  ): Unit = {
    val interface = ifc(dut, channelIndex)
    val params = channelParams(channelIndex)
    require(params.readable)
    require(ports.length <= params.portCount)

    clearRequest(interface, params)
    interface.a.valid.poke(true.B)
    interface.a.bits.id.poke(id.U)
    ports.zipWithIndex.foreach { case (port, portIndex) =>
      interface.a.bits.port(portIndex).valid.poke(true.B)
      interface.a.bits.port(portIndex).bits.address.poke(port.address.U)
      interface.a.bits.port(portIndex).bits.byteEnable.poke(port.byteEnable.U)
      if (params.readable && params.writeable) {
        interface.a.bits.port(portIndex).bits.writeEnable.get.poke(false.B)
        interface.a.bits.port(portIndex).bits.data.get.poke(0.U)
      }
    }

    stepUntil(dut, s"$clue request was not accepted") {
      interface.a.ready.peek().litToBoolean
    }
    dut.clock.step()
    clearRequest(interface, params)
  }

  private def awaitWriteResponse(
    dut: PartialURAMHarness,
    channelIndex: Int,
    expectedId: Int,
    clue: String
  ): Unit = {
    val interface = ifc(dut, channelIndex)
    stepUntil(dut, s"$clue response did not arrive") {
      interface.d.valid.peek().litToBoolean
    }
    interface.d.bits.id.expect(expectedId.U)
    dut.clock.step()
  }

  private def expectReadResponse(
    dut: PartialURAMHarness,
    channelIndex: Int,
    expectedId: Int,
    expectedWords: Seq[BigInt],
    clue: String
  ): Unit = {
    val interface = ifc(dut, channelIndex)
    stepUntil(dut, s"$clue response did not arrive") {
      interface.d.valid.peek().litToBoolean
    }
    interface.d.bits.id.expect(expectedId.U)
    expectedWords.zipWithIndex.foreach { case (word, index) =>
      interface.d.bits.data.get(index).expect(word.U)
    }
    dut.clock.step()
  }

  it should "match the directed loopback behaviors from the C++ harness" in {
    simulate(new PartialURAMHarness) { dut =>
      initializeDut(dut)

      val cAddr = 0x0000
      val dmaAddr0 = 0x0040
      val dmaAddr1 = 0x0060
      val directAddr = 0x0080

      val cBaseBytes = Seq.tabulate(32)(idx => (0x10 + idx) & 0xff)
      val cPatchBytes = Seq.tabulate(32)(idx => (0xa0 + idx) & 0xff)
      val cPatchMask = Seq(0, 3, 4, 9, 14, 18, 27, 31)
        .foldLeft(BigInt(0))((mask, idx) => mask.setBit(idx))
      val cExpectedBytes = mergeBytes(cBaseBytes, cPatchBytes, cPatchMask)

      val dmaData0 = bytesToWord(Seq.tabulate(32)(idx => (0x30 + idx) & 0xff))
      val dmaData1 = bytesToWord(Seq.tabulate(32)(idx => (0x60 + idx) & 0xff))
      val directData = bytesToWord(Seq.tabulate(64)(idx => (0xc0 + idx) & 0xff))

      issueWrite(
        dut,
        cStoreIdx,
        id = 1,
        ports = Seq(WritePort(cAddr, fullMask(32), bytesToWord(cBaseBytes))),
        clue = "c-store base write"
      )
      awaitWriteResponse(dut, cStoreIdx, expectedId = 1, clue = "c-store base write")

      issueRead(
        dut,
        cLoadIdx,
        id = 2,
        ports = Seq(ReadPort(cAddr, fullMask(32))),
        clue = "c-load base read"
      )
      expectReadResponse(
        dut,
        cLoadIdx,
        expectedId = 2,
        expectedWords = Seq(bytesToWord(cBaseBytes)),
        clue = "c-load base read"
      )

      issueWrite(
        dut,
        cStoreIdx,
        id = 3,
        ports = Seq(WritePort(cAddr, cPatchMask, bytesToWord(cPatchBytes))),
        clue = "c-store partial write"
      )
      awaitWriteResponse(dut, cStoreIdx, expectedId = 3, clue = "c-store partial write")

      issueRead(
        dut,
        cLoadIdx,
        id = 4,
        ports = Seq(ReadPort(cAddr, fullMask(32))),
        clue = "c-load partial readback"
      )
      expectReadResponse(
        dut,
        cLoadIdx,
        expectedId = 4,
        expectedWords = Seq(bytesToWord(cExpectedBytes)),
        clue = "c-load partial readback"
      )

      issueWrite(
        dut,
        dmaStoreIdx,
        id = 5,
        ports = Seq(
          WritePort(dmaAddr0, fullMask(32), dmaData0),
          WritePort(dmaAddr1, fullMask(32), dmaData1)
        ),
        clue = "dma-store preload"
      )
      awaitWriteResponse(dut, dmaStoreIdx, expectedId = 5, clue = "dma-store preload")

      ifc(dut, dmaLoadIdx).d.ready.poke(false.B)
      issueRead(
        dut,
        dmaLoadIdx,
        id = 6,
        ports = Seq(
          ReadPort(dmaAddr0, fullMask(32)),
          ReadPort(dmaAddr1, fullMask(32))
        ),
        clue = "dma-load backpressure read"
      )

      stepUntil(dut, "dma-load backpressure response did not arrive") {
        ifc(dut, dmaLoadIdx).d.valid.peek().litToBoolean
      }

      for (_ <- 0 until 3) {
        ifc(dut, dmaLoadIdx).d.valid.expect(true.B)
        ifc(dut, dmaLoadIdx).d.bits.id.expect(6.U)
        ifc(dut, dmaLoadIdx).d.bits.data.get(0).expect(dmaData0.U)
        ifc(dut, dmaLoadIdx).d.bits.data.get(1).expect(dmaData1.U)
        dut.clock.step()
      }

      ifc(dut, dmaLoadIdx).d.ready.poke(true.B)
      ifc(dut, dmaLoadIdx).d.valid.expect(true.B)
      ifc(dut, dmaLoadIdx).d.bits.id.expect(6.U)
      ifc(dut, dmaLoadIdx).d.bits.data.get(0).expect(dmaData0.U)
      ifc(dut, dmaLoadIdx).d.bits.data.get(1).expect(dmaData1.U)
      dut.clock.step()

      ifc(dut, dmaLoadIdx).d.valid.expect(false.B)

      issueWrite(
        dut,
        directIdx,
        id = 7,
        ports = Seq(WritePort(directAddr, fullMask(64), directData)),
        clue = "direct64 write"
      )
      awaitWriteResponse(dut, directIdx, expectedId = 7, clue = "direct64 write")

      issueRead(
        dut,
        directIdx,
        id = 8,
        ports = Seq(ReadPort(directAddr, fullMask(64))),
        clue = "direct64 read"
      )
      expectReadResponse(
        dut,
        directIdx,
        expectedId = 8,
        expectedWords = Seq(directData),
        clue = "direct64 read"
      )

      val lastWordAddr = 1536 * 1024 - 32
      val lastWordData = bytesToWord(Seq.tabulate(32)(idx => (0xe0 + idx) & 0xff))
      issueWrite(
        dut,
        cStoreIdx,
        id = 9,
        ports = Seq(WritePort(lastWordAddr, fullMask(32), lastWordData)),
        clue = "last URAM word write"
      )
      awaitWriteResponse(dut, cStoreIdx, expectedId = 9, clue = "last URAM word write")
      issueRead(
        dut,
        cLoadIdx,
        id = 10,
        ports = Seq(ReadPort(lastWordAddr, fullMask(32))),
        clue = "last URAM word read"
      )
      expectReadResponse(
        dut,
        cLoadIdx,
        expectedId = 10,
        expectedWords = Seq(lastWordData),
        clue = "last URAM word read"
      )
    }
  }
}
