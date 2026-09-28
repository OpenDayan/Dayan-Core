/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: Mat memory issue request pipelines, access ranges, payload ordering, masks, backpressure, and write-channel ordering.
 * Notes: This file owns memory-interface contracts, not producer-specific address sequencing.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util._
import rvtng.neouram.{PartialURAM, URAMIf, URAMParms}
import rvtng.utils.RVTIntPlacer
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MatCWordUramHarness(params: MatTaskParams) extends Module {
  private val result = MatResultParams(params.cM, params.cN, 1, params.channelWidth, 1,
    params.resultRowsPerBlock)
  private val store = Module(new MatCWriteTaskIssue(params, result))
  private val read = Module(new MatCReadTaskIssue(params, result))
  private val uram = PartialURAM(Seq(store.io.uramIf, read.io.uramIf))

  val io = IO(new Bundle {
    val writeReq = Flipped(Decoupled(new MatCWriteReq(params)))
    val writeResp = Output(new MatCWriteResp)
    val readReq = Flipped(Decoupled(new MatCReadReq(params, result)))
    val readResp = Decoupled(new MatCReadResp(result))
  })

  store.io.busWReq <> io.writeReq
  io.writeResp := store.io.busWResp
  read.io.busRReq <> io.readReq
  io.readResp <> read.io.busRResp
}

class MatMemIssueSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim with Matchers {
  private val loadParams = MatTaskParams(
    addrWidth = 20,
    tcsr = MatTcsrParams(),
    channelWidth = 8,
    uramParms = URAMParms(uramWord = 8)
  )

  private val storeParams = MatTaskParams(
    addrWidth = 20,
    tcsr = MatTcsrParams(),
    channelWidth = 8,
    cN = 2,
    resultRowsPerBlock = 2,
    uramParms = URAMParms(uramWord = 8)
  )

  private val scaleParams = MatTaskParams(
    addrWidth = 20,
    tcsr = MatTcsrParams(),
    channelWidth = 32,
    uramParms = URAMParms(uramWord = 32)
  )

  private val loadOperand = MatOperandParams(lanes = 8, slotCount = 4, portCount = 4, portBytes = 8)
  private val storeResult = MatResultParams(storeParams.cM, storeParams.cN, 4, storeParams.channelWidth, 8,
    storeParams.resultRowsPerBlock)
  private val fullZeroPadMask = (BigInt(1) << loadParams.cM) - 1

  private def pokeDefaultReadMeta(req: MatTileReadReq): Unit = {
    req.info.dataType.poke(NeoMatDataType.bf16)
    req.info.wideK.poke(false.B)
    req.info.zeroPad.hiValid.poke(true.B)
    req.info.zeroPad.wiValidMask.poke(fullZeroPadMask.U)
    req.uramRange.lo.poke(0.U)
    req.uramRange.hi.poke(48.U)
  }

  private def enqueueRead[T <: Data](req: DecoupledIO[T], clock: Clock): Unit = {
    var cycles = 0
    while (!req.ready.peek().litToBoolean && cycles < 20) {
      clock.step()
      cycles += 1
    }
    req.ready.expect(true.B)
    clock.step()
    req.valid.poke(false.B)
  }

  private def checkReadPipeline[T <: Data](
      req: DecoupledIO[T], uram: URAMIf, clock: Clock, misalignRequests: Boolean = true
  )(drive: (Int, Int, Int, Int) => Unit): Unit = {
    def address(index: Int): Int = 0x8000 + index * 0x40 + (if (misalignRequests && index % 3 == 2) 1 else 0)
    def offer(index: Int): Unit = {
      val lo = if (index % 3 == 1) 2 else 1
      drive(index, address(index), lo, lo + 1)
      req.valid.poke(true.B)
    }
    def expectRequest(index: Int): BigInt = {
      uram.a.valid.expect(true.B)
      uram.a.bits.port.foreach { port =>
        port.valid.expect(true.B)
        port.bits.address.expect(address(index).U)
        val mask = if (index % 3 != 1 && (!misalignRequests || index % 3 != 2)) (BigInt(1) << port.bits.byteEnable.getWidth) - 1 else BigInt(0)
        port.bits.byteEnable.expect(mask.U)
      }
      uram.a.bits.id.peek().litValue
    }

    uram.a.ready.poke(false.B)
    uram.d.valid.poke(false.B)
    uram.d.bits.id.poke(0.U)
    uram.d.bits.data.get.foreach(_.poke(0.U))

    offer(0)
    req.ready.expect(true.B)
    uram.a.valid.expect(false.B)
    clock.step()
    val firstId = expectRequest(0)

    // Fill both entries with different ranges while the first request stalls.
    offer(1)
    req.ready.expect(true.B)
    expectRequest(0) shouldBe firstId
    clock.step()
    offer(2)
    for (_ <- 0 until 3) {
      req.ready.expect(false.B)
      expectRequest(0) shouldBe firstId
      clock.step()
    }

    uram.a.ready.poke(true.B)
    req.ready.expect(false.B)
    expectRequest(0) shouldBe firstId
    clock.step()
    val secondId = expectRequest(1)
    secondId should not be firstId
    req.ready.expect(true.B)
    clock.step()
    req.valid.poke(false.B)
    expectRequest(2)
    clock.step()
    uram.a.valid.expect(false.B)

    // With an accepting consumer, enqueue and dequeue every cycle.
    for (index <- 3 until 11) {
      offer(index)
      req.ready.expect(true.B)
      if (index == 3) uram.a.valid.expect(false.B)
      else expectRequest(index - 1)
      clock.step()
    }
    req.valid.poke(false.B)
    expectRequest(10)
    clock.step()
    uram.a.valid.expect(false.B)
  }

  behavior of "MatTileReadTaskIssue"

  it should "pipeline generated requests with their ranges under backpressure at full throughput" in {
    simulate(new MatTileReadTaskIssue(loadParams, loadOperand.copy(slotCount = 16))) { dut =>
      val req = dut.io.busRReq
      req.bits.poke(0.U.asTypeOf(req.bits))
      pokeDefaultReadMeta(req.bits)
      req.bits.info.portMask.poke(((BigInt(1) << loadOperand.portCount) - 1).U)
      dut.io.busRResp.ready.poke(true.B)
      checkReadPipeline(req, dut.io.uramIf, dut.clock) { (index, addr, lo, hi) =>
        req.bits.info.regId.poke(index.U)
        req.bits.addr.poke(addr.U)
        req.bits.uramRange.lo.poke(lo.U)
        req.bits.uramRange.hi.poke(hi.U)
      }
    }
  }

  it should "preserve port-to-channel payload ordering on URAM read responses" in {
    simulate(new MatTileReadTaskIssue(loadParams, loadOperand)) { dut =>
      dut.io.busRReq.valid.poke(false.B)
      dut.io.busRResp.ready.poke(true.B)
      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(0.U)
      dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

      dut.io.busRReq.bits.info.regId.poke(1.U)
      dut.io.busRReq.bits.info.position.poke(2.U)
      dut.io.busRReq.bits.addr.poke("h100".U)
      dut.io.busRReq.bits.stride.poke("h20".U)
      dut.io.busRReq.bits.swizzle.poke(0.U)
      dut.io.busRReq.bits.info.portMask.poke(((BigInt(1) << loadOperand.portCount) - 1).U)
      pokeDefaultReadMeta(dut.io.busRReq.bits)
      dut.io.busRReq.bits.info.last.poke(true.B)
      dut.io.busRReq.valid.poke(true.B)
      enqueueRead(dut.io.busRReq, dut.clock)

      while (!dut.io.uramIf.a.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      val capturedId = dut.io.uramIf.a.bits.id.peek().litValue
      dut.clock.step()
      dut.io.busRReq.valid.poke(false.B)

      val portWords = Seq.tabulate(loadOperand.portCount) { port =>
        BigInt((0 until loadParams.channelWidth).map(byteIdx => ((port + 1) * 16 + byteIdx) & 0xff).reverse
          .map(v => f"$v%02x").mkString, 16)
      }
      dut.io.uramIf.d.bits.id.poke(capturedId.U)
      dut.io.uramIf.d.bits.data.get.zip(portWords).foreach { case (sink, word) => sink.poke(word.U) }
      dut.io.uramIf.d.valid.poke(true.B)

      dut.io.busRResp.valid.expect(true.B)
      dut.io.busRResp.bits.info.portMask
        .expect(((BigInt(1) << loadOperand.portCount) - 1).U)
      dut.io.busRResp.bits.info.regId.expect(1.U)
      dut.io.busRResp.bits.info.position.expect(2.U)
      dut.io.busRResp.bits.info.dataType.expect(NeoMatDataType.bf16)
      dut.io.busRResp.bits.info.wideK.expect(false.B)
      dut.io.busRResp.bits.info.zeroPad.hiValid.expect(true.B)
      dut.io.busRResp.bits.info.zeroPad.wiValidMask.expect(fullZeroPadMask.U)
      dut.io.busRResp.bits.info.last.expect(true.B)
      for (chan <- 0 until loadOperand.portCount) {
        val expectedBytes = (0 until loadParams.channelWidth).map(byteIdx => ((chan + 1) * 16 + byteIdx) & 0xff)
        dut.io.busRResp.bits.data(chan).zip(expectedBytes).foreach { case (got, exp) =>
          got.expect(exp.U)
        }
      }
    }
  }

  it should "honor port masks and only mark active read response channels valid" in {
    simulate(new MatTileReadTaskIssue(loadParams, loadOperand)) { dut =>
      dut.io.busRReq.valid.poke(false.B)
      dut.io.busRResp.ready.poke(true.B)
      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(0.U)
      dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

      dut.io.busRReq.bits.info.regId.poke(1.U)
      dut.io.busRReq.bits.info.position.poke(0.U)
      dut.io.busRReq.bits.addr.poke("h100".U)
      dut.io.busRReq.bits.stride.poke(loadParams.channelWidth.U)
      dut.io.busRReq.bits.swizzle.poke(0.U)
      dut.io.busRReq.bits.info.portMask.poke("b0011".U)
      pokeDefaultReadMeta(dut.io.busRReq.bits)
      dut.io.busRReq.bits.info.last.poke(true.B)
      dut.io.busRReq.valid.poke(true.B)
      enqueueRead(dut.io.busRReq, dut.clock)

      while (!dut.io.uramIf.a.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.io.uramIf.a.bits.port(0).valid.expect(true.B)
      dut.io.uramIf.a.bits.port(1).valid.expect(true.B)
      dut.io.uramIf.a.bits.port(2).valid.expect(false.B)
      dut.io.uramIf.a.bits.port(3).valid.expect(false.B)
      val capturedId = dut.io.uramIf.a.bits.id.peek().litValue
      dut.clock.step()
      dut.io.busRReq.valid.poke(false.B)

      val words = Seq.tabulate(loadOperand.portCount) { port =>
        BigInt((0 until loadParams.channelWidth).map(byteIdx => (0x20 + port * 16 + byteIdx) & 0xff).reverse
          .map(v => f"$v%02x").mkString, 16)
      }
      dut.io.uramIf.d.bits.id.poke(capturedId.U)
      dut.io.uramIf.d.bits.data.get.zip(words).foreach { case (sink, word) => sink.poke(word.U) }
      dut.io.uramIf.d.valid.poke(true.B)

      dut.io.busRResp.valid.expect(true.B)
      dut.io.busRResp.bits.info.portMask.expect("b0011".U)
    }
  }

  it should "backpressure one atomic response without consuming the URAM transaction" in {
    simulate(new MatTileReadTaskIssue(
      loadParams, loadOperand)) { dut =>
      dut.io.busRReq.valid.poke(false.B)
      dut.io.busRResp.ready.poke(false.B)
      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.uramIf.d.valid.poke(true.B)
      dut.io.uramIf.d.bits.id.poke(0.U)
      dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

      dut.io.busRResp.valid.expect(true.B)
      dut.io.uramIf.d.ready.expect(false.B)
      dut.clock.step(2)
      dut.io.busRResp.valid.expect(true.B)

      dut.io.busRResp.ready.poke(true.B)
      dut.io.uramIf.d.ready.expect(true.B)
    }
  }

  behavior of "MatScaleReadTaskIssue"

  it should "pipeline scale requests with their ranges under backpressure at full throughput" in {
    simulate(new MatScaleReadTaskIssue(scaleParams, MatScaleParams(lanes = 32, ownerCount = 16))) { dut =>
      val req = dut.io.busRReq
      req.bits.poke(0.U.asTypeOf(req.bits))
      dut.io.busRResp.ready.poke(true.B)
      checkReadPipeline(req, dut.io.uramIf, dut.clock) { (index, addr, lo, hi) =>
        req.bits.info.ownerId.poke(index.U)
        req.bits.addr.poke(addr.U)
        req.bits.uramRange.lo.poke(lo.U)
        req.bits.uramRange.hi.poke(hi.U)
      }
    }
  }

  it should "issue one aligned 32-byte word and preserve response backpressure" in {
    simulate(new MatScaleReadTaskIssue(
      scaleParams, MatScaleParams(lanes = 32, ownerCount = 8))) { dut =>
      dut.io.busRReq.valid.poke(false.B)
      dut.io.busRResp.ready.poke(false.B)
      dut.io.uramIf.a.ready.poke(false.B)
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(0.U)
      dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

      val req = dut.io.busRReq
      req.bits.poke(0.U.asTypeOf(req.bits))
      req.bits.info.ownerId.poke(5.U)
      req.bits.info.position.poke(2.U)
      req.bits.addr.poke("h1240".U)
      req.bits.uramRange.lo.poke(0.U)
      req.bits.uramRange.hi.poke(48.U)
      req.valid.poke(true.B)
      dut.io.uramIf.a.valid.expect(false.B)
      dut.io.busRReq.ready.expect(true.B)
      enqueueRead(req, dut.clock)

      dut.io.uramIf.a.valid.expect(true.B)
      dut.clock.step(2)
      dut.io.uramIf.a.bits.port(0).bits.address.expect("h1240".U)

      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.busRReq.ready.expect(true.B)
      dut.io.uramIf.a.bits.port(0).valid.expect(true.B)
      dut.io.uramIf.a.bits.port(0).bits.address.expect("h1240".U)
      dut.io.uramIf.a.bits.port(0).bits.byteEnable
        .expect(((BigInt(1) << scaleParams.channelWidth) - 1).U)
      val capturedId = dut.io.uramIf.a.bits.id.peek().litValue
      dut.clock.step()
      req.valid.poke(false.B)

      val bytes = (0 until scaleParams.channelWidth).map(i => (0x40 + i) & 0xff)
      val word = BigInt(bytes.reverse.map(v => f"$v%02x").mkString, 16)
      dut.io.uramIf.d.bits.id.poke(capturedId.U)
      dut.io.uramIf.d.bits.data.get(0).poke(word.U)
      dut.io.uramIf.d.valid.poke(true.B)

      dut.io.busRResp.valid.expect(true.B)
      dut.io.uramIf.d.ready.expect(false.B)
      dut.io.busRResp.bits.info.ownerId.expect(5.U)
      dut.io.busRResp.bits.info.position.expect(2.U)
      dut.io.busRResp.bits.data.zip(bytes).foreach { case (got, expected) =>
        got.expect(expected.U)
      }

      dut.clock.step(2)
      dut.io.busRResp.valid.expect(true.B)
      dut.io.uramIf.d.ready.expect(false.B)
      dut.io.busRResp.ready.poke(true.B)
      dut.io.uramIf.d.ready.expect(true.B)
    }
  }

  it should "omit the constant B position from the transport sideband" in {
    simulate(new MatScaleReadTaskIssue(
      scaleParams, MatScaleParams(lanes = 8, ownerCount = 8))) { dut =>
      assert(dut.io.uramIf.a.bits.id.getWidth == 3)
      dut.io.busRReq.valid.poke(false.B)
      dut.io.busRResp.ready.poke(true.B)
      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(0.U)
      dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

      dut.io.busRReq.bits.poke(0.U.asTypeOf(dut.io.busRReq.bits))
      dut.io.busRReq.bits.info.ownerId.poke(5.U)
      dut.io.busRReq.bits.info.position.poke(0.U)
      dut.io.busRReq.bits.addr.poke("h1280".U)
      dut.io.busRReq.bits.uramRange.hi.poke(48.U)
      dut.io.busRReq.valid.poke(true.B)
      enqueueRead(dut.io.busRReq, dut.clock)
      val capturedId = dut.io.uramIf.a.bits.id.peek().litValue
      dut.clock.step()

      dut.io.busRReq.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(capturedId.U)
      dut.io.uramIf.d.valid.poke(true.B)
      dut.io.busRResp.bits.info.ownerId.expect(5.U)
      dut.io.busRResp.bits.info.position.expect(0.U)
    }
  }

  behavior of "MatCReadTaskIssue"

  it should "pipeline C requests with their ranges under backpressure at full throughput" in {
    simulate(new MatCReadTaskIssue(scaleParams, MatResultParams(
      scaleParams.cM, scaleParams.cN, 4, scaleParams.channelWidth, 8, scaleParams.resultRowsPerBlock))) { dut =>
      val req = dut.io.busRReq
      req.bits.poke(0.U.asTypeOf(req.bits))
      dut.io.busRResp.ready.poke(true.B)
      checkReadPipeline(req, dut.io.uramIf, dut.clock) { (index, addr, lo, hi) =>
        req.bits.position.poke(index.U)
        req.bits.addr.poke(addr.U)
        req.bits.uramRange.lo.poke(lo.U)
        req.bits.uramRange.hi.poke(hi.U)
      }
    }
  }

  it should "return one atomic four-port response and preserve backpressure" in {
    val readParams = loadParams.copy(channelWidth = 32, uramParms = URAMParms())
    val readResult = MatResultParams(readParams.cM, readParams.cN, 2, readParams.channelWidth, 4,
      readParams.resultRowsPerBlock)
    simulate(new MatCReadTaskIssue(readParams, readResult)) { dut =>
      dut.io.uramIf.a.bits.id.getWidth shouldBe readResult.readPositionWidth
      dut.io.busRReq.valid.poke(false.B)
      dut.io.busRResp.ready.poke(false.B)
      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(0.U)
      dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

      val req = dut.io.busRReq
      req.bits.poke(0.U.asTypeOf(req.bits))
      req.bits.uramRange.hi.poke(48.U)
      req.bits.position.poke(5.U)
      req.bits.addr.poke("h1000".U)
      req.bits.stride.poke("h40".U)
      req.valid.poke(true.B)
      dut.io.uramIf.a.valid.expect(false.B)
      enqueueRead(req, dut.clock)

      dut.io.uramIf.a.valid.expect(true.B)
      val expectedAddresses = Seq.tabulate(4)(i => 0x1000 + i * 0x40)
      dut.io.uramIf.a.bits.port.zip(expectedAddresses).foreach { case (port, address) =>
        port.valid.expect(true.B)
        port.bits.address.expect(address.U)
        port.bits.byteEnable.expect(((BigInt(1) << readParams.channelWidth) - 1).U)
      }
      val capturedId = dut.io.uramIf.a.bits.id.peek().litValue
      dut.clock.step()
      req.valid.poke(false.B)

      val portElements = Seq.tabulate(4) { port =>
        Seq.tabulate(readParams.cN)(n => 0x1000 + port * 0x100 + n)
      }
      val portWords = portElements.map { elements =>
        elements.zipWithIndex.foldLeft(BigInt(0)) { case (word, (element, index)) =>
          word | (BigInt(element) << (index * 32))
        }
      }
      dut.io.uramIf.d.bits.id.poke(capturedId.U)
      dut.io.uramIf.d.bits.data.get.zip(portWords).foreach {
        case (sink, word) => sink.poke(word.U)
      }
      dut.io.uramIf.d.valid.poke(true.B)

      dut.io.busRResp.valid.expect(true.B)
      dut.io.busRResp.bits.position.expect(5.U)
      dut.io.uramIf.d.ready.expect(false.B)
      for (row <- 0 until 4; n <- 0 until readParams.cN) {
        dut.io.busRResp.bits.data(row)(n).expect(portElements(row)(n).U)
      }

      dut.clock.step(2)
      dut.io.busRResp.bits.position.expect(5.U)
      dut.io.busRResp.ready.poke(true.B)
      dut.io.uramIf.d.ready.expect(true.B)
      dut.clock.step()
      dut.io.uramIf.d.valid.poke(false.B)
    }
  }

  for (cM <- Seq(16, 4)) {
    it should s"round-trip complete C rows through swizzled URAM at ${cM}x8" in {
      val params = scaleParams.copy(cM = cM)
      simulate(new MatCWordUramHarness(params)) { dut =>
        dut.io.writeReq.valid.poke(false.B)
        dut.io.writeReq.bits.poke(0.U.asTypeOf(dut.io.writeReq.bits))
        dut.io.readReq.valid.poke(false.B)
        dut.io.readReq.bits.poke(0.U.asTypeOf(dut.io.readReq.bits))
        dut.io.readResp.ready.poke(false.B)
        dut.clock.step(2)

        val values = Seq.tabulate(4, 8)((row, col) => BigInt(0x12000000 + row * 0x100 + col))
        dut.io.writeReq.bits.uramRange.hi.poke(48.U)
        dut.io.writeReq.bits.swizzle.poke(0x050205.U)
        dut.io.writeReq.bits.last.poke(true.B)
        for (row <- 0 until 4) {
          dut.io.writeReq.bits.addr(row).poke((0x2000 + row * 32).U)
          for (col <- 0 until 8; byte <- 0 until 4) {
            dut.io.writeReq.bits.data(row)(col * 4 + byte)
              .poke(((values(row)(col) >> (byte * 8)) & 0xff).U)
          }
        }
        dut.io.writeReq.valid.poke(true.B)
        var waited = 0
        while (!dut.io.writeReq.ready.peek().litToBoolean && waited < 32) {
          dut.clock.step()
          waited += 1
        }
        waited should be < 32
        dut.clock.step()
        dut.io.writeReq.valid.poke(false.B)
        waited = 0
        while (!dut.io.writeResp.valid.peek().litToBoolean && waited < 32) {
          dut.clock.step()
          waited += 1
        }
        waited should be < 32
        dut.io.writeResp.last.expect(true.B)
        dut.clock.step()

        dut.io.readReq.bits.addr.poke(0x2000.U)
        dut.io.readReq.bits.stride.poke(32.U)
        dut.io.readReq.bits.swizzle.poke(0x050205.U)
        dut.io.readReq.bits.uramRange.hi.poke(48.U)
        dut.io.readReq.valid.poke(true.B)
        enqueueRead(dut.io.readReq, dut.clock)
        waited = 0
        while (!dut.io.readResp.valid.peek().litToBoolean && waited < 32) {
          dut.clock.step()
          waited += 1
        }
        waited should be < 32
        for (_ <- 0 until 3) {
          dut.io.readResp.valid.expect(true.B)
          for (row <- 0 until 4; col <- 0 until 8) {
            dut.io.readResp.bits.data(row)(col).expect(values(row)(col).U)
          }
          dut.clock.step()
        }
        dut.io.readResp.ready.poke(true.B)
        dut.clock.step()
        dut.io.readResp.valid.expect(false.B)
      }
    }
  }

  behavior of "MatCWriteTaskIssue"

  it should "preserve two-channel payload ordering on URAM write requests" in {
    simulate(new MatCWriteTaskIssue(storeParams, storeResult)) { dut =>
      dut.io.busWReq.valid.poke(false.B)
      dut.io.uramIf.a.ready.poke(false.B)
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(0.U)

      val payloads = Seq.tabulate(storeParams.resultRowsPerBlock) { ch =>
        (0 until storeParams.channelWidth).map(i => (0x20 + ch * 0x20 + i) & 0xff)
      }

      for (ch <- 0 until storeParams.resultRowsPerBlock) {
        dut.io.busWReq.bits.addr(ch).poke((0x2000 + ch * 0x40).U)
        dut.io.busWReq.bits.data(ch).zip(payloads(ch)).foreach {
          case (byte, value) => byte.poke(value.U)
        }
      }
      dut.io.busWReq.bits.swizzle.poke(0.U)
      dut.io.busWReq.bits.uramRange.lo.poke(0.U)
      dut.io.busWReq.bits.uramRange.hi.poke(48.U)
      dut.io.busWReq.bits.last.poke(true.B)

      dut.io.busWReq.valid.poke(true.B)
      dut.io.uramIf.a.valid.expect(true.B)
      dut.io.busWReq.ready.expect(false.B)

      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.busWReq.ready.expect(true.B)
      dut.io.uramIf.a.bits.id.expect(1.U)
      dut.io.uramIf.a.bits.port.zipWithIndex.foreach { case (port, ch) =>
        port.valid.expect(true.B)
        port.bits.address.expect((0x2000 + ch * 0x40).U)
        val expectedWord = BigInt(payloads(ch).reverse.map(v => f"$v%02x").mkString, 16)
        port.bits.data.get.expect(expectedWord.U)
      }

      dut.io.uramIf.d.valid.poke(true.B)
      dut.io.uramIf.d.bits.id.poke(1.U)
      dut.io.busWResp.valid.expect(true.B)
      dut.io.busWResp.last.expect(true.B)
    }
  }

}
