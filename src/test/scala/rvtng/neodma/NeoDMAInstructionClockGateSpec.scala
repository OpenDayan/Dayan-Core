package rvtng.neodma

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import freechips.rocketchip.amba.axi4._
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.bus.AXI4URAMUser
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}
import rvtng.utils.Context

private class NeoDMAClockGateHarness(params: NeoDMAParams) extends Module with RequireAsyncReset {
  private val axiParams = AXI4URAMUser.bundleParameters(
    params.addressBits,
    params.dataBits,
    params.log2MaxOutStanding
  )

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val sbComp = IO(Decoupled(new ScoreboardComp))
  val taskDone = IO(Valid(UInt(1.W)))
  val axi = IO(new AXI4Bundle(axiParams))

  private val dma = Module(new NeoDMATop(params))
  val uram = IO(MixedVec(dma.uram.map(_.cloneType)))
  val engineClockEnable = IO(Output(Bool()))

  dma.instReq <> instReq
  instResp <> dma.instResp
  sbComp <> dma.sbComp
  taskDone := dma.taskDone
  axi <> dma.axi
  uram <> dma.uram
  engineClockEnable := BoringUtils.tapAndRead(dma.engineClockEnable)
}

class NeoDMAInstructionClockGateSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoDMATop instruction coverage and clock gating"

  private val params = NeoDMAParams(log2MaxOutStanding = 6, maxBurstLen = 8)

  // NeoDMAControl declaration order is the architectural TCSR sub-address order.
  private val controlValues = Seq[(String, BigInt)](
    "block" -> 0,
    "dim0" -> 0,
    "dim1" -> 0,
    "dim2" -> 0,
    "inBlockStride" -> 64,
    "inDim0Stride" -> 64,
    "inDim1Stride" -> 0,
    "inDim2Stride" -> 0,
    "outBlockStride" -> 64,
    "outDim0Stride" -> 64,
    "outDim1Stride" -> 0,
    "outDim2Stride" -> 0,
    "transpose" -> 6,
    "blockPadding" -> 0,
    "requestReadSize" -> 63,
    "paddingValue" -> BigInt("0123456789abcdef", 16),
    "uramWriteSwizzle" -> 0,
    "uramReadSwizzle" -> 0,
    "requestWriteSize" -> 63,
    "tableSize" -> 0,
    "tableStride" -> 64
  )

  private def initialize(dut: NeoDMAClockGateHarness): Unit = {
    dut.instReq.valid.poke(false.B)
    dut.instReq.bits.poke(0.U.asTypeOf(dut.instReq.bits))
    dut.instResp.ready.poke(true.B)
    dut.sbComp.ready.poke(true.B)

    dut.axi.ar.ready.poke(true.B)
    dut.axi.r.valid.poke(false.B)
    dut.axi.r.bits.id.poke(0.U)
    dut.axi.r.bits.data.poke(0.U)
    dut.axi.r.bits.resp.poke(0.U)
    dut.axi.r.bits.last.poke(false.B)
    dut.axi.aw.ready.poke(true.B)
    dut.axi.w.ready.poke(true.B)
    dut.axi.b.valid.poke(false.B)
    dut.axi.b.bits.id.poke(0.U)
    dut.axi.b.bits.resp.poke(0.U)

    dut.uram.zipWithIndex.foreach { case (uram, port) =>
      // Table requests are admitted explicitly so gather+scatter requests cannot
      // both fire before the test records their identifiers.
      uram.a.ready.poke((port != 2).B)
      uram.d.valid.poke(false.B)
      uram.d.bits.id.poke(0.U)
      uram.d.bits.data.foreach(_.foreach(_.poke(0.U)))
    }

    dut.reset.poke(true.B)
    dut.engineClockEnable.expect(false.B)
    dut.clock.step(5)
    dut.reset.poke(false.B)
    dut.clock.step(2)
    dut.engineClockEnable.expect(false.B)
  }

  private def waitFor(
    dut: NeoDMAClockGateHarness,
    clue: String,
    limit: Int = 400
  )(condition: => Boolean): Unit = {
    var cycles = 0
    while (!condition && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(condition, s"timed out waiting for $clue after $limit cycles")
  }

  private def waitWhileBusy(
    dut: NeoDMAClockGateHarness,
    clue: String,
    limit: Int = 400
  )(condition: => Boolean): Unit = {
    var cycles = 0
    while (!condition && cycles < limit) {
      assert(dut.engineClockEnable.peek().litToBoolean,
        s"engine clock disabled while waiting for $clue")
      dut.clock.step()
      cycles += 1
    }
    assert(condition, s"timed out waiting for $clue after $limit cycles")
  }

  private def pushInstruction(
    dut: NeoDMAClockGateHarness,
    instruction: BigInt,
    rs1: BigInt = 0,
    rdData: BigInt = 0
  ): Unit = {
    dut.instReq.valid.poke(true.B)
    dut.instReq.bits.instWord.poke(instruction.U)
    dut.instReq.bits.rs1Data.poke(rs1.U)
    dut.instReq.bits.rs2Data.poke(0.U)
    dut.instReq.bits.rdData.poke(rdData.U)
    dut.engineClockEnable.expect(true.B)

    var cycles = 0
    while (!dut.instReq.ready.peek().litToBoolean && cycles < 100) {
      dut.engineClockEnable.expect(true.B)
      dut.clock.step()
      cycles += 1
    }
    assert(dut.instReq.ready.peek().litToBoolean, "instruction was not accepted")
    dut.clock.step()
    dut.instReq.valid.poke(false.B)
  }

  private def tcsrInstruction(group: Int, offset: Int, read: Boolean = false, rd: Int = 0): BigInt =
    (BigInt(1) << 23) |
      (BigInt(group * 32 + offset) << 13) |
      (BigInt(if (read) 1 else 0) << 12) |
      (BigInt(rd) << 7) |
      0x0b

  private def scoreboardInstruction(read: Boolean, rd: Int = 0): BigInt =
    (BigInt(1) << 13) |
      (BigInt(if (read) 1 else 0) << 12) |
      (BigInt(rd) << 7) |
      0x0b

  private def contextWriteInstruction: BigInt =
    (BigInt(Context.address) << 13) | 0x0b

  private def taskInstruction(
    group: Int,
    sourceIsDram: Boolean,
    destinationIsDram: Boolean,
    gather: Boolean,
    scatter: Boolean
  ): BigInt =
    (BigInt(4) << 25) |
      (BigInt(group) << 20) |
      (BigInt(if (gather) 1 else 0) << 23) |
      (BigInt(if (scatter) 1 else 0) << 14) |
      (BigInt(if (sourceIsDram) 1 else 0) << 13) |
      (BigInt(if (destinationIsDram) 1 else 0) << 12) |
      0x0b

  private def readTcsr(
    dut: NeoDMAClockGateHarness,
    group: Int,
    offset: Int,
    expected: BigInt
  ): Unit = {
    dut.instResp.ready.poke(false.B)
    pushInstruction(dut, tcsrInstruction(group, offset, read = true, rd = 7))
    waitFor(dut, s"TCSR group $group offset $offset response") {
      dut.instResp.valid.peek().litToBoolean
    }
    dut.engineClockEnable.expect(false.B)
    dut.instResp.bits.rd.expect(7.U)
    dut.instResp.bits.data.expect(expected.U)
    dut.instResp.ready.poke(true.B)
    dut.clock.step()
  }

  private def acceptAxiReadResponse(
    dut: NeoDMAClockGateHarness,
    id: BigInt,
    data: BigInt = 0,
    last: Boolean = true
  ): Unit = {
    dut.axi.r.valid.poke(true.B)
    dut.axi.r.bits.id.poke(id.U)
    dut.axi.r.bits.data.poke(data.U)
    dut.axi.r.bits.last.poke(last.B)
    while (!dut.axi.r.ready.peek().litToBoolean) {
      dut.engineClockEnable.expect(true.B)
      dut.clock.step()
    }
    dut.clock.step()
    dut.axi.r.valid.poke(false.B)
  }

  private def acceptUramRequest(
    dut: NeoDMAClockGateHarness,
    port: Int,
    clue: String
  ): BigInt = {
    val request = dut.uram(port).a
    waitWhileBusy(dut, clue) { request.valid.peek().litToBoolean }
    val id = request.bits.id.peek().litValue
    request.ready.poke(true.B)
    dut.clock.step()
    request.ready.poke(false.B)
    id
  }

  private def acceptUramResponse(
    dut: NeoDMAClockGateHarness,
    port: Int,
    id: BigInt,
    data: BigInt = 0
  ): Boolean = {
    val response = dut.uram(port).d
    response.valid.poke(true.B)
    response.bits.id.poke(id.U)
    response.bits.data.foreach(_.zipWithIndex.foreach { case (lane, index) =>
      lane.poke((if (index == 0) data else BigInt(0)).U)
    })
    while (!response.ready.peek().litToBoolean) {
      dut.engineClockEnable.expect(true.B)
      dut.clock.step()
    }
    val completesTask = dut.taskDone.valid.peek().litToBoolean
    dut.clock.step()
    response.valid.poke(false.B)
    completesTask
  }

  private def provideTablePointer(
    dut: NeoDMAClockGateHarness,
    pointer: BigInt,
    scatter: Boolean
  ): Unit = {
    val table = dut.uram(2)
    table.a.ready.poke(true.B)
    waitWhileBusy(dut, if (scatter) "scatter table request" else "gather table request") {
      table.a.valid.peek().litToBoolean
    }
    val requestId = table.a.bits.id.peek().litValue
    assert((requestId & 1) == (if (scatter) 1 else 0))
    dut.clock.step()
    table.a.ready.poke(false.B)
    assert(!acceptUramResponse(dut, port = 2, requestId, data = pointer))
  }

  private def completeTask(
    dut: NeoDMAClockGateHarness,
    sourceIsDram: Boolean,
    destinationIsDram: Boolean,
    delayResponses: Boolean
  ): Unit = {
    if (sourceIsDram) {
      waitWhileBusy(dut, "AXI read request") { dut.axi.ar.valid.peek().litToBoolean }
      val readId = dut.axi.ar.bits.id.peek().litValue
      dut.clock.step()
      if (delayResponses) {
        for (_ <- 0 until 8) {
          dut.engineClockEnable.expect(true.B)
          dut.clock.step()
        }
      }
      acceptAxiReadResponse(dut, readId)
    } else {
      waitWhileBusy(dut, "URAM read request") { dut.uram(0).a.valid.peek().litToBoolean }
      val readId = dut.uram(0).a.bits.id.peek().litValue
      dut.clock.step()
      if (delayResponses) {
        for (_ <- 0 until 8) {
          dut.engineClockEnable.expect(true.B)
          dut.clock.step()
        }
      }
      assert(!acceptUramResponse(dut, port = 0, readId))
    }

    val completedOnResponse = if (destinationIsDram) {
      waitWhileBusy(dut, "AXI write request") {
        dut.axi.aw.valid.peek().litToBoolean && dut.axi.w.valid.peek().litToBoolean
      }
      val writeId = dut.axi.aw.bits.id.peek().litValue
      dut.axi.w.bits.last.expect(true.B)
      dut.clock.step()
      if (delayResponses) {
        for (_ <- 0 until 8) {
          dut.engineClockEnable.expect(true.B)
          dut.clock.step()
        }
      }
      dut.axi.b.valid.poke(true.B)
      dut.axi.b.bits.id.poke(writeId.U)
      while (!dut.axi.b.ready.peek().litToBoolean) {
        dut.engineClockEnable.expect(true.B)
        dut.clock.step()
      }
      val completesTask = dut.taskDone.valid.peek().litToBoolean
      dut.clock.step()
      dut.axi.b.valid.poke(false.B)
      completesTask
    } else {
      waitWhileBusy(dut, "URAM write request") { dut.uram(1).a.valid.peek().litToBoolean }
      val writeId = dut.uram(1).a.bits.id.peek().litValue
      dut.clock.step()
      if (delayResponses) {
        for (_ <- 0 until 8) {
          dut.engineClockEnable.expect(true.B)
          dut.clock.step()
        }
      }
      acceptUramResponse(dut, port = 1, writeId)
    }

    if (!completedOnResponse) {
      waitWhileBusy(dut, "task completion") { dut.taskDone.valid.peek().litToBoolean }
      dut.clock.step()
    }
    dut.taskDone.valid.expect(false.B)
    dut.engineClockEnable.expect(false.B)
  }

  private def completeUnalignedTask(
    dut: NeoDMAClockGateHarness,
    source: BigInt,
    destination: BigInt,
    sourceIsDram: Boolean,
    destinationIsDram: Boolean
  ): Unit = {
    val beatMask = BigInt(params.beatBytes - 1)
    val alignedSource = source & ~beatMask
    val alignedDestination = destination & ~beatMask

    if (sourceIsDram) {
      waitWhileBusy(dut, "unaligned AXI read request") {
        dut.axi.ar.valid.peek().litToBoolean
      }
      dut.axi.ar.bits.addr.expect(alignedSource.U)
      dut.axi.ar.bits.len.expect(1.U)
      val readId = dut.axi.ar.bits.id.peek().litValue
      dut.axi.ar.ready.poke(true.B)
      dut.clock.step()
      dut.axi.ar.ready.poke(false.B)

      acceptAxiReadResponse(dut, readId, data = 0x11, last = false)
      for (_ <- 0 until 3) {
        dut.engineClockEnable.expect(true.B)
        dut.clock.step()
      }
      acceptAxiReadResponse(dut, readId, data = 0x22, last = true)
    } else {
      val firstId = acceptUramRequest(dut, port = 0, "first unaligned URAM read beat")
      val secondId = acceptUramRequest(dut, port = 0, "second unaligned URAM read beat")
      assert(secondId == ((firstId + 1) & (params.maxOutStanding - 1)))
      assert(!acceptUramResponse(dut, port = 0, firstId, data = 0x11))
      for (_ <- 0 until 3) {
        dut.engineClockEnable.expect(true.B)
        dut.clock.step()
      }
      assert(!acceptUramResponse(dut, port = 0, secondId, data = 0x22))
    }

    val completedOnResponse = if (destinationIsDram) {
      waitWhileBusy(dut, "unaligned AXI write address") {
        dut.axi.aw.valid.peek().litToBoolean
      }
      dut.axi.aw.bits.addr.expect(alignedDestination.U)
      dut.axi.aw.bits.len.expect(1.U)
      val writeId = dut.axi.aw.bits.id.peek().litValue
      dut.axi.aw.ready.poke(true.B)
      dut.clock.step()
      dut.axi.aw.ready.poke(false.B)

      for (beat <- 0 until 2) {
        waitWhileBusy(dut, s"unaligned AXI write beat $beat") {
          dut.axi.w.valid.peek().litToBoolean
        }
        dut.axi.w.bits.last.expect((beat == 1).B)
        dut.axi.w.ready.poke(true.B)
        dut.clock.step()
        dut.axi.w.ready.poke(false.B)
      }

      dut.axi.b.valid.poke(true.B)
      dut.axi.b.bits.id.poke(writeId.U)
      while (!dut.axi.b.ready.peek().litToBoolean) {
        dut.engineClockEnable.expect(true.B)
        dut.clock.step()
      }
      val completesTask = dut.taskDone.valid.peek().litToBoolean
      dut.clock.step()
      dut.axi.b.valid.poke(false.B)
      completesTask
    } else {
      val firstId = acceptUramRequest(dut, port = 1, "first unaligned URAM write beat")
      assert(!acceptUramResponse(dut, port = 1, firstId))
      dut.engineClockEnable.expect(true.B)
      val secondId = acceptUramRequest(dut, port = 1, "second unaligned URAM write beat")
      assert(secondId == ((firstId + 1) & (params.maxOutStanding - 1)))
      acceptUramResponse(dut, port = 1, secondId)
    }

    if (!completedOnResponse) {
      waitWhileBusy(dut, "unaligned task completion") {
        dut.taskDone.valid.peek().litToBoolean
      }
      dut.clock.step()
    }
    dut.taskDone.valid.expect(false.B)
    dut.engineClockEnable.expect(false.B)
  }

  it should "wake the DMA engine only while each front-end request is pending" in {
    simulate(new NeoDMAClockGateHarness(params)) { dut =>
      initialize(dut)

      for {
        group <- 0 until Context.logicalTcsrGroups
        ((_, value), offset) <- controlValues.zipWithIndex
      } {
        pushInstruction(dut, tcsrInstruction(group, offset), rdData = value)
        dut.engineClockEnable.expect(false.B)
        readTcsr(dut, group, offset, value)
      }

      pushInstruction(dut, contextWriteInstruction, rdData = Context.defaultValue)
      dut.engineClockEnable.expect(false.B)

      dut.sbComp.ready.poke(false.B)
      pushInstruction(dut, scoreboardInstruction(read = false), rdData = 0x12345678L)
      waitFor(dut, "idle LSU produce response") { dut.sbComp.valid.peek().litToBoolean }
      dut.engineClockEnable.expect(false.B)
      dut.sbComp.bits.entryId.expect(0x12345678L.U)
      dut.sbComp.ready.poke(true.B)
      dut.clock.step()

      dut.instResp.ready.poke(false.B)
      pushInstruction(dut, scoreboardInstruction(read = true, rd = 9))
      waitFor(dut, "idle LSU barrier response") { dut.instResp.valid.peek().litToBoolean }
      dut.engineClockEnable.expect(false.B)
      dut.instResp.bits.rd.expect(9.U)
      dut.instResp.bits.data.expect(0.U)
      dut.instResp.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "execute every DMA direction, address mode, and group encoding under one busy window" in {
    simulate(new NeoDMAClockGateHarness(params)) { dut =>
      initialize(dut)

      for {
        group <- 0 until Context.logicalTcsrGroups
        ((_, value), offset) <- controlValues.zipWithIndex
      } {
        pushInstruction(dut, tcsrInstruction(group, offset), rdData = value)
      }

      var task = 0
      for {
        group <- 0 until Context.logicalTcsrGroups
        sourceIsDram <- Seq(false, true)
        destinationIsDram <- Seq(false, true)
        gather <- Seq(false, true)
        scatter <- Seq(false, true)
      } {
        val source = BigInt(0x1000 + task * 0x100)
        val destination = BigInt(0x10000 + task * 0x100)
        val sourceOperand = if (gather) BigInt(0x400) else source
        val destinationOperand = if (scatter) BigInt(0x800) else destination
        pushInstruction(
          dut,
          taskInstruction(group, sourceIsDram, destinationIsDram, gather, scatter),
          rs1 = sourceOperand,
          rdData = destinationOperand
        )
        dut.engineClockEnable.expect(true.B)
        if (gather) provideTablePointer(dut, source, scatter = false)
        if (scatter) provideTablePointer(dut, destination, scatter = true)
        completeTask(
          dut,
          sourceIsDram,
          destinationIsDram,
          delayResponses = task == 0
        )
        task += 1
      }

      assert(task == Context.logicalTcsrGroups * 16)
    }
  }

  it should "keep the engine clock enabled through every split beat of unaligned transfers" in {
    simulate(new NeoDMAClockGateHarness(params)) { dut =>
      initialize(dut)

      controlValues.zipWithIndex.foreach { case ((_, value), offset) =>
        pushInstruction(dut, tcsrInstruction(group = 0, offset = offset), rdData = value)
      }

      for {
        sourceIsDram <- Seq(false, true)
        destinationIsDram <- Seq(false, true)
      } {
        val direction = (if (sourceIsDram) 2 else 0) + (if (destinationIsDram) 1 else 0)
        val source = BigInt(0x10000 + direction * 0x1000 + 3 + direction * 4)
        val destination = BigInt(0x20000 + direction * 0x1000 + 5 + direction * 4)

        dut.axi.ar.ready.poke(false.B)
        dut.axi.aw.ready.poke(false.B)
        dut.axi.w.ready.poke(false.B)
        dut.uram(0).a.ready.poke(false.B)
        dut.uram(1).a.ready.poke(false.B)

        pushInstruction(
          dut,
          taskInstruction(
            group = 0,
            sourceIsDram = sourceIsDram,
            destinationIsDram = destinationIsDram,
            gather = false,
            scatter = false
          ),
          rs1 = source,
          rdData = destination
        )
        completeUnalignedTask(
          dut,
          source,
          destination,
          sourceIsDram,
          destinationIsDram
        )
      }
    }
  }
}
