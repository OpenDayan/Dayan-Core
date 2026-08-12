/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: MatPostProcess clear/RMW behavior, same-address hazards, finish timing, and default-cM16 tails.
 * Notes: Keep RMW race cases as regression capsules until scenario helpers cover the same hazards.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import _root_.circt.stage.ChiselStage
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import rvtng.fpmath.signedFP.SignedFPFrom

class MatPostProcessClearProbe(params: MatParams) extends Module {
  val inner = Module(new MatPostProcess(params))

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new DPAPostProcessCmd(params)))
    val resultValid = Input(Bool())
    val resultFp32 = Input(Vec(params.cM * params.cN, UInt(32.W)))
    val resultRowBase = Input(UInt(log2Ceil(params.cM).W))
    val resultCSlot = Input(UInt(params.log2CountCTile.W))
    val resultLastInGroup = Input(Bool())
    val ppAllocReady = Input(Bool())
    val ppAllocValid = Output(Bool())
    val finish = Output(Bool())
    val busWReq = Decoupled(new MatAtomicCWriteReq(params))
    val busWResp = Input(new MatInnerTileChannelWriteResp)
  })

  inner.io.cmdIn <> io.cmdIn
  inner.io.ppAlloc.ready := io.ppAllocReady
  io.ppAllocValid := inner.io.ppAlloc.valid
  inner.io.result.valid := io.resultValid
  inner.io.result.bits.rowBase := io.resultRowBase
  inner.io.result.bits.cSlot := io.resultCSlot
  inner.io.result.bits.lastInGroup := io.resultLastInGroup
  for (r <- 0 until 4; n <- 0 until params.cN) {
    val flatIdx = ((io.resultRowBase + r.U) * params.cN.U + n.U)(
      log2Ceil(params.cM * params.cN) - 1, 0)
    inner.io.result.bits.data(r)(n) :=
      SignedFPFrom(params.wE, params.wF, io.resultFp32(flatIdx))
  }
  inner.io.busRReq.ready := true.B
  val readRespValid = RegNext(inner.io.busRReq.fire, false.B)
  val readRespPosition = RegEnable(inner.io.busRReq.bits.position, inner.io.busRReq.fire)
  val readRespPortMask = RegEnable(inner.io.busRReq.bits.portMask, inner.io.busRReq.fire)
  inner.io.busRResp.valid := readRespValid
  inner.io.busRResp.bits := 0.U.asTypeOf(inner.io.busRResp.bits)
  inner.io.busRResp.bits.position := readRespPosition
  inner.io.busRResp.bits.validMask := Cat(
    readRespPortMask(params.busChannel - 1, 4).orR,
    readRespPortMask(3, 0).orR)
  io.busWReq <> inner.io.busWReq
  inner.io.busWResp := io.busWResp
  io.finish := inner.io.finish
}

class MatPostProcessClearSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim with Matchers {
  private val params = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 2,
    sK = 16,
    cM = 8,
    cN = 8,
    cK = 32
  )

  private val fp32Zero = BigInt("00000000", 16)
  private val fp32One = BigInt("3f800000", 16)

  private def initIO(dut: MatPostProcessClearProbe): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdIn.bits.addr.poke(0.U)
    dut.io.cmdIn.bits.stride.poke(0.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.clear.poke(false.B)
    dut.io.cmdIn.bits.last.poke(false.B)
    dut.io.cmdIn.bits.slotInCohort.poke(0.U)
    dut.io.cmdIn.bits.cohortLast.poke(true.B)
    dut.io.cmdIn.bits.activeMask.poke(1.U)
    dut.io.resultValid.poke(false.B)
    dut.io.resultRowBase.poke(0.U)
    dut.io.resultCSlot.poke(0.U)
    dut.io.resultLastInGroup.poke(true.B)
    dut.io.ppAllocReady.poke(false.B)
    dut.io.resultFp32.foreach(_.poke(fp32Zero.U))
    dut.io.busWReq.ready.poke(false.B)
    dut.io.busWResp.valid.poke(false.B)
    dut.io.busWResp.last.poke(false.B)
  }

  private def reserveOneResultTile(dut: MatPostProcessClearProbe): Unit = {
    var guard = 0
    while (!dut.io.ppAllocValid.peek().litToBoolean && guard < 32) {
      dut.clock.step()
      guard += 1
    }
    require(guard < 32, "timed out waiting for post-process capacity")
    dut.io.ppAllocReady.poke(true.B)
    dut.clock.step()
    dut.io.ppAllocReady.poke(false.B)
  }

  private def issueClearWrite(
    dut: MatPostProcessClearProbe,
    baseAddr: BigInt,
    stride: BigInt,
    slot: Int = 0,
    cohortLast: Boolean = true,
    activeMask: BigInt = 1
  ): Unit = {
    dut.io.cmdIn.valid.poke(true.B)
    dut.io.cmdIn.bits.addr.poke(baseAddr.U)
    dut.io.cmdIn.bits.stride.poke(stride.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.clear.poke(true.B)
    dut.io.cmdIn.bits.last.poke(true.B)
    dut.io.cmdIn.bits.slotInCohort.poke(slot.U)
    dut.io.cmdIn.bits.cohortLast.poke(cohortLast.B)
    dut.io.cmdIn.bits.activeMask.poke(activeMask.U)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  private def pokeCmd(
    dut: MatPostProcessClearProbe,
    baseAddr: BigInt,
    stride: BigInt,
    clear: Boolean,
    last: Boolean = false,
    slot: Int = 0,
    cohortLast: Boolean = true,
    activeMask: BigInt = 1
  ): Unit = {
    dut.io.cmdIn.valid.poke(true.B)
    dut.io.cmdIn.bits.addr.poke(baseAddr.U)
    dut.io.cmdIn.bits.stride.poke(stride.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.clear.poke(clear.B)
    dut.io.cmdIn.bits.last.poke(last.B)
    dut.io.cmdIn.bits.slotInCohort.poke(slot.U)
    dut.io.cmdIn.bits.cohortLast.poke(cohortLast.B)
    dut.io.cmdIn.bits.activeMask.poke(activeMask.U)
  }

  private def completeOneStore(dut: MatPostProcessClearProbe): Unit = {
    val transactions = (params.cM * params.cN * 4) /
      (params.busWriteChannel * params.channelWidth)
    for (cycle <- 0 until transactions) {
      dut.io.busWResp.valid.poke(true.B)
      dut.io.busWResp.last.poke((cycle == transactions - 1).B)
      dut.clock.step()
    }
    dut.io.busWResp.valid.poke(false.B)
    dut.io.busWResp.last.poke(false.B)
  }

  private def acceptOneStoreRequests(dut: MatPostProcessClearProbe): Unit = {
    var remaining = (params.cM * params.cN * 4) /
      (params.busWriteChannel * params.channelWidth)
    var guard = 0
    dut.io.busWReq.ready.poke(true.B)
    while (remaining > 0 && guard < 64) {
      if (dut.io.busWReq.valid.peek().litToBoolean) {
        remaining -= 1
      }
      dut.clock.step()
      guard += 1
    }
    require(remaining == 0, "timed out accepting one complete C store")
    dut.io.busWReq.ready.poke(false.B)
  }

  private def driveOneHotResult(dut: MatPostProcessClearProbe, localW: Int, localCo: Int): Unit = {
    dut.io.resultFp32.zipWithIndex.foreach { case (elem, idx) =>
      val row = idx / params.cN
      val col = idx % params.cN
      elem.poke((if (row == localW && col == localCo) fp32One else fp32Zero).U)
    }
    (0 until params.cM by 4).reverse.foreach { rowBase =>
      dut.io.resultRowBase.poke(rowBase.U)
      dut.io.resultValid.poke(true.B)
      dut.clock.step()
    }
    dut.io.resultValid.poke(false.B)
    dut.io.resultFp32.foreach(_.poke(fp32Zero.U))
  }

  private def collectNonZeroWrites(dut: MatPostProcessClearProbe): Seq[(BigInt, BigInt)] = {
    var remain = (params.cM * params.cN * 4) /
      (params.busWriteChannel * params.channelWidth)
    var nonZeros = Vector.empty[(BigInt, BigInt)]
    var idleCycles = 0

    dut.io.busWReq.ready.poke(true.B)

    while (remain > 0) {
      val fire = dut.io.busWReq.valid.peek().litToBoolean &&
        dut.io.busWReq.ready.peek().litToBoolean
      if (fire) {
        for (lane <- 0 until params.busWriteChannel) {
          val baseAddr = dut.io.busWReq.bits.addr(lane).peek().litValue
          val bytes = dut.io.busWReq.bits.data(lane).map(_.peek().litValue.toInt)
          for (wordIdx <- 0 until (params.channelWidth / 4)) {
            val byteBase = wordIdx * 4
            val word =
              (BigInt(bytes(byteBase + 3)) << 24) |
              (BigInt(bytes(byteBase + 2)) << 16) |
              (BigInt(bytes(byteBase + 1)) << 8) |
              BigInt(bytes(byteBase))
            if (word != 0) {
              nonZeros :+= (baseAddr + wordIdx * 4, word)
            }
          }
        }
        remain -= 1
        idleCycles = 0
      } else {
        idleCycles += 1
        require(idleCycles < 32,
          s"timed out waiting for busWReq traffic: remaining=$remain, nonZeros=${nonZeros.size}")
      }
      dut.clock.step()
    }

    nonZeros
  }

  behavior of "MatPostProcess clear writeback"

  it should "write a single onehot result to the expected address for subCo0 tiles" in {
    simulate(new MatPostProcessClearProbe(params)) { dut =>
      initIO(dut)
      issueClearWrite(dut, baseAddr = 0, stride = 64)
      reserveOneResultTile(dut)
      driveOneHotResult(dut, localW = 3, localCo = 7)

      val nonZeros = collectNonZeroWrites(dut)
      nonZeros should have size 1
      nonZeros.head._1 shouldBe 220
      nonZeros.head._2 shouldBe fp32One
    }
  }

  it should "write a single onehot result to the expected address for subCo1 tiles" in {
    simulate(new MatPostProcessClearProbe(params)) { dut =>
      initIO(dut)
      issueClearWrite(dut, baseAddr = 32, stride = 64)
      reserveOneResultTile(dut)
      driveOneHotResult(dut, localW = 3, localCo = 7)

      val nonZeros = collectNonZeroWrites(dut)
      nonZeros should have size 1
      nonZeros.head._1 shouldBe 252
      nonZeros.head._2 shouldBe fp32One
    }
  }

  it should "stall read-modify-write commands only while the same C tile store is pending" in {
    simulate(new MatPostProcessClearProbe(params)) { dut =>
      initIO(dut)

      issueClearWrite(dut, baseAddr = 0, stride = 64)
      reserveOneResultTile(dut)
      driveOneHotResult(dut, localW = 0, localCo = 0)
      acceptOneStoreRequests(dut)

      pokeCmd(dut, baseAddr = 32, stride = 64, clear = false)
      dut.io.cmdIn.ready.expect(true.B)

      pokeCmd(dut, baseAddr = 0, stride = 64, clear = false)
      dut.io.cmdIn.ready.expect(false.B)

      completeOneStore(dut)
      dut.io.cmdIn.ready.expect(true.B)
      dut.io.cmdIn.valid.poke(false.B)
    }
  }

  it should "reserve 32 result blocks before blocking PP allocation" in {
    val prodParams = params.copy(cM = 16)
    simulate(new MatPostProcessClearProbe(prodParams)) { dut =>
      initIO(dut)
      dut.io.ppAllocReady.poke(true.B)

      for (_ <- 0 until 8) {
        dut.io.ppAllocValid.expect(true.B)
        dut.clock.step()
      }
      dut.io.ppAllocValid.expect(false.B)
    }
  }

  it should "drain collector groups without command-major HOL gaps" in {
    simulate(new MatPostProcessClearProbe(params)) { dut =>
      initIO(dut)

      val commandBases = Seq(0, 256, 512, 768)
      commandBases.zipWithIndex.foreach { case (base, slot) =>
        issueClearWrite(dut, baseAddr = base, stride = 64, slot = slot,
          cohortLast = slot == params.countCTile - 1, activeMask = 0xf)
      }
      val resultBlocksPerCommand = params.cM / 4
      (0 until 32 / resultBlocksPerCommand).foreach(_ => reserveOneResultTile(dut))
      dut.io.ppAllocValid.expect(false.B)

      dut.io.busWReq.ready.poke(true.B)
      dut.io.ppAllocReady.poke(true.B)
      var cycle = 0
      var allocationCycles = Vector.empty[Int]
      var port0Addresses = Vector.empty[BigInt]

      def sampleAndStep(): Unit = {
        if (dut.io.ppAllocValid.peek().litToBoolean) {
          allocationCycles :+= cycle
        }
        if (dut.io.busWReq.valid.peek().litToBoolean) {
          port0Addresses :+= dut.io.busWReq.bits.addr(0).peek().litValue
        }
        dut.clock.step()
        cycle += 1
      }

      (0 until params.cM by 4).reverse.foreach { rowBase =>
        for (cSlot <- 0 until params.countCTile) {
          dut.io.resultRowBase.poke(rowBase.U)
          dut.io.resultCSlot.poke(cSlot.U)
          dut.io.resultLastInGroup.poke((cSlot == params.countCTile - 1).B)
          dut.io.resultValid.poke(true.B)
          sampleAndStep()
        }
      }
      dut.io.resultValid.poke(false.B)

      var guard = 0
      while ((allocationCycles.size < params.countCTile ||
        port0Addresses.size < (params.cM / 4) * params.countCTile) && guard < 64) {
        sampleAndStep()
        guard += 1
      }

      allocationCycles should have size params.countCTile
      val blocksReservedPerCommand = resultBlocksPerCommand
      allocationCycles.sliding(2).foreach { pair =>
        pair(1) - pair(0) shouldBe blocksReservedPerCommand
      }

      val expectedPort0Addresses = (0 until params.cM by 4).reverse.flatMap { rowBase =>
        commandBases.map(base => BigInt(base + rowBase * 64))
      }
      port0Addresses shouldBe expectedPort0Addresses
    }
  }

  it should "retire group-major stores and return the final completion" in {
    simulate(new MatPostProcessClearProbe(params)) { dut =>
      initIO(dut)

      val commandBases = Seq(0, 256, 512, 768)
      commandBases.zipWithIndex.foreach { case (base, idx) =>
        pokeCmd(dut, baseAddr = base, stride = 64, clear = true,
          last = idx == commandBases.size - 1, slot = idx,
          cohortLast = idx == commandBases.size - 1, activeMask = 0xf)
        while (!dut.io.cmdIn.ready.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.clock.step()
      }
      dut.io.cmdIn.valid.poke(false.B)
      (0 until params.countCTile).foreach(_ => reserveOneResultTile(dut))

      dut.io.busWReq.ready.poke(true.B)
      var pendingResponse = false
      var pendingLast = false
      var finished = false
      var cycle = 0

      def sampleAndStep(): Unit = {
        dut.io.busWResp.valid.poke(pendingResponse.B)
        dut.io.busWResp.last.poke(pendingLast.B)
        finished ||= dut.io.finish.peek().litToBoolean
        val requestFire = dut.io.busWReq.valid.peek().litToBoolean &&
          dut.io.busWReq.ready.peek().litToBoolean
        val requestLast = requestFire && dut.io.busWReq.bits.last.peek().litToBoolean
        dut.clock.step()
        pendingResponse = requestFire
        pendingLast = requestLast
        cycle += 1
      }

      (0 until params.cM by 4).reverse.foreach { rowBase =>
        for (cSlot <- 0 until params.countCTile) {
          dut.io.resultRowBase.poke(rowBase.U)
          dut.io.resultCSlot.poke(cSlot.U)
          dut.io.resultLastInGroup.poke((cSlot == params.countCTile - 1).B)
          dut.io.resultValid.poke(true.B)
          sampleAndStep()
        }
      }
      dut.io.resultValid.poke(false.B)

      while (!finished && cycle < 128) {
        sampleAndStep()
      }
      finished shouldBe true
    }
  }

  it should "preserve atomic writes and token ownership across backpressure" in {
    val atomicParams = params.copy(cM = 4)
    simulate(new MatPostProcessClearProbe(atomicParams)) { dut =>
      initIO(dut)

      val commandBases = Seq(0x100, 0x200)
      commandBases.zipWithIndex.foreach { case (base, slot) =>
        pokeCmd(dut, baseAddr = base, stride = 64, clear = true,
          last = slot == commandBases.size - 1, slot = slot,
          cohortLast = slot == commandBases.size - 1, activeMask = 0x3)
        while (!dut.io.cmdIn.ready.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.clock.step()
      }
      dut.io.cmdIn.valid.poke(false.B)
      commandBases.foreach(_ => reserveOneResultTile(dut))

      commandBases.indices.foreach { slot =>
        dut.io.resultRowBase.poke(0.U)
        dut.io.resultCSlot.poke(slot.U)
        dut.io.resultLastInGroup.poke((slot == commandBases.size - 1).B)
        dut.io.resultValid.poke(true.B)
        dut.clock.step()
      }
      dut.io.resultValid.poke(false.B)

      var acceptedBases = Vector.empty[BigInt]
      var stalledSnapshot = Option.empty[(Seq[BigInt], Boolean)]
      val readyPattern = Seq(false, false, true, false, true, false, true)
      var cycle = 0
      while (acceptedBases.size < commandBases.size && cycle < 32) {
        val ready = readyPattern(cycle % readyPattern.size)
        dut.io.busWReq.ready.poke(ready.B)
        val valid = dut.io.busWReq.valid.peek().litToBoolean
        val snapshot = (
          dut.io.busWReq.bits.addr.map(_.peek().litValue),
          dut.io.busWReq.bits.last.peek().litToBoolean)
        if (valid && !ready) {
          stalledSnapshot.foreach(_ shouldBe snapshot)
          stalledSnapshot = Some(snapshot)
        } else if (valid && ready) {
          stalledSnapshot.foreach(_ shouldBe snapshot)
          acceptedBases :+= snapshot._1.head
          stalledSnapshot = None
        }
        dut.clock.step()
        cycle += 1
      }
      acceptedBases shouldBe commandBases.map(BigInt(_))

      pokeCmd(dut, baseAddr = commandBases(1), stride = 64, clear = false)
      dut.io.cmdIn.ready.expect(false.B)

      dut.io.busWResp.valid.poke(true.B)
      dut.io.busWResp.last.poke(false.B)
      dut.io.finish.expect(false.B)
      dut.clock.step()
      dut.io.cmdIn.ready.expect(false.B)

      dut.io.busWResp.last.poke(true.B)
      dut.io.finish.expect(true.B)
      dut.clock.step()
      dut.io.busWResp.valid.poke(false.B)
      dut.io.busWResp.last.poke(false.B)
      dut.io.finish.expect(false.B)
      dut.io.cmdIn.ready.expect(true.B)
      dut.io.cmdIn.valid.poke(false.B)
    }
  }

  it should "replay a sparse C0/C2 cohort from consecutive table entries" in {
    val sparseParams = params.copy(cM = 4)
    simulate(new MatPostProcessClearProbe(sparseParams)) { dut =>
      initIO(dut)

      Seq((0, 0x100, false), (2, 0x300, true)).foreach {
        case (slot, base, cohortLast) =>
          pokeCmd(dut, baseAddr = base, stride = 64, clear = true,
            last = cohortLast, slot = slot, cohortLast = cohortLast,
            activeMask = 0x5)
          while (!dut.io.cmdIn.ready.peek().litToBoolean) {
            dut.clock.step()
          }
          dut.clock.step()
      }
      dut.io.cmdIn.valid.poke(false.B)
      (0 until 2).foreach(_ => reserveOneResultTile(dut))

      dut.io.busWReq.ready.poke(true.B)
      var writeAddresses = Vector.empty[BigInt]
      Seq((0, false), (2, true)).foreach { case (slot, lastInGroup) =>
        dut.io.resultRowBase.poke(0.U)
        dut.io.resultCSlot.poke(slot.U)
        dut.io.resultLastInGroup.poke(lastInGroup.B)
        dut.io.resultValid.poke(true.B)
        if (dut.io.busWReq.valid.peek().litToBoolean) {
          writeAddresses :+= dut.io.busWReq.bits.addr(0).peek().litValue
        }
        dut.clock.step()
      }
      dut.io.resultValid.poke(false.B)

      var guard = 0
      while (writeAddresses.size < 2 && guard < 16) {
        if (dut.io.busWReq.valid.peek().litToBoolean) {
          writeAddresses :+= dut.io.busWReq.bits.addr(0).peek().litValue
        }
        dut.clock.step()
        guard += 1
      }
      writeAddresses shouldBe Seq(BigInt(0x100), BigInt(0x300))
    }
  }

  it should "complete a sparse single-slot collector cohort" in {
    simulate(new MatPostProcessClearProbe(params)) { dut =>
      initIO(dut)
      issueClearWrite(dut, baseAddr = 0, stride = 64)
      reserveOneResultTile(dut)

      dut.io.busWReq.ready.poke(true.B)
      var pendingResponse = false
      var pendingLast = false
      var finished = false

      def sampleAndStep(): Unit = {
        dut.io.busWResp.valid.poke(pendingResponse.B)
        dut.io.busWResp.last.poke(pendingLast.B)
        finished ||= dut.io.finish.peek().litToBoolean
        val requestFire = dut.io.busWReq.valid.peek().litToBoolean &&
          dut.io.busWReq.ready.peek().litToBoolean
        val requestLast = requestFire && dut.io.busWReq.bits.last.peek().litToBoolean
        dut.clock.step()
        pendingResponse = requestFire
        pendingLast = requestLast
      }

      (0 until params.cM by 4).reverse.foreach { rowBase =>
        dut.io.resultRowBase.poke(rowBase.U)
        dut.io.resultCSlot.poke(0.U)
        dut.io.resultLastInGroup.poke(true.B)
        dut.io.resultValid.poke(true.B)
        sampleAndStep()
      }
      dut.io.resultValid.poke(false.B)

      var guard = 0
      while (!finished && guard < 64) {
        sampleAndStep()
        guard += 1
      }
      finished shouldBe true
    }
  }

  it should "stream consecutive collector cohorts without cyclic queue backpressure" in {
    simulate(new MatPostProcessClearProbe(params)) { dut =>
      initIO(dut)
      dut.io.ppAllocReady.poke(true.B)
      dut.io.busWReq.ready.poke(true.B)

      val cohortCount = 6
      val commandsPerCohort = params.countCTile
      val commandCount = cohortCount * commandsPerCohort
      val resultBlocks = for {
        cohort <- 0 until cohortCount
        rowBase <- (0 until params.cM by 4).reverse
        cSlot <- 0 until commandsPerCohort
      } yield (cohort, rowBase, cSlot)

      var commandIdx = 0
      var allocationCount = 0
      var resultIdx = 0
      var pendingResponse = false
      var pendingLast = false
      var finished = false
      var writeAddresses = Vector.empty[BigInt]
      var guard = 0

      while (!finished && guard < 1024) {
        dut.io.ppAllocReady.poke((allocationCount < commandCount).B)
        val commandValid = commandIdx < commandCount
        dut.io.cmdIn.valid.poke(commandValid.B)
        if (commandValid) {
          dut.io.cmdIn.bits.addr.poke((commandIdx * 256).U)
          dut.io.cmdIn.bits.stride.poke(64.U)
          dut.io.cmdIn.bits.swizzle.poke(0.U)
          dut.io.cmdIn.bits.clear.poke(true.B)
          dut.io.cmdIn.bits.last.poke((commandIdx == commandCount - 1).B)
          val slot = commandIdx % commandsPerCohort
          dut.io.cmdIn.bits.slotInCohort.poke(slot.U)
          dut.io.cmdIn.bits.cohortLast.poke((slot == commandsPerCohort - 1).B)
          dut.io.cmdIn.bits.activeMask.poke(0xf.U)
        }

        val resultAvailable = resultIdx < resultBlocks.size && {
          val (cohort, _, cSlot) = resultBlocks(resultIdx)
          allocationCount > cohort * commandsPerCohort + cSlot
        }
        dut.io.resultValid.poke(resultAvailable.B)
        if (resultAvailable) {
          val (_, rowBase, cSlot) = resultBlocks(resultIdx)
          dut.io.resultRowBase.poke(rowBase.U)
          dut.io.resultCSlot.poke(cSlot.U)
          dut.io.resultLastInGroup.poke((cSlot == commandsPerCohort - 1).B)
        }

        dut.io.busWResp.valid.poke(pendingResponse.B)
        dut.io.busWResp.last.poke(pendingLast.B)

        val commandFire = commandValid && dut.io.cmdIn.ready.peek().litToBoolean
        val allocationFire = dut.io.ppAllocValid.peek().litToBoolean &&
          dut.io.ppAllocReady.peek().litToBoolean
        val requestFire = dut.io.busWReq.valid.peek().litToBoolean &&
          dut.io.busWReq.ready.peek().litToBoolean
        val requestLast = requestFire && dut.io.busWReq.bits.last.peek().litToBoolean
        if (requestFire) {
          writeAddresses :+= dut.io.busWReq.bits.addr(0).peek().litValue
        }
        finished ||= dut.io.finish.peek().litToBoolean

        dut.clock.step()
        if (commandFire) commandIdx += 1
        if (allocationFire) allocationCount += 1
        if (resultAvailable) resultIdx += 1
        pendingResponse = requestFire
        pendingLast = requestLast
        guard += 1
      }

      commandIdx shouldBe commandCount
      allocationCount shouldBe commandCount
      resultIdx shouldBe resultBlocks.size
      writeAddresses shouldBe resultBlocks.map { case (cohort, rowBase, cSlot) =>
        BigInt((cohort * commandsPerCohort + cSlot) * 256 + rowBase * 64)
      }
      finished shouldBe true
    }
  }

  it should "stream clear and same-address RMW reduction rounds" in {
    val prodParams = params.copy(cM = 16)
    simulate(new MatPostProcessClearProbe(prodParams)) { dut =>
      initIO(dut)
      dut.io.busWReq.ready.poke(true.B)

      val spatialCohorts = 6
      val reductionRounds = 2
      val commandsPerCohort = prodParams.countCTile
      val commandCount = spatialCohorts * reductionRounds * commandsPerCohort
      val resultBlocks = for {
        round <- 0 until reductionRounds
        cohort <- 0 until spatialCohorts
        rowBase <- (0 until prodParams.cM by 4).reverse
        cSlot <- 0 until commandsPerCohort
      } yield (round, cohort, rowBase, cSlot)

      var commandIdx = 0
      var allocationCount = 0
      var resultIdx = 0
      var pendingResponse = false
      var pendingLast = false
      var finished = false
      var guard = 0

      while (!finished && guard < 4096) {
        dut.io.ppAllocReady.poke((allocationCount < commandCount).B)
        val commandValid = commandIdx < commandCount
        dut.io.cmdIn.valid.poke(commandValid.B)
        if (commandValid) {
          val commandsPerRound = spatialCohorts * commandsPerCohort
          val round = commandIdx / commandsPerRound
          val localCommand = commandIdx % commandsPerRound
          dut.io.cmdIn.bits.addr.poke((localCommand * 256).U)
          dut.io.cmdIn.bits.stride.poke(64.U)
          dut.io.cmdIn.bits.swizzle.poke(0.U)
          dut.io.cmdIn.bits.clear.poke((round == 0).B)
          dut.io.cmdIn.bits.last.poke((commandIdx == commandCount - 1).B)
          val slot = commandIdx % commandsPerCohort
          dut.io.cmdIn.bits.slotInCohort.poke(slot.U)
          dut.io.cmdIn.bits.cohortLast.poke((slot == commandsPerCohort - 1).B)
          dut.io.cmdIn.bits.activeMask.poke(0xf.U)
        }

        val resultAvailable = resultIdx < resultBlocks.size && {
          val (round, cohort, _, cSlot) = resultBlocks(resultIdx)
          val command = (round * spatialCohorts + cohort) * commandsPerCohort + cSlot
          allocationCount > command
        }
        dut.io.resultValid.poke(resultAvailable.B)
        if (resultAvailable) {
          val (_, _, rowBase, cSlot) = resultBlocks(resultIdx)
          dut.io.resultRowBase.poke(rowBase.U)
          dut.io.resultCSlot.poke(cSlot.U)
          dut.io.resultLastInGroup.poke((cSlot == commandsPerCohort - 1).B)
        }

        dut.io.busWResp.valid.poke(pendingResponse.B)
        dut.io.busWResp.last.poke(pendingLast.B)

        val commandFire = commandValid && dut.io.cmdIn.ready.peek().litToBoolean
        val allocationFire = dut.io.ppAllocValid.peek().litToBoolean &&
          dut.io.ppAllocReady.peek().litToBoolean
        val requestFire = dut.io.busWReq.valid.peek().litToBoolean &&
          dut.io.busWReq.ready.peek().litToBoolean
        val requestLast = requestFire && dut.io.busWReq.bits.last.peek().litToBoolean
        finished ||= dut.io.finish.peek().litToBoolean

        dut.clock.step()
        if (commandFire) commandIdx += 1
        if (allocationFire) allocationCount += 1
        if (resultAvailable) resultIdx += 1
        pendingResponse = requestFire
        pendingLast = requestLast
        guard += 1
      }

      commandIdx shouldBe commandCount
      allocationCount shouldBe commandCount
      resultIdx shouldBe resultBlocks.size
      finished shouldBe true
    }
  }
}
