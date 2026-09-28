package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import org.scalatest.flatspec.AnyFlatSpec

class MatExecPostProcessFramerHarness(params: MatParams) extends Module {
  val inner = Module(new MatExec(params))
  val post = Module(new MatPostProcess(params, params.c))

  val io = IO(new Bundle {
    val calc = Flipped(Decoupled(new DPACalcCmd(params)))
    val computeValid = Output(Bool())
    val realWriteback = Output(Bool())
    val dummyWriteback = Output(Bool())
    val releaseA = Output(Bool())
    val releaseB = Output(Bool())
    val result = Valid(new MatResultRowBlock(params))
    val cooldown = Output(UInt(8.W))
    val physicalTransmit = Output(Bool())
    val cohortLast = Output(Bool())
    val routeResultToPp = Input(Bool())
    val ppCmd = Flipped(Decoupled(new DPAPostProcessCmd(params)))
    val ppAllocReady = Input(Bool())
    val ppAllocValid = Output(Bool())
    val ppBusWReq = Decoupled(new MatCWriteReq(params))
    val ppBusWResp = Input(new MatCWriteResp)
  })

  inner.io.calc <> io.calc
  inner.io.ldA.valid := false.B
  inner.io.ldA.bits := 0.U.asTypeOf(inner.io.ldA.bits)
  inner.io.ldB.valid := false.B
  inner.io.ldB.bits := 0.U.asTypeOf(inner.io.ldB.bits)
  inner.io.busAReq.ready := true.B
  inner.io.busBReq.ready := true.B
  inner.io.busAScaleReq.ready := true.B
  inner.io.busBScaleReq.ready := true.B
  inner.io.busAResp.valid := false.B
  inner.io.busAResp.bits := 0.U.asTypeOf(inner.io.busAResp.bits)
  inner.io.busBResp.valid := false.B
  inner.io.busBResp.bits := 0.U.asTypeOf(inner.io.busBResp.bits)
  inner.io.busAScaleResp.valid := false.B
  inner.io.busAScaleResp.bits := 0.U.asTypeOf(inner.io.busAScaleResp.bits)
  inner.io.busBScaleResp.valid := false.B
  inner.io.busBScaleResp.bits := 0.U.asTypeOf(inner.io.busBScaleResp.bits)

  io.computeValid := BoringUtils.tapAndRead(inner.matDpa.computeValid)
  io.realWriteback := BoringUtils.tapAndRead(inner.matDpa.realWriteback)
  io.dummyWriteback := BoringUtils.tapAndRead(inner.matDpa.dummyWriteback)
  io.releaseA := inner.io.ldARelease
  io.releaseB := inner.io.ldBRelease
  io.result := inner.io.result
  io.cooldown := BoringUtils.tapAndRead(inner.calcIssue.collectorCooldown).pad(8)
  io.physicalTransmit := BoringUtils.tapAndRead(inner.matDpa.columnsTransmit)
  io.cohortLast := BoringUtils.tapAndRead(inner.matDpa.physicalCohortLast)

  post.io.cmdIn <> io.ppCmd
  post.io.ppAlloc.ready := io.ppAllocReady
  io.ppAllocValid := post.io.ppAlloc.valid
  post.io.result.valid := inner.io.result.valid && io.routeResultToPp
  post.io.result.bits := inner.io.result.bits
  post.io.busRReq.ready := true.B
  post.io.busRResp.valid := false.B
  post.io.busRResp.bits := 0.U.asTypeOf(post.io.busRResp.bits)
  io.ppBusWReq <> post.io.busWReq
  post.io.busWResp := io.ppBusWResp
}

abstract class MatShapeExecPostProcessFramerSpec(cM: Int)
  extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    tcsr = MatTcsrParams(mnkWidth = 8),
    sM = 2,
    sN = 2,
    // Residency capacity is independent of the K1-K5 command sequences below.
    sK = 8,
    cM = cM,
    cN = 8)
  private val physicalBlocksPerCohort = (params.cM / 4) * params.countCTile
  private val drainCycles = (params.cM / 4 - 1) * 4
  private lazy val compiled = compileCached(
    cacheKey = s"neomat-mat-exec-post-process-framer-${cM}x8",
    module = new MatExecPostProcessFramerHarness(params)
  )

  behavior of "MatExec four-phase post-process framer"

  it should "frame K1-K5 and every nonzero slot mask without dummy resource side effects" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    compiled.run("post-process-framer") { dut =>
      dut.io.calc.valid.poke(false.B)
      dut.io.routeResultToPp.poke(false.B)
      dut.io.ppCmd.valid.poke(false.B)
      dut.io.ppCmd.bits.addr.poke(0.U)
      dut.io.ppCmd.bits.stride.poke(32.U)
      dut.io.ppCmd.bits.swizzle.poke(0.U)
      dut.io.ppCmd.bits.clear.poke(true.B)
      dut.io.ppCmd.bits.last.poke(false.B)
      dut.io.ppCmd.bits.slotInCohort.poke(0.U)
      dut.io.ppCmd.bits.cohortLast.poke(true.B)
      dut.io.ppCmd.bits.activeMask.poke(1.U)
      dut.io.ppAllocReady.poke(false.B)
      dut.io.ppBusWReq.ready.poke(true.B)
      dut.io.ppBusWResp.valid.poke(false.B)
      dut.io.ppBusWResp.last.poke(false.B)
      dut.clock.step(8)

      var computeCount = 0
      var realWbCount = 0
      var dummyWbCount = 0
      var releaseACount = 0
      var releaseBCount = 0
      var results = Vector.empty[(Int, Int, Boolean)]
      var physicalBlockCount = 0
      var cohortLastCount = 0
      var ppWrites = Vector.empty[BigInt]
      var ppAllocFireCount = 0
      var ppCmdFireCount = 0

      def sampleStep(): Unit = {
        // Producer releases are delayed until the final spatial SRAM read;
        // sample their pulse on the edge where the producer observes it.
        val releaseABeforeEdge = dut.io.releaseA.peek().litToBoolean
        val releaseBBeforeEdge = dut.io.releaseB.peek().litToBoolean
        val ppWritesBeforeEdge =
          if (dut.io.ppBusWReq.valid.peek().litToBoolean &&
            dut.io.ppBusWReq.ready.peek().litToBoolean) {
            dut.io.ppBusWReq.bits.addr.map(_.peek().litValue)
          } else {
            Seq.empty
          }
        val ppAllocFireBeforeEdge = dut.io.ppAllocValid.peek().litToBoolean &&
          dut.io.ppAllocReady.peek().litToBoolean
        val ppCmdFireBeforeEdge = dut.io.ppCmd.valid.peek().litToBoolean &&
          dut.io.ppCmd.ready.peek().litToBoolean
        dut.clock.step()
        if (dut.io.computeValid.peek().litToBoolean) computeCount += 1
        if (dut.io.realWriteback.peek().litToBoolean) realWbCount += 1
        if (dut.io.dummyWriteback.peek().litToBoolean) dummyWbCount += 1
        if (dut.io.physicalTransmit.peek().litToBoolean) {
          val local = physicalBlockCount % physicalBlocksPerCohort
          val last = dut.io.cohortLast.peek().litToBoolean
          assert(last == (local == physicalBlocksPerCohort - 1),
            s"MatExec physical cohort boundary mismatch at global block $physicalBlockCount")
          if (last) cohortLastCount += 1
          physicalBlockCount += 1
        }
        if (releaseABeforeEdge) releaseACount += 1
        if (releaseBBeforeEdge) releaseBCount += 1
        ppWrites ++= ppWritesBeforeEdge
        if (ppAllocFireBeforeEdge) ppAllocFireCount += 1
        if (ppCmdFireBeforeEdge) ppCmdFireCount += 1
        if (dut.io.result.valid.peek().litToBoolean) {
          results :+= (
            dut.io.result.bits.rowBase.peek().litValue.toInt,
            dut.io.result.bits.cSlot.peek().litValue.toInt,
            dut.io.result.bits.lastInGroup.peek().litToBoolean)
        }
      }

      def issueReal(slot: Int, mask: Int, clear: Boolean, writeback: Boolean): Unit = {
        dut.io.calc.bits.regA.poke(0.U)
        dut.io.calc.bits.regB.poke(0.U)
        dut.io.calc.bits.regC.poke(slot.U)
        dut.io.calc.bits.cSlotMask.poke(mask.U)
        dut.io.calc.bits.releaseA.poke(true.B)
        dut.io.calc.bits.releaseB.poke(true.B)
        dut.io.calc.bits.dataType.poke(NeoMatDataType.bf16)
        dut.io.calc.bits.bf16.poke(true.B)
        dut.io.calc.bits.clear.poke(clear.B)
        dut.io.calc.bits.writeback.poke(writeback.B)
        dut.io.calc.valid.poke(true.B)
        var guard = 0
        while (!dut.io.calc.ready.peek().litToBoolean && guard < 200) {
          sampleStep()
          guard += 1
        }
        assert(guard < 200, s"slot $slot mask 0x${mask.toHexString} never became ready")
        sampleStep()
        dut.io.calc.valid.poke(false.B)
      }

      def reservePpSlot(): Unit = {
        dut.io.ppAllocReady.poke(true.B)
        var guard = 0
        while (!dut.io.ppAllocValid.peek().litToBoolean && guard < 100) {
          sampleStep()
          guard += 1
        }
        assert(guard < 100, "post-process capacity did not become available")
        sampleStep()
        dut.io.ppAllocReady.poke(false.B)
      }

      def issuePpCmd(base: Int, last: Boolean): Unit = {
        dut.io.ppCmd.bits.addr.poke(base.U)
        dut.io.ppCmd.bits.stride.poke(32.U)
        dut.io.ppCmd.bits.swizzle.poke(0.U)
        dut.io.ppCmd.bits.clear.poke(true.B)
        dut.io.ppCmd.bits.last.poke(last.B)
        dut.io.ppCmd.bits.slotInCohort.poke(0.U)
        dut.io.ppCmd.bits.cohortLast.poke(true.B)
        dut.io.ppCmd.bits.activeMask.poke(1.U)
        dut.io.ppCmd.valid.poke(true.B)
        var guard = 0
        while (!dut.io.ppCmd.ready.peek().litToBoolean && guard < 100) {
          sampleStep()
          guard += 1
        }
        assert(guard < 100, "post-process command did not become ready")
        sampleStep()
        dut.io.ppCmd.valid.poke(false.B)
      }

      def runCohort(mask: Int, kRounds: Int, stallAfterFirstFinalReal: Int = 0,
                    stallBeforeFourthFinalReal: Int = 0): Unit = {
        val slots = (0 until 4).filter(slot => (mask & (1 << slot)) != 0)
        val computeStart = computeCount
        val realStart = realWbCount
        val dummyStart = dummyWbCount
        val releaseAStart = releaseACount
        val releaseBStart = releaseBCount
        val resultStart = results.size
        val physicalStart = physicalBlockCount
        val cohortLastStart = cohortLastCount

        for (k <- 0 until kRounds) {
          slots.zipWithIndex.foreach { case (slot, realIdx) =>
            if (k == kRounds - 1 && slot == 3) {
              for (_ <- 0 until stallBeforeFourthFinalReal) sampleStep()
            }
            issueReal(slot, mask, clear = k == 0, writeback = k == kRounds - 1)
            if (k == kRounds - 1 && realIdx == 0) {
              for (_ <- 0 until stallAfterFirstFinalReal) sampleStep()
            }
          }
          // Let trailing dummy phases cross the one-cycle MatExec boundary.
          sampleStep()
        }

        val expectedResults = Integer.bitCount(mask) * (params.cM / 4)
        var guard = 0
        while ((results.size - resultStart < expectedResults ||
          physicalBlockCount - physicalStart < physicalBlocksPerCohort) && guard < 300) {
          sampleStep()
          guard += 1
        }
        assert(guard < 300, s"mask 0x${mask.toHexString} did not drain expected row blocks")
        assert(physicalBlockCount - physicalStart == physicalBlocksPerCohort)
        assert(cohortLastCount - cohortLastStart == 1)
        assert(computeCount - computeStart == Integer.bitCount(mask) * kRounds)
        assert(realWbCount - realStart == Integer.bitCount(mask))
        assert(dummyWbCount - dummyStart == 4 - Integer.bitCount(mask))
        assert(releaseACount - releaseAStart == Integer.bitCount(mask) * kRounds)
        assert(releaseBCount - releaseBStart == Integer.bitCount(mask) * kRounds)

        val expectedOrder = (0 until params.cM by 4).reverse.flatMap { rowBase =>
          slots.map(slot => (rowBase, slot, slot == slots.last))
        }
        assert(results.slice(resultStart, results.size) == expectedOrder,
          s"mask 0x${mask.toHexString} row-block order mismatch")
      }

      runCohort(mask = 0xf, kRounds = 1, stallAfterFirstFinalReal = 20)
      runCohort(mask = 0xf, kRounds = 1, stallBeforeFourthFinalReal = 30)
      (2 to 5).foreach(k => runCohort(mask = 0xf, kRounds = k))
      (1 to 15).foreach(mask => runCohort(mask, kRounds = 3))

      // Boundary regression: admit the second final cohort on the first cycle
      // collectorCooldown reaches zero while the first cohort's metadata and
      // PP traffic are still live.  This catches queue replacement or
      // off-by-one admission bugs hidden by tests that fully drain between
      // cohorts.
      dut.io.cooldown.expect(0.U)
      while (dut.io.result.valid.peek().litToBoolean) {
        sampleStep()
      }
      dut.io.routeResultToPp.poke(true.B)
      val firstPpBase = 0x400
      val secondPpBase = 0x800
      val ppAllocStart = ppAllocFireCount
      val ppCmdStart = ppCmdFireCount
      reservePpSlot()
      reservePpSlot()
      issuePpCmd(firstPpBase, last = false)
      issuePpCmd(secondPpBase, last = true)

      val computeStart = computeCount
      val realStart = realWbCount
      val dummyStart = dummyWbCount
      val releaseAStart = releaseACount
      val releaseBStart = releaseBCount
      val resultStart = results.size
      val physicalStart = physicalBlockCount
      val cohortLastStart = cohortLastCount
      val ppWriteStart = ppWrites.size

      issueReal(slot = 0, mask = 0x1, clear = true, writeback = true)
      for (_ <- 0 until 3) sampleStep()
      dut.io.cooldown.expect(drainCycles.U)

      dut.io.calc.bits.regA.poke(0.U)
      dut.io.calc.bits.regB.poke(0.U)
      dut.io.calc.bits.regC.poke(0.U)
      dut.io.calc.bits.cSlotMask.poke("b0001".U)
      dut.io.calc.bits.releaseA.poke(true.B)
      dut.io.calc.bits.releaseB.poke(true.B)
      dut.io.calc.bits.dataType.poke(NeoMatDataType.bf16)
      dut.io.calc.bits.bf16.poke(true.B)
      dut.io.calc.bits.clear.poke(true.B)
      dut.io.calc.bits.writeback.poke(true.B)
      dut.io.calc.valid.poke(true.B)
      var blockedCycles = 0
      while (!dut.io.calc.ready.peek().litToBoolean && blockedCycles < 100) {
        assert(dut.io.cooldown.peek().litValue > 0,
          "second final cohort stayed blocked after cooldown reached zero")
        sampleStep()
        blockedCycles += 1
      }
      assert(blockedCycles == drainCycles,
        s"second final cohort expected $drainCycles blocked cycles, observed $blockedCycles")
      dut.io.cooldown.expect(0.U)
      sampleStep()
      dut.io.calc.valid.poke(false.B)
      for (_ <- 0 until 3) sampleStep()

      val expectedPhysicalBlocks = physicalBlocksPerCohort * 2
      val expectedRealBlocks = (params.cM / 4) * 2
      val writesPerTile = (params.cM * params.cN * 4) / params.channelWidth
      var guard = 0
      while ((physicalBlockCount - physicalStart < expectedPhysicalBlocks ||
        results.size - resultStart < expectedRealBlocks ||
        ppWrites.size - ppWriteStart < writesPerTile * 2) && guard < 500) {
        sampleStep()
        guard += 1
      }
      assert(guard < 500, "back-to-back final cohorts did not drain through metadata and PP")
      assert(physicalBlockCount - physicalStart == expectedPhysicalBlocks)
      assert(cohortLastCount - cohortLastStart == 2)
      assert(computeCount - computeStart == 2)
      assert(realWbCount - realStart == 2)
      assert(dummyWbCount - dummyStart == 6)
      assert(releaseACount - releaseAStart == 2)
      assert(releaseBCount - releaseBStart == 2)
      assert(ppAllocFireCount - ppAllocStart == 2)
      assert(ppCmdFireCount - ppCmdStart == 2)

      val oneCohortOrder = (0 until params.cM by 4).reverse.map(rowBase => (rowBase, 0, true))
      assert(results.slice(resultStart, results.size) == oneCohortOrder ++ oneCohortOrder,
        "collector metadata did not preserve two back-to-back cohort boundaries")

      val boundaryWrites = ppWrites.slice(ppWriteStart, ppWrites.size)
      val firstExpected = (0 until writesPerTile).map(i => BigInt(firstPpBase + i * 32))
      val secondExpected = (0 until writesPerTile).map(i => BigInt(secondPpBase + i * 32))
      assert(boundaryWrites.sorted == (firstExpected ++ secondExpected).sorted,
        "post-process writes did not preserve both cohort command/address owners")
    }
  }
}

class MatExecPostProcessFramerSpec extends MatShapeExecPostProcessFramerSpec(16)
class Mat4x8PostProcessFramerSpec extends MatShapeExecPostProcessFramerSpec(4)
