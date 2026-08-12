/*
 * NeoMat Chisel test metadata
 * Tier: Regression
 * Covers: group-major paired C-read request order, addresses, and sparse masks.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MatPostProcessCReadPairProbe(params: MatParams) extends Module {
  private val transactionCount =
    (params.cM / 4) * ((params.countCTile + 1) / 2)
  private val positionWidth = log2Ceil(transactionCount)
  private val inner = Module(new MatPostProcess(params))

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new DPAPostProcessCmd(params)))
    val busRReq = Decoupled(
      new MatInnerTileReadReq(params, params.log2CountCTile, positionWidth))
  })

  inner.io.cmdIn <> io.cmdIn
  io.busRReq <> inner.io.busRReq
  inner.io.busRResp.valid := false.B
  inner.io.busRResp.bits := 0.U.asTypeOf(inner.io.busRResp.bits)
  inner.io.ppAlloc.ready := false.B
  inner.io.result.valid := false.B
  inner.io.result.bits := 0.U.asTypeOf(inner.io.result.bits)
  inner.io.busWReq.ready := false.B
  inner.io.busWResp := 0.U.asTypeOf(inner.io.busWResp)
}

class MatPostProcessCReadPairSpec
    extends AnyFlatSpec
    with rvtng.IsolatedChiselSim
    with Matchers {
  private val params = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 2,
    sK = 16,
    cM = 16,
    cN = 8,
    cK = 32
  )

  private final case class ObservedReq(
    position: BigInt,
    addr0: BigInt,
    addr1: BigInt,
    portMask: BigInt
  )

  private def initIO(dut: MatPostProcessCReadPairProbe): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdIn.bits.poke(0.U.asTypeOf(dut.io.cmdIn.bits))
    dut.io.busRReq.ready.poke(true.B)
  }

  private def issueCohort(
    dut: MatPostProcessCReadPairProbe,
    activeSlots: Seq[Int],
    activeMask: Int,
    clear: Boolean
  ): Unit = {
    activeSlots.zipWithIndex.foreach { case (slot, idx) =>
      dut.io.cmdIn.valid.poke(true.B)
      dut.io.cmdIn.bits.addr.poke((0x1000 + slot * 0x100).U)
      dut.io.cmdIn.bits.stride.poke(0x40.U)
      dut.io.cmdIn.bits.swizzle.poke(0.U)
      dut.io.cmdIn.bits.clear.poke(clear.B)
      dut.io.cmdIn.bits.last.poke(false.B)
      dut.io.cmdIn.bits.slotInCohort.poke(slot.U)
      dut.io.cmdIn.bits.cohortLast.poke((idx == activeSlots.size - 1).B)
      dut.io.cmdIn.bits.activeMask.poke(activeMask.U)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
    }
    dut.io.cmdIn.valid.poke(false.B)
  }

  private def collectRequests(
    dut: MatPostProcessCReadPairProbe,
    count: Int
  ): Seq[ObservedReq] = {
    var requests = Vector.empty[ObservedReq]
    var guard = 0
    while (requests.size < count && guard < 64) {
      if (dut.io.busRReq.valid.peek().litToBoolean) {
        requests :+= ObservedReq(
          dut.io.busRReq.bits.position.peek().litValue,
          dut.io.busRReq.bits.addr.peek().litValue,
          dut.io.busRReq.bits.addr1.peek().litValue,
          dut.io.busRReq.bits.portMask.peek().litValue
        )
      }
      dut.clock.step()
      guard += 1
    }
    requests should have size count
    requests
  }

  behavior of "MatPostProcess paired C reads"

  it should "issue a full cohort in G3-to-G0 pair-major order" in {
    simulate(new MatPostProcessCReadPairProbe(params)) { dut =>
      initIO(dut)
      issueCohort(dut, activeSlots = Seq(0, 1, 2, 3),
        activeMask = 0xf, clear = false)

      val requests = collectRequests(dut, count = 8)
      val expected = for {
        (rowBase, groupPos) <- Seq(12, 8, 4, 0).zipWithIndex
        pair <- 0 until 2
      } yield ObservedReq(
        position = groupPos * 2 + pair,
        addr0 = 0x1000 + pair * 0x200 + rowBase * 0x40,
        addr1 = 0x1100 + pair * 0x200 + rowBase * 0x40,
        portMask = 0xff
      )
      requests shouldBe expected
    }
  }

  it should "preserve sparse C0/C2 cohorts as low-half-only pair requests" in {
    simulate(new MatPostProcessCReadPairProbe(params)) { dut =>
      initIO(dut)
      issueCohort(dut, activeSlots = Seq(0, 2),
        activeMask = 0x5, clear = false)

      val requests = collectRequests(dut, count = 8)
      requests.map(_.position) shouldBe (0 until 8).map(BigInt(_))
      requests.map(_.portMask).distinct shouldBe Seq(BigInt(0x0f))
      requests.zipWithIndex.foreach { case (req, idx) =>
        val rowBase = Seq(12, 8, 4, 0)(idx / 2)
        val slot = (idx % 2) * 2
        req.addr0 shouldBe BigInt(0x1000 + slot * 0x100 + rowBase * 0x40)
      }
    }
  }

  Seq(
    (Seq(0), 0x1, 4),
    (Seq(0, 1), 0x3, 4),
    (Seq(0, 1, 2), 0x7, 8)
  ).foreach { case (slots, mask, requestCount) =>
    it should s"handle a ${slots.size}-slot active cohort" in {
      simulate(new MatPostProcessCReadPairProbe(params)) { dut =>
        initIO(dut)
        issueCohort(dut, activeSlots = slots, activeMask = mask, clear = false)
        collectRequests(dut, requestCount)
      }
    }
  }

  it should "skip all C reads for a clear cohort" in {
    simulate(new MatPostProcessCReadPairProbe(params)) { dut =>
      initIO(dut)
      issueCohort(dut, activeSlots = Seq(0, 1, 2, 3),
        activeMask = 0xf, clear = true)
      for (_ <- 0 until 16) {
        dut.io.busRReq.valid.expect(false.B)
        dut.clock.step()
      }
    }
  }
}
