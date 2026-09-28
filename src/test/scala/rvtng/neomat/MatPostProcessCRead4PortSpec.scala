/*
 * NeoMat Chisel test metadata
 * Tier: Regression
 * Covers: group-major four-port C-read request order, addresses, and sparse slots.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MatPostProcessCRead4PortProbe(params: MatParams) extends Module {
  private val transactionCount =
    (params.cM / 4) * params.countCTile
  private val inner = Module(new MatPostProcess(params, params.c))

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new DPAPostProcessCmd(params)))
    val busRReq = Decoupled(new MatCReadReq(params, params.c))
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

class MatPostProcessCRead4PortSpec
    extends AnyFlatSpec
    with rvtng.IsolatedChiselSim
    with Matchers {
  private val params = MatParams(
    tcsr = MatTcsrParams(),
    sM = 2,
    sN = 2,
    sK = 16,
    cM = 16,
    cN = 8)

  private final case class ObservedReq(
    position: BigInt,
    addr: BigInt
  )

  private def initIO(dut: MatPostProcessCRead4PortProbe): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdIn.bits.poke(0.U.asTypeOf(dut.io.cmdIn.bits))
    dut.io.busRReq.ready.poke(true.B)
  }

  private def issueCohort(
    dut: MatPostProcessCRead4PortProbe,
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
    dut: MatPostProcessCRead4PortProbe,
    count: Int
  ): Seq[ObservedReq] = {
    var requests = Vector.empty[ObservedReq]
    var guard = 0
    while (requests.size < count && guard < 64) {
      if (dut.io.busRReq.valid.peek().litToBoolean) {
        requests :+= ObservedReq(
          dut.io.busRReq.bits.position.peek().litValue,
          dut.io.busRReq.bits.addr.peek().litValue
        )
      }
      dut.clock.step()
      guard += 1
    }
    requests should have size count
    requests
  }

  behavior of "MatPostProcess four-port C reads"

  it should "admit adjacent full-word C tiles while blocking a same-tile RMW" in {
    simulate(new MatPostProcessCRead4PortProbe(params.copy(cM = 4, cN = 8))) { dut =>
      initIO(dut)
      dut.io.cmdIn.bits.stride.poke(0x200.U)
      dut.io.cmdIn.bits.activeMask.poke(1.U)
      dut.io.cmdIn.bits.cohortLast.poke(true.B)
      dut.io.cmdIn.bits.addr.poke(0x1000.U)
      dut.io.cmdIn.bits.clear.poke(true.B)
      dut.io.cmdIn.valid.poke(true.B)
      dut.io.cmdIn.ready.expect(true.B)
      dut.clock.step()

      dut.io.cmdIn.bits.addr.poke(0x1020.U)
      dut.io.cmdIn.bits.clear.poke(false.B)
      dut.io.cmdIn.ready.expect(true.B)
      dut.clock.step()

      dut.io.cmdIn.bits.addr.poke(0x1000.U)
      dut.io.cmdIn.ready.expect(false.B)
      dut.clock.step(3)
      dut.io.cmdIn.ready.expect(false.B)
      dut.io.cmdIn.valid.poke(false.B)
    }
  }

  it should "issue a full cohort in G3-to-G0 slot-major order" in {
    simulate(new MatPostProcessCRead4PortProbe(params)) { dut =>
      initIO(dut)
      issueCohort(dut, activeSlots = Seq(0, 1, 2, 3),
        activeMask = 0xf, clear = false)

      val requests = collectRequests(dut, count = 16)
      val expected = for {
        (rowBase, groupPos) <- Seq(12, 8, 4, 0).zipWithIndex
        slot <- 0 until 4
      } yield ObservedReq(
        position = groupPos * 4 + slot,
        addr = 0x1000 + slot * 0x100 + rowBase * 0x40
      )
      requests shouldBe expected
    }
  }

  it should "preserve sparse C0/C2 cohorts without issuing inactive slots" in {
    simulate(new MatPostProcessCRead4PortProbe(params)) { dut =>
      initIO(dut)
      issueCohort(dut, activeSlots = Seq(0, 2),
        activeMask = 0x5, clear = false)

      val requests = collectRequests(dut, count = 8)
      requests.map(_.position) shouldBe Seq(0, 2, 4, 6, 8, 10, 12, 14).map(BigInt(_))
      requests.zipWithIndex.foreach { case (req, idx) =>
        val rowBase = Seq(12, 8, 4, 0)(idx / 2)
        val slot = (idx % 2) * 2
        req.addr shouldBe BigInt(0x1000 + slot * 0x100 + rowBase * 0x40)
      }
    }
  }

  Seq(
    (Seq(0), 0x1, 4),
    (Seq(0, 1), 0x3, 8),
    (Seq(0, 1, 2), 0x7, 12)
  ).foreach { case (slots, mask, requestCount) =>
    it should s"handle a ${slots.size}-slot active cohort" in {
      simulate(new MatPostProcessCRead4PortProbe(params)) { dut =>
        initIO(dut)
        issueCohort(dut, activeSlots = slots, activeMask = mask, clear = false)
        collectRequests(dut, requestCount)
      }
    }
  }

  it should "skip all C reads for a clear cohort" in {
    simulate(new MatPostProcessCRead4PortProbe(params)) { dut =>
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
