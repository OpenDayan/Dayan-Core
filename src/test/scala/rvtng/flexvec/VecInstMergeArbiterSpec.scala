package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecInstMergeArbiterSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecInstMergeArbiter"

  private val portCount = 4
  private val params = VecParams(
    maxInstCount = 16,
    maxThreadCount = portCount,
    maxVecGroup = 1,
    maxVecSubCore = 4
  )

  private def clearInputs(dut: VecInstMergeArbiter): Unit = {
    for (i <- 0 until portCount) {
      dut.io.in(i).valid.poke(false.B)
      dut.io.in(i).bits.ptr.poke(0.U)
    }
    dut.io.out.ready.poke(true.B)
  }

  private def driveBatch(dut: VecInstMergeArbiter, requests: Seq[Option[Int]]): Unit = {
    require(requests.length == portCount)
    requests.zipWithIndex.foreach {
      case (Some(ptr), i) =>
        dut.io.in(i).valid.poke(true.B)
        dut.io.in(i).bits.ptr.poke(ptr.U)
      case (None, i) =>
        dut.io.in(i).valid.poke(false.B)
        dut.io.in(i).bits.ptr.poke(0.U)
    }
  }

  private def expectReady(dut: VecInstMergeArbiter, value: Boolean): Unit = {
    for (i <- 0 until portCount) {
      dut.io.in(i).ready.expect(value.B)
    }
  }

  private def expectOutput(
    dut: VecInstMergeArbiter,
    ptr: Int,
    sources: Set[Int]
  ): Unit = {
    dut.io.out.valid.expect(true.B)
    dut.io.out.bits.ptr.expect(ptr.U)
    for (i <- 0 until params.totalThreadCount) {
      dut.io.out.bits.dst(i).expect(sources.contains(i).B)
    }
  }

  it should "merge all valid inputs with the same pointer into one output" in {
    simulate(new VecInstMergeArbiter(params, portCount)) { dut =>
      clearInputs(dut)
      dut.io.out.valid.expect(false.B)

      driveBatch(dut, Seq(Some(5), None, Some(5), Some(5)))
      dut.io.in(0).ready.expect(true.B)
      dut.io.in(2).ready.expect(true.B)
      dut.io.in(3).ready.expect(true.B)
      dut.clock.step()
      clearInputs(dut)

      expectOutput(dut, ptr = 5, sources = Set(0, 2, 3))
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "emit one output for each distinct pointer without dropping held inputs" in {
    simulate(new VecInstMergeArbiter(params, portCount)) { dut =>
      clearInputs(dut)

      driveBatch(dut, Seq(Some(3), Some(7), Some(3), Some(9)))
      dut.io.in(0).ready.expect(false.B)
      dut.io.in(1).ready.expect(true.B)
      dut.io.in(2).ready.expect(false.B)
      dut.io.in(3).ready.expect(false.B)
      dut.clock.step()

      expectOutput(dut, ptr = 7, sources = Set(1))
      driveBatch(dut, Seq(Some(3), None, Some(3), Some(9)))
      dut.io.in(0).ready.expect(true.B)
      dut.io.in(2).ready.expect(true.B)
      dut.io.in(3).ready.expect(false.B)
      dut.clock.step()

      expectOutput(dut, ptr = 3, sources = Set(0, 2))
      driveBatch(dut, Seq(None, None, None, Some(9)))
      dut.io.in(3).ready.expect(true.B)
      dut.clock.step()

      expectOutput(dut, ptr = 9, sources = Set(3))
      clearInputs(dut)
      dut.clock.step()

      dut.io.out.valid.expect(false.B)
    }
  }

  it should "backpressure unmatched inputs while its output buffer is full" in {
    simulate(new VecInstMergeArbiter(params, portCount)) { dut =>
      clearInputs(dut)

      driveBatch(dut, Seq(Some(1), None, None, None))
      dut.io.out.ready.poke(false.B)
      dut.io.in(0).ready.expect(true.B)
      dut.clock.step()

      driveBatch(dut, Seq(None, Some(2), Some(8), None))
      expectReady(dut, value = false)
      expectOutput(dut, ptr = 1, sources = Set(0))
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      expectOutput(dut, ptr = 2, sources = Set(1))
      driveBatch(dut, Seq(None, None, Some(8), None))
      dut.io.in(2).ready.expect(true.B)
      dut.clock.step()

      expectOutput(dut, ptr = 8, sources = Set(2))
      clearInputs(dut)
      dut.clock.step()

      dut.io.out.valid.expect(false.B)
    }
  }

  it should "accept a different pointer every cycle without an output bubble" in {
    simulate(new VecInstMergeArbiter(params, portCount)) { dut =>
      clearInputs(dut)

      driveBatch(dut, Seq(Some(4), None, None, None))
      dut.clock.step()

      driveBatch(dut, Seq(None, Some(6), None, Some(6)))
      expectOutput(dut, ptr = 4, sources = Set(0))
      dut.io.in(1).ready.expect(true.B)
      dut.io.in(3).ready.expect(true.B)
      dut.clock.step()
      clearInputs(dut)

      expectOutput(dut, ptr = 6, sources = Set(1, 3))
    }
  }
}
