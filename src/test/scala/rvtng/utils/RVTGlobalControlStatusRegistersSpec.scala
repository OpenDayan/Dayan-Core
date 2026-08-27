package rvtng.utils

import chisel3._
import chisel3.util._
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.{TensorInst, TensorResp}

class RVTGlobalControlStatusRegistersHarness extends Module {
  RVTIntPlacer.clear()

  val io = IO(new Bundle {
    val issue = Input(Vec(ProduceOutstandingTracker.UnitCount, Bool()))
    val response = Input(Vec(ProduceOutstandingTracker.UnitCount, Bool()))
    val instReq = Flipped(Decoupled(new TensorInst))
    val instResp = Decoupled(new TensorResp)
  })

  val tracker = Module(new ProduceOutstandingTracker)
  val globalCsr = Module(new RVTGlobalControlStatusRegisters(pipelineStages = 0))

  tracker.io.issue := io.issue
  tracker.io.response := io.response
  globalCsr.produceOutstanding := tracker.io.status
  globalCsr.instReq <> io.instReq
  globalCsr.instResp <> io.instResp
}

class RVTGlobalControlStatusRegistersSpec
    extends AnyFlatSpec
    with rvtng.IsolatedChiselSim {
  behavior of "RVTGlobalControlStatusRegisters"

  private def read(
      dut: RVTGlobalControlStatusRegistersHarness,
      address: Int
  ): BigInt = {
    dut.io.instReq.bits.instWord.poke(
      ((BigInt(address) << 13) | (BigInt(1) << 12)).U
    )
    dut.io.instReq.valid.poke(true.B)
    while (!dut.io.instReq.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
    while (!dut.io.instResp.valid.peek().litToBoolean) dut.clock.step()
    val result = dut.io.instResp.bits.data.peek().litValue
    dut.clock.step()
    result
  }

  it should "report per-unit and total produce outstanding counts" in {
    simulate(new RVTGlobalControlStatusRegistersHarness) { dut =>
      dut.io.issue.foreach(_.poke(false.B))
      dut.io.response.foreach(_.poke(false.B))
      dut.io.instReq.valid.poke(false.B)
      dut.io.instReq.bits.poke(0.U.asTypeOf(new TensorInst))
      dut.io.instResp.ready.poke(true.B)
      dut.clock.step()

      dut.io.issue(ProduceOutstandingTracker.Mat).poke(true.B)
      dut.clock.step()
      dut.io.issue.foreach(_.poke(false.B))

      dut.io.issue(ProduceOutstandingTracker.FlexVec).poke(true.B)
      dut.clock.step(2)
      dut.io.issue.foreach(_.poke(false.B))

      dut.io.issue(ProduceOutstandingTracker.Macro).poke(true.B)
      dut.clock.step()
      dut.io.issue.foreach(_.poke(false.B))

      val initial =
        (BigInt(4) << 32) | (BigInt(1) << 24) | (BigInt(2) << 8) | BigInt(1)
      assert(
        read(dut, RVTGlobalControlStatusRegisters.ProduceOutstandingAddress) == initial
      )

      dut.io.response(ProduceOutstandingTracker.Mat).poke(true.B)
      dut.io.response(ProduceOutstandingTracker.FlexVec).poke(true.B)
      dut.clock.step()
      dut.io.response.foreach(_.poke(false.B))

      val updated =
        (BigInt(2) << 32) | (BigInt(1) << 24) | (BigInt(1) << 8)
      assert(
        read(dut, RVTGlobalControlStatusRegisters.ProduceOutstandingAddress) == updated
      )
    }
  }
}
