package rvtng.top

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util._
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.utils.{RVTIntHandler, RVTIntPlacer}

class RVTNGInterruptIntegrationHarness extends Module {
  RVTIntPlacer.clear()

  val io = IO(new Bundle {
    val instReq = Flipped(Decoupled(new TensorInst))
    val instResp = Decoupled(new TensorResp)
    val interrupt = Output(Bool())
    val executionReqValid = Output(UInt(5.W))
  })

  val dispatch = Module(new RVTNGInstDispatch)
  dispatch.instReq <> io.instReq
  dispatch.instResp <> io.instResp

  dispatch.sbReq.ready := true.B
  dispatch.matReq.ready := true.B
  dispatch.dmaReq.ready := true.B
  dispatch.vecReq.ready := true.B
  dispatch.macroReq.ready := true.B
  dispatch.resourceReq.ready := true.B

  dispatch.sbResp.valid := false.B
  dispatch.sbResp.bits := DontCare
  dispatch.matResp.valid := false.B
  dispatch.matResp.bits := DontCare
  dispatch.dmaResp.valid := false.B
  dispatch.dmaResp.bits := DontCare
  dispatch.vecResp.valid := false.B
  dispatch.vecResp.bits := DontCare
  dispatch.macroResp.valid := false.B
  dispatch.macroResp.bits := DontCare
  dispatch.resourceResp.valid := false.B
  dispatch.resourceResp.bits := DontCare

  io.executionReqValid := Cat(
    dispatch.macroReq.valid,
    dispatch.vecReq.valid,
    dispatch.dmaReq.valid,
    dispatch.matReq.valid,
    dispatch.sbReq.valid
  )

  val intHandler = Module(new RVTIntHandler)
  intHandler.instReq <> dispatch.intReq
  intHandler.instResp <> dispatch.intResp
  io.interrupt := intHandler.interrupt
}

class RVTNGInterruptIntegrationSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "RVTNG interrupt integration"

  private def interruptInst(address: Int, read: Boolean, rd: Int = 0): BigInt =
    BigInt(RVTIntHandler.UnitId) << 23 |
      BigInt(address) << 13 |
      BigInt(if (read) 1 else 0) << 12 |
      BigInt(rd) << 7 |
      0x0b

  private def initialize(dut: RVTNGInterruptIntegrationHarness): Unit = {
    dut.io.instReq.valid.poke(false.B)
    dut.io.instReq.bits.poke(0.U.asTypeOf(new TensorInst))
    dut.io.instResp.ready.poke(true.B)
    dut.clock.step()
  }

  private def send(
      dut: RVTNGInterruptIntegrationHarness,
      instruction: BigInt,
      data: BigInt = 0
  ): Unit = {
    dut.io.instReq.bits.instWord.poke(instruction.U)
    dut.io.instReq.bits.rs1Data.poke(0.U)
    dut.io.instReq.bits.rs2Data.poke(0.U)
    dut.io.instReq.bits.rdData.poke(data.U)
    dut.io.instReq.valid.poke(true.B)
    while (!dut.io.instReq.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
  }

  private def read(
      dut: RVTNGInterruptIntegrationHarness,
      address: Int,
      rd: Int = 0
  ): BigInt = {
    send(dut, interruptInst(address, read = true, rd = rd))
    var cycles = 0
    while (!dut.io.instResp.valid.peek().litToBoolean && cycles < 20) {
      dut.clock.step()
      cycles += 1
    }
    assert(dut.io.instResp.valid.peek().litToBoolean, "interrupt CSR read timed out")
    dut.io.instResp.bits.rd.expect(rd.U)
    val data = dut.io.instResp.bits.data.peek().litValue
    dut.clock.step()
    data
  }

  it should "record illegal instructions and keep them out of execution units" in {
    simulate(new RVTNGInterruptIntegrationHarness) { dut =>
      initialize(dut)

      val illegalInstruction = BigInt("12345678deadbeef", 16)
      send(dut, illegalInstruction)
      dut.io.executionReqValid.expect(0.U)

      var cycles = 0
      while (!dut.io.interrupt.peek().litToBoolean && cycles < 10) {
        dut.clock.step()
        dut.io.executionReqValid.expect(0.U)
        cycles += 1
      }
      dut.io.interrupt.expect(true.B)

      assert(
        read(dut, RVTIntHandler.EarliestBaseAddress, rd = 7) ==
          BigInt("deadbeef", 16)
      )
      assert(read(dut, RVTIntHandler.InterruptCountAddress) == 1)

      send(
        dut,
        interruptInst(RVTIntHandler.ControlAddress, read = false),
        data = 1
      )
      dut.clock.step()
      dut.io.interrupt.expect(false.B)
    }
  }
}
