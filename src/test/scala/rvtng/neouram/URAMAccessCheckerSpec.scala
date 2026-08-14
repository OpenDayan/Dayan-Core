package rvtng.neouram

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util._
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.{TensorInst, TensorResp}
import rvtng.utils.{Context, RVTIntHandler, RVTIntPlacer}

class URAMAccessCheckerHarness(params: URAMChannelParms) extends Module {
  RVTIntPlacer.clear()

  val io = IO(new Bundle {
    val in = Flipped(new URAMIf(params))
    val out = new URAMIf(params)
    val context = Input(new Context)
    val intReq = Flipped(Decoupled(new TensorInst))
    val intResp = Decoupled(new TensorResp)
    val interrupt = Output(Bool())
  })

  private val checker = Module(new URAMAccessChecker(params, "test_uram"))
  checker.io.in <> io.in
  io.out <> checker.io.out
  checker.io.context := io.context

  private val handler = Module(new RVTIntHandler(pipelineStages = 0))
  handler.instReq <> io.intReq
  io.intResp <> handler.instResp
  io.interrupt := handler.interrupt
}

class URAMAccessCheckerSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = URAMChannelParms(
    portCount = 2,
    portBytes = 64,
    readable = true,
    writeable = true,
    idWidth = 4
  )

  private def initialize(dut: URAMAccessCheckerHarness): Unit = {
    dut.io.in.a.valid.poke(false.B)
    dut.io.in.a.bits.id.poke(0.U)
    dut.io.in.a.bits.port.foreach { port =>
      port.valid.poke(false.B)
      port.bits.address.poke(0.U)
      port.bits.byteEnable.poke(0.U)
      port.bits.writeEnable.get.poke(false.B)
      port.bits.data.get.poke(0.U)
    }
    dut.io.out.a.ready.poke(false.B)
    dut.io.out.d.valid.poke(false.B)
    dut.io.out.d.bits.id.poke(0.U)
    dut.io.out.d.bits.data.get.foreach(_.poke(0.U))
    dut.io.in.d.ready.poke(false.B)
    dut.io.intReq.valid.poke(false.B)
    dut.io.intReq.bits.poke(0.U.asTypeOf(new TensorInst))
    dut.io.intResp.ready.poke(true.B)

    dut.io.context.uramLo.poke(4.U)
    dut.io.context.uramHi.poke(8.U)
    Seq(
      dut.io.context.lsuTMap,
      dut.io.context.matTMap,
      dut.io.context.vecTMap,
      dut.io.context.macroTMap
    ).foreach { tMap =>
      tMap.tcsrCnt.poke(0.U)
      tMap.tcsrBase.poke(0.U)
    }
  }

  private def driveRequest(
      dut: URAMAccessCheckerHarness,
      addresses: Seq[BigInt],
      portValids: Seq[Boolean] = Seq(true, true)
  ): Unit = {
    require(addresses.size == params.portCount)
    require(portValids.size == params.portCount)

    dut.io.in.a.valid.poke(true.B)
    dut.io.in.a.bits.id.poke(7.U)
    dut.io.in.a.bits.port.zipWithIndex.foreach { case (port, index) =>
      port.valid.poke(portValids(index).B)
      port.bits.address.poke(addresses(index).U)
      port.bits.byteEnable.poke(((BigInt(1) << params.portBytes) - 1).U)
      port.bits.writeEnable.get.poke(true.B)
      port.bits.data.get.poke((0x100 + index).U)
    }
  }

  private def interruptInstruction(address: Int, read: Boolean, rd: Int = 0): BigInt =
    BigInt(address) << 13 |
      BigInt(if (read) 1 else 0) << 12 |
      BigInt(rd) << 7

  private def readInterruptRecord(
      dut: URAMAccessCheckerHarness,
      address: Int
  ): BigInt = {
    dut.io.intReq.valid.poke(true.B)
    dut.io.intReq.bits.instWord.poke(interruptInstruction(address, read = true).U)
    while (!dut.io.intReq.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.intReq.valid.poke(false.B)
    while (!dut.io.intResp.valid.peek().litToBoolean) {
      dut.clock.step()
    }
    val result = dut.io.intResp.bits.data.peek().litValue
    dut.clock.step()
    result
  }

  private def interruptRecord(sourceId: Int, address: BigInt): BigInt =
    BigInt(sourceId) << RVTIntHandler.InfoWidth | address

  behavior of "URAMAccessChecker"

  it should "pass legal requests and the D channel without changing timing" in {
    simulate(new URAMAccessCheckerHarness(params)) { dut =>
      initialize(dut)
      val address0 = BigInt(4) << 15
      val address1 = (BigInt(5) << 15) + params.portBytes
      driveRequest(dut, Seq(address0, address1))

      dut.io.out.a.ready.poke(true.B)
      dut.io.in.a.ready.expect(true.B)
      dut.io.out.a.valid.expect(true.B)
      dut.io.out.a.bits.id.expect(7.U)
      dut.io.out.a.bits.port(0).bits.byteEnable.expect(((BigInt(1) << params.portBytes) - 1).U)
      dut.io.out.a.bits.port(1).bits.byteEnable.expect(((BigInt(1) << params.portBytes) - 1).U)
      dut.clock.step()
      dut.io.interrupt.expect(false.B)

      dut.io.in.a.valid.poke(false.B)
      dut.io.out.d.valid.poke(true.B)
      dut.io.out.d.bits.id.poke(9.U)
      dut.io.out.d.bits.data.get(0).poke(0x1234.U)
      dut.io.in.d.ready.poke(true.B)
      dut.io.out.d.ready.expect(true.B)
      dut.io.in.d.valid.expect(true.B)
      dut.io.in.d.bits.id.expect(9.U)
      dut.io.in.d.bits.data.get(0).expect(0x1234.U)
    }
  }

  it should "mask and report an out-of-range request only when it fires" in {
    simulate(new URAMAccessCheckerHarness(params)) { dut =>
      initialize(dut)
      val legalAddress = BigInt(4) << 15
      val badAddress = BigInt(8) << 15
      driveRequest(dut, Seq(legalAddress, badAddress))

      dut.io.out.a.ready.poke(false.B)
      dut.io.out.a.valid.expect(true.B)
      dut.io.out.a.bits.port.foreach(_.bits.byteEnable.expect(0.U))
      dut.io.interrupt.expect(false.B)

      dut.io.out.a.ready.poke(true.B)
      dut.io.in.a.ready.expect(true.B)
      dut.io.out.a.bits.port.foreach(_.bits.byteEnable.expect(0.U))
      dut.clock.step()
      dut.io.in.a.valid.poke(false.B)

      dut.io.interrupt.expect(true.B)
      assert(
        readInterruptRecord(dut, RVTIntHandler.EarliestBaseAddress) ==
          interruptRecord(sourceId = 0, badAddress)
      )
    }
  }

  it should "mask and independently report alignment and range errors" in {
    simulate(new URAMAccessCheckerHarness(params)) { dut =>
      initialize(dut)
      val badAddress = (BigInt(9) << 15) + 32
      val legalAddress = BigInt(5) << 15
      driveRequest(dut, Seq(badAddress, legalAddress))
      dut.io.out.a.ready.poke(true.B)

      dut.io.out.a.bits.port.foreach(_.bits.byteEnable.expect(0.U))
      dut.clock.step()
      dut.io.in.a.valid.poke(false.B)

      dut.io.interrupt.expect(true.B)
      assert(
        readInterruptRecord(dut, RVTIntHandler.EarliestBaseAddress) ==
          interruptRecord(sourceId = 0, badAddress)
      )
      assert(
        readInterruptRecord(dut, RVTIntHandler.InterruptCountAddress) == 2
      )
    }
  }

  it should "ignore inactive ports during checks" in {
    simulate(new URAMAccessCheckerHarness(params)) { dut =>
      initialize(dut)
      val legalAddress = BigInt(6) << 15
      val inactiveBadAddress = (BigInt(12) << 15) + 1
      driveRequest(
        dut,
        Seq(legalAddress, inactiveBadAddress),
        portValids = Seq(true, false)
      )
      dut.io.out.a.ready.poke(true.B)

      dut.io.out.a.bits.port(0).bits.byteEnable.expect(((BigInt(1) << params.portBytes) - 1).U)
      dut.clock.step()
      dut.io.interrupt.expect(false.B)
    }
  }
}
