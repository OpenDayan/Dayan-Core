package rvtng.neovec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecLduBroadcastSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecLdu broadcast paths"

  private val params = VecParams()
  private val wordMask = (BigInt(1) << 32) - 1

  private def packLanes(lanes: Seq[BigInt]): BigInt = {
    require(lanes.length == params.lane32Count)
    lanes.zipWithIndex.foldLeft(BigInt(0)) { case (word, (lane, idx)) =>
      word | ((lane & wordMask) << (idx * 32))
    }
  }

  private def waitFor(dut: VecLdu, cond: => Boolean, clue: String): Unit = {
    var cycles = 0
    while (!cond) {
      assert(cycles < 100, s"timeout waiting for $clue")
      dut.clock.step()
      cycles += 1
    }
  }

  private def initialize(dut: VecLdu): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdIn.bits.req.addr.poke(0.U)
    dut.io.cmdIn.bits.req.swizzleMBS.poke(0.U)
    dut.io.cmdIn.bits.req.sz.poke(0.U)
    dut.io.cmdIn.bits.uramRange.lo.poke(0.U)
    dut.io.cmdIn.bits.uramRange.hi.poke(48.U)
    dut.io.cmdIn.bits.is_alu.poke(false.B)
    dut.io.cmdIn.bits.is_broadcast.poke(false.B)
    dut.io.cmdIn.bits.is_data_broadcast.poke(false.B)
    dut.io.cmdIn.bits.paddingValue.poke(PaddingType.Zero)

    dut.io.aluIn.valid.poke(false.B)
    dut.io.aluIn.bits.foreach(_.poke(0.U))
    dut.io.aluOut.ready.poke(false.B)

    dut.io.uramIf.a.ready.poke(true.B)
    dut.io.uramIf.d.valid.poke(false.B)
    dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

    dut.reset.poke(true.B)
    dut.clock.step(2)
    dut.reset.poke(false.B)
  }

  private def enqueueCommand(
    dut: VecLdu,
    operand: BigInt,
    isDataBroadcast: Boolean
  ): Unit = {
    waitFor(dut, dut.io.cmdIn.ready.peek().litToBoolean, "cmdIn.ready")
    dut.io.cmdIn.bits.req.addr.poke(operand.U)
    dut.io.cmdIn.bits.req.swizzleMBS.poke(0.U)
    dut.io.cmdIn.bits.req.sz.poke(4.U)
    dut.io.cmdIn.bits.uramRange.lo.poke(0.U)
    dut.io.cmdIn.bits.uramRange.hi.poke(48.U)
    dut.io.cmdIn.bits.is_alu.poke(false.B)
    dut.io.cmdIn.bits.is_broadcast.poke(true.B)
    dut.io.cmdIn.bits.is_data_broadcast.poke(isDataBroadcast.B)
    dut.io.cmdIn.bits.paddingValue.poke(PaddingType.Zero)
    dut.io.cmdIn.valid.poke(true.B)
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdIn.bits.uramRange.hi.poke(0.U)
  }

  private def expectRequest(
    dut: VecLdu,
    portValid: Boolean,
    expectedAddress: Option[BigInt] = None
  ): Unit = {
    waitFor(dut, dut.io.uramIf.a.valid.peek().litToBoolean, "URAM request token")
    dut.io.uramIf.a.bits.port(0).valid.expect(portValid.B)
    expectedAddress.foreach { address =>
      dut.io.uramIf.a.bits.port(0).bits.address.expect(address.U)
      dut.io.uramIf.a.bits.port(0).bits.byteEnable.expect("hf".U)
    }
    dut.clock.step()
  }

  private def sendResponse(dut: VecLdu, lanes: Seq[BigInt]): Unit = {
    dut.io.uramIf.d.bits.data.get(0).poke(packLanes(lanes).U)
    dut.io.uramIf.d.valid.poke(true.B)
    waitFor(dut, dut.io.uramIf.d.ready.peek().litToBoolean, "URAM response ready")
    dut.clock.step()
    dut.io.uramIf.d.valid.poke(false.B)
  }

  private def expectBroadcastOutput(dut: VecLdu, value: BigInt): Unit = {
    waitFor(dut, dut.io.aluOut.valid.peek().litToBoolean, "broadcast output")
    dut.io.aluOut.bits.foreach(_.expect((value & wordMask).U))
  }

  it should "keep a 32-bit command operand and preserve address broadcast behavior" in {
    simulate(new VecLdu(params)) { dut =>
      initialize(dut)
      assert(dut.io.cmdIn.bits.req.addr.getWidth == 32)

      val address = BigInt("12340", 16)
      val memoryLanes = Seq.tabulate(params.lane32Count)(idx => BigInt("10203040", 16) + idx)

      enqueueCommand(dut, address, isDataBroadcast = false)
      expectRequest(dut, portValid = true, expectedAddress = Some(address))
      dut.io.aluOut.valid.expect(false.B)

      sendResponse(dut, memoryLanes)
      expectBroadcastOutput(dut, memoryLanes.head)
    }
  }

  it should "send an empty request token and wait for its response before broadcasting saved data" in {
    simulate(new VecLdu(params)) { dut =>
      initialize(dut)
      val immediate = BigInt("deadbeef", 16)
      val unrelatedResponse = Seq.tabulate(params.lane32Count)(idx => BigInt("a5000000", 16) + idx)

      enqueueCommand(dut, immediate, isDataBroadcast = true)
      expectRequest(dut, portValid = false)

      for (_ <- 0 until 3) {
        dut.io.aluOut.valid.expect(false.B)
        dut.clock.step()
      }

      sendResponse(dut, unrelatedResponse)
      expectBroadcastOutput(dut, immediate)
    }
  }

  it should "pair queued data, address, and data broadcasts with responses in order" in {
    simulate(new VecLdu(params)) { dut =>
      initialize(dut)
      val immediateA = BigInt("89abcdef", 16)
      val addressB = BigInt("24680", 16)
      val memoryB = BigInt("b16b00b5", 16)
      val immediateC = BigInt("13579bdf", 16)

      enqueueCommand(dut, immediateA, isDataBroadcast = true)
      expectRequest(dut, portValid = false)
      enqueueCommand(dut, addressB, isDataBroadcast = false)
      expectRequest(dut, portValid = true, expectedAddress = Some(addressB))
      enqueueCommand(dut, immediateC, isDataBroadcast = true)
      expectRequest(dut, portValid = false)

      sendResponse(dut, Seq.fill(params.lane32Count)(BigInt("aaaaaaaa", 16)))
      sendResponse(dut, Seq.tabulate(params.lane32Count)(idx => memoryB + idx))
      sendResponse(dut, Seq.fill(params.lane32Count)(BigInt("cccccccc", 16)))

      dut.io.aluOut.ready.poke(true.B)
      Seq(immediateA, memoryB, immediateC).foreach { expected =>
        expectBroadcastOutput(dut, expected)
        dut.clock.step()
      }
    }
  }

  it should "preserve a full result queue while the ALU input is stalled" in {
    simulate(new VecLdu(params)) { dut =>
      initialize(dut)
      val values = Seq.tabulate(8)(idx => BigInt("80000000", 16) + idx)

      values.foreach { value =>
        enqueueCommand(dut, value, isDataBroadcast = true)
        expectRequest(dut, portValid = false)
      }

      values.foreach { _ =>
        sendResponse(dut, Seq.fill(params.lane32Count)(0))
      }

      dut.io.aluOut.ready.poke(true.B)
      values.foreach { expected =>
        expectBroadcastOutput(dut, expected)
        dut.clock.step()
      }
      dut.io.aluOut.valid.expect(false.B)
    }
  }
}
