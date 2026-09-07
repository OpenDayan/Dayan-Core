package rvtng.top

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.utils.{Context, RVTIntHandler, RVTIntPlacer}

class RVTNGInstDispatchSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "RVTNGInstDispatch"

  private def tcsrInst(unit: Int, addr: Int = 0, read: Boolean = false): BigInt =
    BigInt(unit) << 23 |
      BigInt(addr) << 13 |
      BigInt(if (read) 1 else 0) << 12 |
      0x0b

  private def vecInst: BigInt =
    BigInt(2) << 27 | 0x0b

  private def macroInst: BigInt =
    0x3f

  private def contextInst(read: Boolean, rd: Int = 0): BigInt =
    BigInt(Context.address) << 13 |
      BigInt(if (read) 1 else 0) << 12 |
      BigInt(rd) << 7 |
      0x0b

  private def interruptInst(addr: Int, read: Boolean = false, rd: Int = 0): BigInt =
    BigInt(RVTIntHandler.UnitId) << 23 |
      BigInt(addr) << 13 |
      BigInt(if (read) 1 else 0) << 12 |
      BigInt(rd) << 7 |
      0x0b

  private def dmaInst(gatherTable: Boolean, scatterTable: Boolean): BigInt =
    (BigInt(4) << 25) |
      (BigInt(if (gatherTable) 1 else 0) << 23) |
      (BigInt(if (scatterTable) 1 else 0) << 14) |
      0x0b

  private def clearInputs(dut: RVTNGInstDispatch): Unit = {
    dut.instReq.valid.poke(false.B)
    dut.instReq.bits.instWord.poke(0.U)
    dut.instReq.bits.rs1Data.poke(0.U)
    dut.instReq.bits.rs2Data.poke(0.U)
    dut.instReq.bits.rdData.poke(0.U)

    dut.sbReq.ready.poke(true.B)
    dut.matReq.ready.poke(true.B)
    dut.dmaReq.ready.poke(true.B)
    dut.vecReq.ready.poke(true.B)
    dut.macroReq.ready.poke(true.B)
    dut.intReq.ready.poke(true.B)
    dut.resourceReq.ready.poke(true.B)

    dut.sbResp.valid.poke(false.B)
    dut.sbResp.bits.data.poke(0.U)
    dut.sbResp.bits.rd.poke(0.U)
    dut.matResp.valid.poke(false.B)
    dut.matResp.bits.data.poke(0.U)
    dut.matResp.bits.rd.poke(0.U)
    dut.dmaResp.valid.poke(false.B)
    dut.dmaResp.bits.data.poke(0.U)
    dut.dmaResp.bits.rd.poke(0.U)
    dut.vecResp.valid.poke(false.B)
    dut.vecResp.bits.data.poke(0.U)
    dut.vecResp.bits.rd.poke(0.U)
    dut.macroResp.valid.poke(false.B)
    dut.macroResp.bits.data.poke(0.U)
    dut.macroResp.bits.rd.poke(0.U)
    dut.intResp.valid.poke(false.B)
    dut.intResp.bits.data.poke(0.U)
    dut.intResp.bits.rd.poke(0.U)
    dut.resourceResp.valid.poke(false.B)
    dut.resourceResp.bits.data.poke(0.U)
    dut.resourceResp.bits.rd.poke(0.U)
    dut.instResp.ready.poke(true.B)
  }

  private def drive(dut: RVTNGInstDispatch, raw: BigInt): Unit = {
    dut.instReq.valid.poke(true.B)
    dut.instReq.bits.instWord.poke(raw.U)
    dut.clock.step()
  }

  it should "route Vec instructions separately from Macro instructions" in {
    simulate(new RVTNGInstDispatch) { dut =>
      clearInputs(dut)

      drive(dut, vecInst)
      dut.vecReq.valid.expect(true.B)
      dut.macroReq.valid.expect(false.B)
      dut.matReq.valid.expect(false.B)

      drive(dut, tcsrInst(unit = 3))
      dut.vecReq.valid.expect(true.B)
      dut.macroReq.valid.expect(false.B)

      drive(dut, macroInst)
      dut.macroReq.valid.expect(true.B)
      dut.vecReq.valid.expect(false.B)

      drive(dut, tcsrInst(unit = 4))
      dut.macroReq.valid.expect(true.B)
      dut.vecReq.valid.expect(false.B)
    }
  }

  it should "route every gather and scatter table encoding" in {
    simulate(new RVTNGInstDispatch) { dut =>
      clearInputs(dut)

      for (gatherTable <- Seq(false, true); scatterTable <- Seq(false, true)) {
        drive(dut, dmaInst(gatherTable, scatterTable))
        dut.dmaReq.valid.expect(true.B)
        val instruction = dut.dmaReq.bits.instWord.peek().litValue
        assert(instruction.testBit(23) == gatherTable)
        assert(instruction.testBit(14) == scatterTable)
      }
    }
  }

  it should "route Resource TCSRs without aliasing ordinary Produce or execution-unit CSRs" in {
    simulate(new RVTNGInstDispatch) { dut =>
      clearInputs(dut)
      for (address <- Seq(0x011) ++ (0x020 to 0x02f) ++ (0x030 to 0x037);
           read <- Seq(false, true)) {
        drive(dut, tcsrInst(unit = 0, addr = address, read = read))
        dut.resourceReq.valid.expect(true.B)
        dut.sbReq.valid.expect(false.B)
        dut.matReq.valid.expect(false.B)
        dut.dmaReq.valid.expect(false.B)
        dut.vecReq.valid.expect(false.B)
        dut.macroReq.valid.expect(false.B)
      }
    }
  }

  it should "register and discard fired illegal instructions" in {
    simulate({
      val dut = new RVTNGInstDispatch
      assert(RVTIntPlacer.placed.contains("instruction_decode_error"))
      dut
    }) { dut =>
      clearInputs(dut)

      val illegalInstruction = BigInt("12345678deadbeef", 16)
      drive(dut, illegalInstruction)
      dut.instReq.valid.poke(false.B)

      dut.sbReq.valid.expect(false.B)
      dut.matReq.valid.expect(false.B)
      dut.dmaReq.valid.expect(false.B)
      dut.vecReq.valid.expect(false.B)
      dut.macroReq.valid.expect(false.B)
      dut.intReq.valid.expect(false.B)

      dut.clock.step()

      drive(dut, interruptInst(RVTIntHandler.ControlAddress, read = true))
      dut.intReq.valid.expect(true.B)
    }
  }

  it should "atomically broadcast Context writes and answer Context reads locally" in {
    simulate(new RVTNGInstDispatch) { dut =>
      clearInputs(dut)

      val contextData = BigInt("3210fedcba9876", 16)
      dut.macroReq.ready.poke(false.B)
      dut.instReq.valid.poke(true.B)
      dut.instReq.bits.instWord.poke(contextInst(read = false).U)
      dut.instReq.bits.rdData.poke(contextData.U)
      dut.clock.step()
      dut.instReq.valid.poke(false.B)

      dut.matReq.valid.expect(false.B)
      dut.dmaReq.valid.expect(false.B)
      dut.vecReq.valid.expect(false.B)
      dut.macroReq.valid.expect(true.B)

      dut.clock.step(2)
      dut.matReq.valid.expect(false.B)
      dut.dmaReq.valid.expect(false.B)
      dut.vecReq.valid.expect(false.B)

      dut.macroReq.ready.poke(true.B)
      dut.matReq.valid.expect(true.B)
      dut.dmaReq.valid.expect(true.B)
      dut.vecReq.valid.expect(true.B)
      dut.macroReq.valid.expect(true.B)
      dut.clock.step()

      dut.instReq.valid.poke(true.B)
      dut.instReq.bits.instWord.poke(contextInst(read = true, rd = 9).U)
      dut.instReq.bits.rdData.poke(0.U)
      dut.clock.step()
      dut.instReq.valid.poke(false.B)

      dut.matReq.valid.expect(false.B)
      dut.dmaReq.valid.expect(false.B)
      dut.vecReq.valid.expect(false.B)
      dut.macroReq.valid.expect(false.B)

      var cycles = 0
      while (!dut.instResp.valid.peek().litToBoolean && cycles < 10) {
        dut.clock.step()
        cycles += 1
      }
      assert(dut.instResp.valid.peek().litToBoolean, "Context read response timed out")
      dut.instResp.bits.rd.expect(9.U)
      dut.instResp.bits.data.expect(contextData.U)
    }
  }
}
