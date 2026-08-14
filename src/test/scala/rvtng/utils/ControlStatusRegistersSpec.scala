package rvtng.utils

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class ContextCSRStorage extends Bundle {
  val value = UInt(64.W)
}

class ControlStatusRegistersSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "ControlStatusRegistersCore"

  private def tcsrInstruction(unit: Int, group: Int, read: Boolean, rd: Int = 0): BigInt =
    (BigInt(unit) << 23) |
      (BigInt(group * 32) << 13) |
      (BigInt(if (read) 1 else 0) << 12) |
      (BigInt(rd) << 7) |
      0x0b

  private def contextInstruction(read: Boolean, rd: Int = 0): BigInt =
    (BigInt(Context.address) << 13) |
      (BigInt(if (read) 1 else 0) << 12) |
      (BigInt(rd) << 7) |
      0x0b

  private def contextWord(
    uramLo: Int = 0,
    uramHi: Int = 0,
    lsuCount: Int = 8,
    lsuBase: Int = 0,
    matCount: Int = 0,
    matBase: Int = 0,
    vecCount: Int = 0,
    vecBase: Int = 0,
    macroCount: Int = 0,
    macroBase: Int = 0
  ): BigInt = {
    def tMap(count: Int, base: Int): BigInt = BigInt(count) | (BigInt(base) << 4)

    BigInt(uramLo) |
      (BigInt(uramHi) << 8) |
      (tMap(lsuCount, lsuBase) << 16) |
      (tMap(matCount, matBase) << 26) |
      (tMap(vecCount, vecBase) << 36) |
      (tMap(macroCount, macroBase) << 46)
  }

  private def write(
    dut: ControlStatusRegistersCore[ContextCSRStorage],
    instruction: BigInt,
    data: BigInt
  ): Unit = {
    dut.instReq.valid.poke(true.B)
    dut.instReq.bits.instWord.poke(instruction.U)
    dut.instReq.bits.rs1Data.poke(0.U)
    dut.instReq.bits.rs2Data.poke(0.U)
    dut.instReq.bits.rdData.poke(data.U)
    while (!dut.instReq.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.instReq.valid.poke(false.B)
  }

  private def read(
    dut: ControlStatusRegistersCore[ContextCSRStorage],
    instruction: BigInt
  ): BigInt = {
    dut.instReq.valid.poke(true.B)
    dut.instReq.bits.instWord.poke(instruction.U)
    dut.instReq.bits.rs1Data.poke(0.U)
    dut.instReq.bits.rs2Data.poke(0.U)
    dut.instReq.bits.rdData.poke(0.U)
    while (!dut.instReq.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.instReq.valid.poke(false.B)

    var cycles = 0
    while (!dut.instResp.valid.peek().litToBoolean && cycles < 10) {
      dut.clock.step()
      cycles += 1
    }
    assert(dut.instResp.valid.peek().litToBoolean, "CSR read response timed out")
    val data = dut.instResp.bits.data.peek().litValue
    dut.clock.step()
    data
  }

  it should "store Context fields and remap request and fetch groups with the selected TMap" in {
    simulate(new ControlStatusRegistersCore(
      tcsrBanks = 16,
      csrPrototype = new ContextCSRStorage,
      enableCksum = false
    )) { dut =>
      dut.instReq.valid.poke(false.B)
      dut.instResp.ready.poke(true.B)
      dut.groupCtrlAddr.poke(0.U)
      dut.contextTMapSelect.lsu.poke(true.B)
      dut.contextTMapSelect.mat.poke(false.B)
      dut.contextTMapSelect.vec.poke(false.B)
      dut.contextTMapSelect.macroUnit.poke(false.B)

      dut.context.uramLo.expect(0.U)
      dut.context.uramHi.expect(48.U)
      dut.context.lsuTMap.tcsrCnt.expect(8.U)
      dut.context.lsuTMap.tcsrBase.expect(0.U)
      dut.context.matTMap.tcsrCnt.expect(8.U)
      dut.context.matTMap.tcsrBase.expect(0.U)
      dut.context.vecTMap.tcsrCnt.expect(1.U)
      dut.context.vecTMap.tcsrBase.expect(0.U)
      dut.context.macroTMap.tcsrCnt.expect(8.U)
      dut.context.macroTMap.tcsrBase.expect(0.U)

      val baseEightContext = contextWord(
        uramLo = 3,
        uramHi = 11,
        lsuBase = 8,
        matCount = 4,
        matBase = 2,
        vecCount = 3,
        vecBase = 1,
        macroCount = 2,
        macroBase = 6
      )
      write(dut, contextInstruction(read = false), baseEightContext)

      dut.context.uramLo.expect(3.U)
      dut.context.uramHi.expect(11.U)
      dut.context.lsuTMap.tcsrCnt.expect(8.U)
      dut.context.lsuTMap.tcsrBase.expect(8.U)
      dut.context.matTMap.tcsrCnt.expect(4.U)
      dut.context.matTMap.tcsrBase.expect(2.U)
      dut.context.vecTMap.tcsrCnt.expect(3.U)
      dut.context.vecTMap.tcsrBase.expect(1.U)
      dut.context.macroTMap.tcsrCnt.expect(2.U)
      dut.context.macroTMap.tcsrBase.expect(6.U)

      write(dut, tcsrInstruction(unit = 1, group = 1, read = false), 0x55)

      val baseZeroContext = contextWord(lsuBase = 0)
      write(dut, contextInstruction(read = false), baseZeroContext)
      write(dut, tcsrInstruction(unit = 1, group = 1, read = false), 0xaa)

      write(dut, contextInstruction(read = false), baseEightContext)
      assert(read(dut, tcsrInstruction(unit = 1, group = 1, read = true, rd = 5)) == 0x55)
      dut.groupCtrlAddr.poke(1.U)
      dut.groupCtrlOut.value.expect(0x55.U)

      write(dut, contextInstruction(read = false), baseZeroContext)
      assert(read(dut, tcsrInstruction(unit = 1, group = 1, read = true, rd = 6)) == 0xaa)
      dut.groupCtrlAddr.poke(1.U)
      dut.groupCtrlOut.value.expect(0xaa.U)

      val contextRead = read(dut, contextInstruction(read = true, rd = 7))
      assert(contextRead == baseZeroContext)
    }
  }
}
