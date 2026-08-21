package rvtng.utils

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util._
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.{TensorInst, TensorResp}

class ContextCSRStorage extends Bundle {
  val value = UInt(64.W)
}

class ControlStatusRegistersHarness extends Module {
  RVTIntPlacer.clear()

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val groupCtrlAddr = IO(Input(UInt(3.W)))
  val groupCtrlRead = IO(Input(Valid(UInt(32.W))))
  val groupCtrlOut = IO(Output(new ContextCSRStorage))
  val context = IO(Output(new Context))
  val intReq = IO(Flipped(Decoupled(new TensorInst)))
  val intResp = IO(Decoupled(new TensorResp))
  val interrupt = IO(Output(Bool()))

  private val csr = Module(new ControlStatusRegistersCore(
    tcsrBanks = 16,
    csrPrototype = new ContextCSRStorage,
    tcsrAccessErrorName = "test_tcsr_access_error",
    enableCksum = false
  ))
  csr.instReq <> instReq
  csr.instResp <> instResp
  csr.groupCtrlAddr := groupCtrlAddr
  csr.groupCtrlRead := groupCtrlRead
  groupCtrlOut := csr.groupCtrlOut
  csr.contextTMap := csr.context.lsuTMap
  context := csr.context

  private val intHandler = Module(new RVTIntHandler(pipelineStages = 0))
  intHandler.instReq <> intReq
  intHandler.instResp <> intResp
  interrupt := intHandler.interrupt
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
    dut: ControlStatusRegistersHarness,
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
    dut: ControlStatusRegistersHarness,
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

  private def readInterrupt(
    dut: ControlStatusRegistersHarness,
    address: Int
  ): BigInt = {
    dut.intReq.valid.poke(true.B)
    dut.intReq.bits.instWord.poke(((BigInt(address) << 13) | (BigInt(1) << 12)).U)
    dut.intReq.bits.rs1Data.poke(0.U)
    dut.intReq.bits.rs2Data.poke(0.U)
    dut.intReq.bits.rdData.poke(0.U)
    dut.clock.step()
    dut.intReq.valid.poke(false.B)
    var cycles = 0
    while (!dut.intResp.valid.peek().litToBoolean && cycles < 10) {
      dut.clock.step()
      cycles += 1
    }
    assert(dut.intResp.valid.peek().litToBoolean, "interrupt CSR read timed out")
    val data = dut.intResp.bits.data.peek().litValue
    dut.clock.step()
    data
  }

  it should "store Context fields and remap request and fetch groups with the selected TMap" in {
    simulate(new ControlStatusRegistersHarness) { dut =>
      dut.instReq.valid.poke(false.B)
      dut.instResp.ready.poke(true.B)
      dut.groupCtrlAddr.poke(0.U)
      dut.groupCtrlRead.valid.poke(false.B)
      dut.groupCtrlRead.bits.poke(0.U)
      dut.intReq.valid.poke(false.B)
      dut.intResp.ready.poke(true.B)

      dut.context.uramRange.lo.expect(0.U)
      dut.context.uramRange.hi.expect(48.U)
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

      dut.context.uramRange.lo.expect(3.U)
      dut.context.uramRange.hi.expect(11.U)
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
    }
  }

  it should "treat Context as write-only without producing a local read response" in {
    simulate(new ControlStatusRegistersHarness) { dut =>
      dut.instReq.valid.poke(false.B)
      dut.instResp.ready.poke(true.B)
      dut.groupCtrlAddr.poke(0.U)
      dut.groupCtrlRead.valid.poke(false.B)
      dut.groupCtrlRead.bits.poke(0.U)
      dut.intReq.valid.poke(false.B)
      dut.intResp.ready.poke(true.B)

      val contextData = contextWord(uramHi = 9, lsuBase = 3)
      write(dut, contextInstruction(read = false), contextData)
      dut.context.uramRange.hi.expect(9.U)
      dut.context.lsuTMap.tcsrBase.expect(3.U)

      dut.instReq.valid.poke(true.B)
      dut.instReq.bits.instWord.poke(contextInstruction(read = true, rd = 7).U)
      dut.instReq.bits.rs1Data.poke(0.U)
      dut.instReq.bits.rs2Data.poke(0.U)
      dut.instReq.bits.rdData.poke(0.U)
      dut.instReq.ready.expect(true.B)
      dut.clock.step()
      dut.instReq.valid.poke(false.B)

      for (_ <- 0 until 4) {
        dut.instResp.valid.expect(false.B)
        dut.interrupt.expect(false.B)
        dut.clock.step()
      }
      dut.context.uramRange.hi.expect(9.U)
      dut.context.lsuTMap.tcsrBase.expect(3.U)
    }
  }

  it should "report out-of-range accesses without blocking reads or group fetches" in {
    simulate(new ControlStatusRegistersHarness) { dut =>
      dut.instReq.valid.poke(false.B)
      dut.instResp.ready.poke(true.B)
      dut.groupCtrlAddr.poke(0.U)
      dut.groupCtrlRead.valid.poke(false.B)
      dut.groupCtrlRead.bits.poke(0.U)
      dut.intReq.valid.poke(false.B)
      dut.intResp.ready.poke(true.B)

      val groupTwoRead = tcsrInstruction(unit = 1, group = 2, read = true, rd = 3)
      val groupTwoWrite = tcsrInstruction(unit = 1, group = 2, read = false)
      write(dut, groupTwoWrite, 0x55)
      write(dut, contextInstruction(read = false), contextWord(lsuCount = 2))

      assert(read(dut, groupTwoRead) == 0)
      dut.interrupt.expect(true.B)
      assert(
        readInterrupt(dut, RVTIntHandler.EarliestBaseAddress) ==
          (groupTwoRead & BigInt("ffffffff", 16))
      )

      write(dut, groupTwoWrite, 0xaa)
      write(dut, contextInstruction(read = false), contextWord(lsuCount = 8))
      assert(read(dut, groupTwoRead) == 0x55)

      write(dut, contextInstruction(read = false), contextWord(lsuCount = 2))
      dut.groupCtrlAddr.poke(2.U)
      dut.groupCtrlOut.value.expect(0.U)
      dut.clock.step()
      assert(readInterrupt(dut, RVTIntHandler.InterruptCountAddress) == 2)

      val groupReadInfo = BigInt("89abcdef", 16)
      dut.groupCtrlRead.valid.poke(true.B)
      dut.groupCtrlRead.bits.poke(groupReadInfo.U)
      dut.clock.step()
      dut.groupCtrlRead.valid.poke(false.B)
      dut.clock.step(RVTIntPlacer.SourceRegisterStages)

      assert(readInterrupt(dut, RVTIntHandler.InterruptCountAddress) == 3)
      assert(
        readInterrupt(dut, RVTIntHandler.EarliestBaseAddress + 2) == groupReadInfo
      )
    }
  }
}
