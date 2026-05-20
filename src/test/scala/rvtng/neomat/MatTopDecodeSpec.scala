package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.TensorInst

class MatTopDecodeProbe extends Module {
  val io = IO(new Bundle {
    val inst = Input(new TensorInst)
    val decodeMatTaskSplit = Output(Bool())
    val decodeConvTaskSplit = Output(Bool())
    val decodeSetPtr = Output(Bool())
    val decodeTaskSplit = Output(Bool())
    val decodeCsrReq = Output(Bool())
    val decodeCompReq = Output(Bool())
    val decodeIllegal = Output(Bool())
    val tgenCmdFire = Output(Bool())
    val ctgenCmdFire = Output(Bool())
  })

  private val decodeMatTaskClass = io.inst.instWord(31, 29) === 0b001.U
  private val decodeTaskFunc3 = io.inst.instWord(14, 12)
  private val decodeMatTaskSplit = decodeMatTaskClass && (decodeTaskFunc3(2, 1) === 0b00.U)
  private val decodeConvTaskSplit = decodeMatTaskClass && (decodeTaskFunc3(2, 1) === 0b01.U)
  private val decodeSetPtr = decodeMatTaskClass && decodeTaskFunc3 === 0b100.U
  private val decodeTaskSplit = decodeMatTaskSplit || decodeConvTaskSplit
  private val decodeCsrReq = io.inst.instWord(31, 23) === 0b000000010.U
  private val decodeCompReq = io.inst.instWord(31, 23) === 0b000000000.U

  io.decodeMatTaskSplit := decodeMatTaskSplit
  io.decodeConvTaskSplit := decodeConvTaskSplit
  io.decodeSetPtr := decodeSetPtr
  io.decodeTaskSplit := decodeTaskSplit
  io.decodeCsrReq := decodeCsrReq
  io.decodeCompReq := decodeCompReq
  io.decodeIllegal := !(decodeTaskSplit || decodeSetPtr || decodeCsrReq || decodeCompReq)
  io.tgenCmdFire := decodeMatTaskSplit
  io.ctgenCmdFire := decodeConvTaskSplit
}

class MatTopDecodeSpec extends AnyFlatSpec with ChiselSim {
  private def csrInstWord(bank: Int, subAddr: Int, isRead: Boolean = false, rd: Int = 0): BigInt = {
    (BigInt(0x2) << 23) | (BigInt(bank) << 18) | (BigInt(subAddr) << 13) |
      (BigInt(if (isRead) 1 else 0) << 12) | (BigInt(rd) << 7)
  }

  private def convTaskInstWord(bank: Int, mma: Boolean = false): BigInt = {
    (BigInt(0x1) << 29) | (BigInt(bank) << 25) |
      (BigInt(if (mma) 0x3 else 0x2) << 12)
  }

  private def matTaskInstWord(bank: Int, mma: Boolean = false): BigInt = {
    (BigInt(0x1) << 29) | (BigInt(bank) << 25) |
      (BigInt(if (mma) 0x1 else 0x0) << 12)
  }

  private def setptrInstWord(bank: Int): BigInt = {
    (BigInt(0x1) << 29) | (BigInt(bank) << 25) | (BigInt(0x4) << 12)
  }

  private def pokeInst(dut: MatTopDecodeProbe, instWord: BigInt): Unit = {
    dut.io.inst.instWord.poke(instWord.U)
    dut.io.inst.rs1Data.poke(0.U)
    dut.io.inst.rs2Data.poke(0.U)
    dut.io.inst.rdData.poke(0.U)
  }

  behavior of "MatTop task decode"

  it should "treat MAT CSR writes as CSR requests instead of task issues" in {
    simulate(new MatTopDecodeProbe) { dut =>
      // subAddr=13 used to alias inst[14:12]=010 and misfire conv decode
      pokeInst(dut, csrInstWord(bank = 0, subAddr = 13))
      dut.io.decodeCsrReq.expect(true.B)
      dut.io.decodeMatTaskSplit.expect(false.B)
      dut.io.decodeConvTaskSplit.expect(false.B)
      dut.io.decodeSetPtr.expect(false.B)
      dut.io.tgenCmdFire.expect(false.B)
      dut.io.ctgenCmdFire.expect(false.B)
    }
  }

  it should "decode host-encoded conv2d into the conv path" in {
    simulate(new MatTopDecodeProbe) { dut =>
      pokeInst(dut, convTaskInstWord(bank = 0))
      dut.io.decodeCsrReq.expect(false.B)
      dut.io.decodeConvTaskSplit.expect(true.B)
      dut.io.decodeMatTaskSplit.expect(false.B)
      dut.io.decodeSetPtr.expect(false.B)
      dut.io.tgenCmdFire.expect(false.B)
      dut.io.ctgenCmdFire.expect(true.B)
    }
  }

  it should "decode host-encoded mm and mma into the mat path" in {
    simulate(new MatTopDecodeProbe) { dut =>
      pokeInst(dut, matTaskInstWord(bank = 0, mma = false))
      dut.io.decodeMatTaskSplit.expect(true.B)
      dut.io.decodeConvTaskSplit.expect(false.B)
      dut.io.decodeSetPtr.expect(false.B)
      dut.io.tgenCmdFire.expect(true.B)
      dut.io.ctgenCmdFire.expect(false.B)

      pokeInst(dut, matTaskInstWord(bank = 0, mma = true))
      dut.io.decodeMatTaskSplit.expect(true.B)
      dut.io.decodeConvTaskSplit.expect(false.B)
      dut.io.decodeSetPtr.expect(false.B)
      dut.io.tgenCmdFire.expect(true.B)
      dut.io.ctgenCmdFire.expect(false.B)
    }
  }

  it should "decode mode=100 as setptr instead of task or illegal" in {
    simulate(new MatTopDecodeProbe) { dut =>
      pokeInst(dut, setptrInstWord(bank = 3))
      dut.io.decodeSetPtr.expect(true.B)
      dut.io.decodeTaskSplit.expect(false.B)
      dut.io.decodeMatTaskSplit.expect(false.B)
      dut.io.decodeConvTaskSplit.expect(false.B)
      dut.io.decodeIllegal.expect(false.B)
      dut.io.tgenCmdFire.expect(false.B)
      dut.io.ctgenCmdFire.expect(false.B)
    }
  }
}
