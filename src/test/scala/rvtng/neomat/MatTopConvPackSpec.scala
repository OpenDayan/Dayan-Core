/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: MatTop conv operand packing, BF16 taskCi scaling, and CSR-write non-interference.
 * Notes: Prefer shared MatTop instruction helpers for future pack/decode cases.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.TensorInst

class MatTopConvPackProbe(params: MatTaskConfig) extends Module {
  val io = IO(new Bundle {
    val instReq = Flipped(Decoupled(new TensorInst))
    val csrAddr = Output(UInt(log2Ceil(params.tcsrBanks).W))
    val decodeCsrReq = Output(Bool())
    val taskGenCmdFire = Output(Bool())
    val taskGenABase = Output(UInt(params.addrWidth.W))
    val taskGenBBase = Output(UInt(params.addrWidth.W))
    val taskGenCBase = Output(UInt(params.addrWidth.W))
    val taskGenTaskCi = Output(UInt(params.MNKWidth.W))
    val taskGenWoStride = Output(UInt(params.addrWidth.W))
    val taskGenHoStride = Output(UInt(params.addrWidth.W))
  })

  val csr = Module(new MatControlStatusRegisters(params)).io

  private val decodeMatTaskClass = io.instReq.bits.instWord(31, 29) === 0b001.U
  private val decodeTaskFunc3 = io.instReq.bits.instWord(14, 12)
  private val decodeConvTaskSplit = decodeMatTaskClass && (decodeTaskFunc3(2, 1) === 0b01.U)
  private val decodeCsrReq = io.instReq.bits.instWord(31, 23) === 0b000000010.U
  private val decodeCompReq = io.instReq.bits.instWord(31, 23) === 0b000000000.U
  private val decodeTaskSplit = decodeMatTaskClass && ((decodeTaskFunc3(2, 1) === 0b00.U) || (decodeTaskFunc3(2, 1) === 0b01.U))
  private val curIsBF16 = NeoMatDataType.isBF16(csr.sel.ctrl.DataType)

  csr.instReq.valid := io.instReq.valid && decodeCsrReq
  csr.instReq.bits := io.instReq.bits
  csr.instResp.ready := true.B
  csr.sel.addr := io.instReq.bits.instWord(27, 25)
  csr.sel.read := io.instReq.fire && decodeTaskSplit
  csr.sel.info := io.instReq.bits.instWord(31, 0)

  io.instReq.ready := decodeCsrReq || decodeTaskSplit || decodeCompReq
  io.csrAddr := csr.sel.addr
  io.decodeCsrReq := decodeCsrReq
  io.taskGenCmdFire := io.instReq.valid && decodeConvTaskSplit && io.instReq.ready
  io.taskGenABase := io.instReq.bits.rs1Data(params.addrWidth - 1, 0)
  io.taskGenBBase := io.instReq.bits.rs2Data(params.addrWidth - 1, 0)
  io.taskGenCBase := io.instReq.bits.rdData(params.addrWidth - 1, 0)
  io.taskGenTaskCi := Mux(curIsBF16, csr.sel.ctrl.taskCi << 1, csr.sel.ctrl.taskCi)
  io.taskGenWoStride := csr.sel.ctrl.woStride
  io.taskGenHoStride := csr.sel.ctrl.hoStride
}

class MatTopConvPackSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatTaskParams(
    addrWidth = 20,
    tcsr = MatTcsrParams(),
    sM = 2,
    sN = 2,
    sK = 2,
    cM = 2,
    cN = 2,
    tcsrBanks = 8
  )

  private def csrInstWord(bank: Int, subAddr: Int, isRead: Boolean = false, rd: Int = 0): BigInt = {
    (BigInt(0x2) << 23) | (BigInt(bank) << 18) | (BigInt(subAddr) << 13) |
      (BigInt(if (isRead) 1 else 0) << 12) | (BigInt(rd) << 7)
  }

  private def convTaskInstWord(bank: Int, mma: Boolean = false): BigInt = {
    (BigInt(0x1) << 29) | (BigInt(bank) << 25) |
      (BigInt(if (mma) 0x3 else 0x2) << 12)
  }

  private def initIO(dut: MatTopConvPackProbe): Unit = {
    dut.io.instReq.valid.poke(false.B)
    dut.io.instReq.bits.instWord.poke(0.U)
    dut.io.instReq.bits.rs1Data.poke(0.U)
    dut.io.instReq.bits.rs2Data.poke(0.U)
    dut.io.instReq.bits.rdData.poke(0.U)
  }

  private def sendInst(dut: MatTopConvPackProbe, instWord: BigInt, rs1: BigInt = 0, rs2: BigInt = 0, rd: BigInt = 0): Unit = {
    dut.io.instReq.valid.poke(true.B)
    dut.io.instReq.bits.instWord.poke(instWord.U)
    dut.io.instReq.bits.rs1Data.poke(rs1.U)
    dut.io.instReq.bits.rs2Data.poke(rs2.U)
    dut.io.instReq.bits.rdData.poke(rd.U)
    while (!dut.io.instReq.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
  }

  private def writeConvCsr(dut: MatTopConvPackProbe, bank: Int, subAddr: Int, data: BigInt): Unit = {
    sendInst(dut, csrInstWord(bank, subAddr), rd = data)
  }

  private def programConvBank(dut: MatTopConvPackProbe, bank: Int): Unit = {
    writeConvCsr(dut, bank, 0, 16)     // taskCi elements
    writeConvCsr(dut, bank, 1, 16)     // taskWi
    writeConvCsr(dut, bank, 2, 1)      // taskHi
    writeConvCsr(dut, bank, 3, 16)     // taskWo
    writeConvCsr(dut, bank, 4, 1)      // taskHo
    writeConvCsr(dut, bank, 5, 1)      // taskWk
    writeConvCsr(dut, bank, 6, 1)      // taskHk
    writeConvCsr(dut, bank, 7, 16)     // taskCo
    writeConvCsr(dut, bank, 8, 32)     // wiStride
    writeConvCsr(dut, bank, 9, 512)    // hiStride
    writeConvCsr(dut, bank, 10, 32)    // wkStride
    writeConvCsr(dut, bank, 11, 32)    // hkStride
    writeConvCsr(dut, bank, 12, 32)    // coStride
    writeConvCsr(dut, bank, 13, 64)    // woStride
    writeConvCsr(dut, bank, 14, 1024)  // hoStride
    writeConvCsr(dut, bank, 18, 2)     // DataType = BF16 (0x02)
    writeConvCsr(dut, bank, 24, 0)     // PadL
    writeConvCsr(dut, bank, 25, 0)     // PadU
    writeConvCsr(dut, bank, 26, 1)     // DilationW
    writeConvCsr(dut, bank, 27, 1)     // DilationH
    writeConvCsr(dut, bank, 28, 1)     // StrideW
    writeConvCsr(dut, bank, 29, 1)     // StrideH
    writeConvCsr(dut, bank, 30, 32)    // DilationW * WiStride
    writeConvCsr(dut, bank, 31, 512)   // DilationH * HiStride
  }

  behavior of "MatTop conv command packing"

  it should "not fire taskGen while programming MAT CSRs" in {
    simulate(new MatTopConvPackProbe(params)) { dut =>
      initIO(dut)
      dut.io.instReq.valid.poke(true.B)
      dut.io.instReq.bits.instWord.poke(csrInstWord(bank = 0, subAddr = 13).U)
      dut.io.instReq.bits.rs1Data.poke(0.U)
      dut.io.instReq.bits.rs2Data.poke(0.U)
      dut.io.instReq.bits.rdData.poke(64.U)
      dut.io.taskGenCmdFire.expect(false.B)
      dut.clock.step()
      dut.io.taskGenCmdFire.expect(false.B)
    }
  }

  it should "preserve host conv operands and BF16-scaled taskCi into taskGen packing" in {
    simulate(new MatTopConvPackProbe(params)) { dut =>
      initIO(dut)
      programConvBank(dut, bank = 0)

      dut.io.instReq.valid.poke(true.B)
      dut.io.instReq.bits.instWord.poke(convTaskInstWord(bank = 0).U)
      dut.io.instReq.bits.rs1Data.poke(0x10.U)
      dut.io.instReq.bits.rs2Data.poke(0x1000.U)
      dut.io.instReq.bits.rdData.poke(0x2000.U)

      dut.io.taskGenCmdFire.expect(true.B)
      dut.io.taskGenABase.expect(0x10.U)
      dut.io.taskGenBBase.expect(0x1000.U)
      dut.io.taskGenCBase.expect(0x2000.U)
      dut.io.taskGenTaskCi.expect(32.U)
      dut.io.taskGenWoStride.expect(64.U)
      dut.io.taskGenHoStride.expect(1024.U)
    }
  }
}
