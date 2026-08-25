/*
 * NeoMat Chisel test metadata
 * Tier: Regression
 * Covers: MatTop conv command issue, CSR-write isolation, and first PP-command preservation.
 * Notes: Keep CSR misfire checks as regression capsules around host instruction decoding.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}

class MatTopConvCommandSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 2,
    sK = 2,
    cM = 4,
    cN = 8,
    cK = 32,
    busChannel = 8,
    channelWidth = 32,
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

  private def initIO(dut: MatTopConvProbe): Unit = {
    dut.io.instReq.valid.poke(false.B)
    dut.io.instReq.bits.instWord.poke(0.U)
    dut.io.instReq.bits.rs1Data.poke(0.U)
    dut.io.instReq.bits.rs2Data.poke(0.U)
    dut.io.instReq.bits.rdData.poke(0.U)
    dut.io.instResp.ready.poke(true.B)
    dut.io.sbComp.ready.poke(true.B)
    dut.io.uramIfs.foreach { ch =>
      ch.a.ready.poke(true.B)
      ch.d.valid.poke(false.B)
      ch.d.bits.id.poke(0.U)
      ch.d.bits.data.foreach(_.foreach(_.poke(0.U)))
    }
  }

  private def sendInst(dut: MatTopConvProbe, instWord: BigInt, rs1: BigInt = 0, rs2: BigInt = 0, rd: BigInt = 0): Unit = {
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

  private def writeConvCsr(dut: MatTopConvProbe, bank: Int, subAddr: Int, data: BigInt): Unit = {
    sendInst(dut, csrInstWord(bank, subAddr), rd = data)
  }

  private def programConvBank(dut: MatTopConvProbe, bank: Int): Unit = {
    writeConvCsr(dut, bank, 0, 4)      // taskCi, BF16 will scale to 8
    writeConvCsr(dut, bank, 1, 4)      // taskWi
    writeConvCsr(dut, bank, 2, 4)      // taskHi
    writeConvCsr(dut, bank, 3, 4)      // taskWo
    writeConvCsr(dut, bank, 4, 1)      // taskHo
    writeConvCsr(dut, bank, 5, 1)      // taskWk
    writeConvCsr(dut, bank, 6, 1)      // taskHk
    writeConvCsr(dut, bank, 7, 4)      // taskCo
    writeConvCsr(dut, bank, 8, 10)     // wiStride
    writeConvCsr(dut, bank, 9, 100)    // hiStride
    writeConvCsr(dut, bank, 10, 10000) // wkStride
    writeConvCsr(dut, bank, 11, 1000)  // hkStride
    writeConvCsr(dut, bank, 12, 100)   // coStride
    writeConvCsr(dut, bank, 13, 20)    // woStride
    writeConvCsr(dut, bank, 14, 1000)  // hoStride
    writeConvCsr(dut, bank, 15, 0)     // ASwizzle
    writeConvCsr(dut, bank, 16, 0)     // BSwizzle
    writeConvCsr(dut, bank, 17, 0)     // CSwizzle
    writeConvCsr(dut, bank, 18, 0)     // DataType = FP32 / non-BF16
    writeConvCsr(dut, bank, 24, 0)     // PadL
    writeConvCsr(dut, bank, 25, 0)     // PadU
    writeConvCsr(dut, bank, 26, 1)     // DilationW
    writeConvCsr(dut, bank, 27, 1)     // DilationH
    writeConvCsr(dut, bank, 28, 1)     // StrideW
    writeConvCsr(dut, bank, 29, 1)     // StrideH
    writeConvCsr(dut, bank, 30, 10)    // DilationW * WiStride
    writeConvCsr(dut, bank, 31, 100)   // DilationH * HiStride
  }

  behavior of "MatTop conv command path"

  it should "not misfire ctgen on MAT CSR writes" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopConvProbe(params)) { dut =>
      initIO(dut)

      dut.io.instReq.valid.poke(true.B)
      dut.io.instReq.bits.instWord.poke(csrInstWord(bank = 0, subAddr = 13).U)
      dut.io.instReq.bits.rs1Data.poke(0.U)
      dut.io.instReq.bits.rs2Data.poke(0.U)
      dut.io.instReq.bits.rdData.poke(20.U)

      while (!dut.io.instReq.ready.peek().litToBoolean) {
        dut.clock.step()
      }

      dut.io.ctgenCmdFire.expect(false.B)
      dut.io.tgenCmdFire.expect(false.B)
      dut.clock.step()
      dut.io.instReq.valid.poke(false.B)
    }
  }

  it should "preserve host-encoded conv operands into ctgen and the first pp command" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopConvProbe(params)) { dut =>
      initIO(dut)
      programConvBank(dut, bank = 0)

      dut.io.instReq.valid.poke(true.B)
      dut.io.instReq.bits.instWord.poke(convTaskInstWord(bank = 0).U)
      dut.io.instReq.bits.rs1Data.poke(0.U)
      dut.io.instReq.bits.rs2Data.poke(32.U)
      dut.io.instReq.bits.rdData.poke(128.U)
      while (!dut.io.instReq.ready.peek().litToBoolean) {
        dut.clock.step()
      }

      dut.io.ctgenCmdFire.expect(true.B)
      dut.io.ctgenABase.expect(0.U)
      dut.io.ctgenBBase.expect(32.U)
      dut.io.ctgenCBase.expect(128.U)
      dut.io.ctgenWoStride.expect(20.U)
      dut.io.ctgenHoStride.expect(1000.U)
      dut.clock.step()
      dut.io.instReq.valid.poke(false.B)

      var sawPp = false
      for (_ <- 0 until 8) {
        if (!sawPp && dut.io.ppCmdValid.peek().litToBoolean) {
          dut.io.ppCmdAddr.expect(128.U)
          dut.io.ppCmdStride.expect(20.U)
          dut.io.ppCmdClear.expect(true.B)
          sawPp = true
        }
        dut.clock.step()
      }
      assert(sawPp, "expected a pp command after issuing conv")
    }
  }
}
