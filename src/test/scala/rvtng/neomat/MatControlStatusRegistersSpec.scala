/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: MAT/CONV CSR alias mapping and per-bank CSR isolation.
 * Notes: Update this file whenever the public CSR spec changes.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatControlStatusRegistersSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatTaskParams(
    addrWidth = 21,
    tcsr = MatTcsrParams(),
    sM = 2,
    sN = 2,
    sK = 4,
    cM = 4,
    cN = 4,
    cK = 8,
    tcsrBanks = 8
  )

  private def csrInstWord(bank: Int, subAddr: Int, isRead: Boolean = false, rd: Int = 0): BigInt = {
    NeoMatTestSupport.matCsrInstWord(bank, subAddr, isRead, rd)
  }

  private def writeCsr(
    dut: MatControlStatusRegisters,
    bank: Int,
    subAddr: Int,
    data: BigInt
  ): Unit = {
    dut.io.instReq.valid.poke(true.B)
    dut.io.instReq.bits.instWord.poke(csrInstWord(bank, subAddr).U)
    dut.io.instReq.bits.rs1Data.poke(0.U)
    dut.io.instReq.bits.rs2Data.poke(0.U)
    dut.io.instReq.bits.rdData.poke(data.U)
    while (!dut.io.instReq.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
  }

  behavior of "MatControlStatusRegisters"

  it should "read back every field at its architectural width independently of URAM" in {
    simulate(new MatControlStatusRegisters(params)) { dut =>
      dut.io.instReq.valid.poke(false.B)
      dut.io.instResp.ready.poke(false.B)
      dut.io.sel.addr.poke(0.U)
      dut.io.sel.read.poke(false.B)
      dut.io.sel.info.poke(0.U)
      val fields = dut.io.sel.ctrl.elements.toSeq.reverse.map(_._2.asInstanceOf[UInt])
      val widths = Seq.fill(15)(20) ++ Seq.fill(3)(24) ++ Seq(16) ++
        Seq.fill(5)(20) ++ Seq.fill(6)(8) ++ Seq.fill(2)(20)
      for (pattern <- Seq(BigInt("ffffffff", 16), BigInt("a5aabcde", 16)); offset <- 0 until 32) {
        val expected = pattern & ((BigInt(1) << widths(offset)) - 1)
        writeCsr(dut, bank = 0, subAddr = offset, data = pattern)
        fields(offset).expect(expected.U)
        dut.io.instReq.bits.instWord.poke(csrInstWord(0, offset, isRead = true, rd = 3).U)
        dut.io.instReq.valid.poke(true.B)
        dut.io.instReq.ready.expect(true.B)
        dut.clock.step()
        dut.io.instReq.valid.poke(false.B)
        dut.io.instResp.valid.expect(true.B)
        dut.io.instResp.bits.rd.expect(3.U)
        dut.io.instResp.bits.data.expect(expected.U)
        dut.io.instResp.ready.poke(true.B)
        dut.clock.step()
        dut.io.instResp.ready.poke(false.B)
      }
    }
  }

  it should "map shared GEMM and CONV fields onto the spec-defined offsets" in {
    simulate(new MatControlStatusRegisters(params)) { dut =>
      dut.io.instReq.valid.poke(false.B)
      dut.io.sel.addr.poke(0.U)
      dut.io.sel.read.poke(false.B)
      dut.io.sel.info.poke(0.U)
      dut.clock.step()

      writeCsr(dut, bank = 0, subAddr = 0, data = 11)      // C / K
      writeCsr(dut, bank = 0, subAddr = 3, data = 22)      // Wo / M
      writeCsr(dut, bank = 0, subAddr = 7, data = 33)      // Co / N
      writeCsr(dut, bank = 0, subAddr = 8, data = 44)      // WiStride / AStride
      writeCsr(dut, bank = 0, subAddr = 12, data = 55)     // CoStride / BStride
      writeCsr(dut, bank = 0, subAddr = 13, data = 66)     // WoStride / CStride
      writeCsr(dut, bank = 0, subAddr = 15, data = 0x1234) // ISwizzle / ASwizzle
      writeCsr(dut, bank = 0, subAddr = 18, data = 0xabcd) // 16-bit DataType
      writeCsr(dut, bank = 0, subAddr = 19, data = 0x80)   // A scale block stride
      writeCsr(dut, bank = 0, subAddr = 20, data = 0x20)   // reserved/readable
      writeCsr(dut, bank = 0, subAddr = 21, data = 0x21)   // reserved/readable
      writeCsr(dut, bank = 0, subAddr = 22, data = 0x22)   // reserved/readable
      writeCsr(dut, bank = 0, subAddr = 23, data = 0x40)   // B scale block stride
      writeCsr(dut, bank = 0, subAddr = 24, data = 2)      // PadL
      writeCsr(dut, bank = 0, subAddr = 29, data = 3)      // StrideH
      dut.clock.step()

      dut.io.sel.ctrl.C.expect(11.U)
      dut.io.sel.ctrl.K.expect(11.U)
      dut.io.sel.ctrl.Wo.expect(22.U)
      dut.io.sel.ctrl.M.expect(22.U)
      dut.io.sel.ctrl.Co.expect(33.U)
      dut.io.sel.ctrl.N.expect(33.U)
      dut.io.sel.ctrl.WiStride.expect(44.U)
      dut.io.sel.ctrl.AStride.expect(44.U)
      dut.io.sel.ctrl.CoStride.expect(55.U)
      dut.io.sel.ctrl.BStride.expect(55.U)
      dut.io.sel.ctrl.WoStride.expect(66.U)
      dut.io.sel.ctrl.CStride.expect(66.U)
      dut.io.sel.ctrl.ISwizzleMBS.expect(0x1234.U)
      dut.io.sel.ctrl.ASwizzleMBS.expect(0x1234.U)
      dut.io.sel.ctrl.DataType.expect(0xabcd.U)
      dut.io.sel.ctrl.AScaleBlockStride.expect(0x80.U)
      dut.io.sel.ctrl.Reserved20.expect(0x20.U)
      dut.io.sel.ctrl.Reserved21.expect(0x21.U)
      dut.io.sel.ctrl.Reserved22.expect(0x22.U)
      dut.io.sel.ctrl.BScaleBlockStride.expect(0x40.U)
      dut.io.sel.ctrl.PadL.expect(2.U)
      dut.io.sel.ctrl.padL.expect(2.U)
      dut.io.sel.ctrl.StrideH.expect(3.U)
      dut.io.sel.ctrl.strideH.expect(3.U)
    }
  }

  it should "keep per-bank CSR contents isolated" in {
    simulate(new MatControlStatusRegisters(params)) { dut =>
      dut.io.instReq.valid.poke(false.B)
      dut.io.sel.read.poke(false.B)
      dut.io.sel.info.poke(0.U)

      writeCsr(dut, bank = 1, subAddr = 0, data = 101)
      writeCsr(dut, bank = 2, subAddr = 0, data = 202)

      dut.io.sel.addr.poke(1.U)
      dut.clock.step()
      dut.io.sel.ctrl.C.expect(101.U)

      dut.io.sel.addr.poke(2.U)
      dut.clock.step()
      dut.io.sel.ctrl.C.expect(202.U)
    }
  }
}
