/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: host MAT/CONV/CSR/setptr instruction-family decoding and illegal-task separation.
 * Notes: The probe mirrors decode equations; keep it limited to public encoding contracts.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.TensorInst
import rvtng.utils.Context

class MatTopDecodeProbe extends Module {
  val io = IO(new Bundle {
    val inst = Input(new TensorInst)
    val decodeMatTaskSplit = Output(Bool())
    val decodeConvTaskSplit = Output(Bool())
    val decodeSetPtr = Output(Bool())
    val decodeTaskSplit = Output(Bool())
    val decodeCsrReq = Output(Bool())
    val decodeContextWrite = Output(Bool())
    val decodeCompReq = Output(Bool())
    val decodeIllegal = Output(Bool())
    val tgenCmdFire = Output(Bool())
    val taskGenCmdFire = Output(Bool())
  })

  private val decodeMatTaskClass = io.inst.instWord(31, 29) === 0b001.U
  private val decodeTaskFunc3 = io.inst.instWord(14, 12)
  private val decodeMatTaskSplit = decodeMatTaskClass && (decodeTaskFunc3(2, 1) === 0b00.U)
  private val decodeConvTaskSplit = decodeMatTaskClass && (decodeTaskFunc3(2, 1) === 0b01.U)
  private val decodeSetPtr = decodeMatTaskClass && decodeTaskFunc3 === 0b100.U
  private val decodeTaskSplit = decodeMatTaskSplit || decodeConvTaskSplit
  private val decodeCsrReq = io.inst.instWord(31, 23) === 0b000000010.U
  private val decodeContextWrite = io.inst.instWord(31, 23) === 0.U &&
    io.inst.instWord(22, 13) === Context.address.U && !io.inst.instWord(12)
  private val decodeCompReq = rvtng.res.ResourceTcsr.isUnitScoreboard(io.inst.instWord, 2)

  io.decodeMatTaskSplit := decodeMatTaskSplit
  io.decodeConvTaskSplit := decodeConvTaskSplit
  io.decodeSetPtr := decodeSetPtr
  io.decodeTaskSplit := decodeTaskSplit
  io.decodeCsrReq := decodeCsrReq
  io.decodeContextWrite := decodeContextWrite
  io.decodeCompReq := decodeCompReq
  io.decodeIllegal := !(decodeTaskSplit || decodeSetPtr || decodeCsrReq ||
    decodeContextWrite || decodeCompReq)
  io.tgenCmdFire := decodeMatTaskSplit
  io.taskGenCmdFire := decodeConvTaskSplit
}

class MatTopDecodeSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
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
      pokeInst(dut, NeoMatTestSupport.matCsrInstWord(bank = 0, subAddr = 13))
      dut.io.decodeCsrReq.expect(true.B)
      dut.io.decodeMatTaskSplit.expect(false.B)
      dut.io.decodeConvTaskSplit.expect(false.B)
      dut.io.decodeSetPtr.expect(false.B)
      dut.io.tgenCmdFire.expect(false.B)
      dut.io.taskGenCmdFire.expect(false.B)
    }
  }

  it should "decode host-encoded conv2d into the conv path" in {
    simulate(new MatTopDecodeProbe) { dut =>
      pokeInst(dut, NeoMatTestSupport.convTaskInstWord(bank = 0))
      dut.io.decodeCsrReq.expect(false.B)
      dut.io.decodeConvTaskSplit.expect(true.B)
      dut.io.decodeMatTaskSplit.expect(false.B)
      dut.io.decodeSetPtr.expect(false.B)
      dut.io.tgenCmdFire.expect(false.B)
      dut.io.taskGenCmdFire.expect(true.B)
    }
  }

  it should "decode host-encoded mm and mma into the mat path" in {
    simulate(new MatTopDecodeProbe) { dut =>
      pokeInst(dut, NeoMatTestSupport.matTaskInstWord(bank = 0, mma = false))
      dut.io.decodeMatTaskSplit.expect(true.B)
      dut.io.decodeConvTaskSplit.expect(false.B)
      dut.io.decodeSetPtr.expect(false.B)
      dut.io.tgenCmdFire.expect(true.B)
      dut.io.taskGenCmdFire.expect(false.B)

      pokeInst(dut, NeoMatTestSupport.matTaskInstWord(bank = 0, mma = true))
      dut.io.decodeMatTaskSplit.expect(true.B)
      dut.io.decodeConvTaskSplit.expect(false.B)
      dut.io.decodeSetPtr.expect(false.B)
      dut.io.tgenCmdFire.expect(true.B)
      dut.io.taskGenCmdFire.expect(false.B)
    }
  }

  it should "decode mode=100 as setptr instead of task or illegal" in {
    simulate(new MatTopDecodeProbe) { dut =>
      pokeInst(dut, NeoMatTestSupport.setptrInstWord(bank = 3))
      dut.io.decodeSetPtr.expect(true.B)
      dut.io.decodeTaskSplit.expect(false.B)
      dut.io.decodeMatTaskSplit.expect(false.B)
      dut.io.decodeConvTaskSplit.expect(false.B)
      dut.io.decodeIllegal.expect(false.B)
      dut.io.tgenCmdFire.expect(false.B)
      dut.io.taskGenCmdFire.expect(false.B)
    }
  }

  it should "accept Context writes but reject Context reads locally" in {
    simulate(new MatTopDecodeProbe) { dut =>
      val contextBase = BigInt(Context.address) << 13 | 0x0b

      pokeInst(dut, contextBase)
      dut.io.decodeContextWrite.expect(true.B)
      dut.io.decodeIllegal.expect(false.B)

      pokeInst(dut, contextBase | (BigInt(1) << 12))
      dut.io.decodeContextWrite.expect(false.B)
      dut.io.decodeIllegal.expect(true.B)
    }
  }
}
