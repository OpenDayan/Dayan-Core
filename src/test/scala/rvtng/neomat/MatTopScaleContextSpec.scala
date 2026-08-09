/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: scale-context snapshots, setptr bank isolation, stride aliases, and scale-enable policy.
 * Notes: This is the contract between host-visible CSRs/setptr and ConvTaskGen scale fields.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}

class MatTopScaleContextHarness(params: MatParams) extends Module {
  private val inner = Module(new MatTop(params))

  val io = IO(new Bundle {
    val instReq = Flipped(Decoupled(new TensorInst))
    val instResp = Decoupled(new TensorResp)
    val sbComp = Decoupled(new ScoreboardComp())
    val finish = Output(Bool())
    val uramIfs = MixedVec(inner.io.uramIfs.map(_.cloneType))
  })

  inner.io.instReq <> io.instReq
  inner.io.instResp <> io.instResp
  inner.io.sbComp <> io.sbComp
  inner.io.uramIfs <> io.uramIfs
  io.finish := inner.io.finish

  val ctgenCmdValid = IO(Output(Bool()))
  val ctgenCmdReady = IO(Output(Bool()))
  val ctgenScaleEnable = IO(Output(Bool()))
  val ctgenAScaleBaseAddr = IO(Output(UInt(params.addrWidth.W)))
  val ctgenBScaleBaseAddr = IO(Output(UInt(params.addrWidth.W)))
  val ctgenScaleWiStride = IO(Output(UInt(params.addrWidth.W)))
  val ctgenScaleHiStride = IO(Output(UInt(params.addrWidth.W)))
  val ctgenScaleWkStride = IO(Output(UInt(params.addrWidth.W)))
  val ctgenScaleHkStride = IO(Output(UInt(params.addrWidth.W)))
  val ctgenScaleCoStride = IO(Output(UInt(params.addrWidth.W)))

  ctgenCmdValid := BoringUtils.tapAndRead(inner.ctgen.cmdIn.valid)
  ctgenCmdReady := BoringUtils.tapAndRead(inner.ctgen.cmdIn.ready)
  ctgenScaleEnable := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.scaleEnable)
  ctgenAScaleBaseAddr := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.aScaleBaseAddr)
  ctgenBScaleBaseAddr := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.bScaleBaseAddr)
  ctgenScaleWiStride := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.scaleWiStride)
  ctgenScaleHiStride := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.scaleHiStride)
  ctgenScaleWkStride := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.scaleWkStride)
  ctgenScaleHkStride := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.scaleHkStride)
  ctgenScaleCoStride := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.scaleCoStride)
}

class MatTopScaleContextSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 2,
    sK = 2,
    cM = 4,
    cN = 8,
    cK = 32,
    busChannel = 2,
    channelWidth = 32,
    tcsrBanks = 8
  )

  private def csrInstWord(bank: Int, subAddr: Int, isRead: Boolean = false, rd: Int = 0): BigInt = {
    (BigInt(0x2) << 23) | (BigInt(bank) << 18) | (BigInt(subAddr) << 13) |
      (BigInt(if (isRead) 1 else 0) << 12) | (BigInt(rd) << 7)
  }

  private def matTaskInstWord(bank: Int, mma: Boolean = false): BigInt = {
    (BigInt(0x1) << 29) | (BigInt(bank) << 25) |
      (BigInt(if (mma) 0x1 else 0x0) << 12)
  }

  private def convTaskInstWord(bank: Int, mma: Boolean = false): BigInt = {
    (BigInt(0x1) << 29) | (BigInt(bank) << 25) |
      (BigInt(if (mma) 0x3 else 0x2) << 12)
  }

  private def setptrInstWord(bank: Int): BigInt = {
    (BigInt(0x1) << 29) | (BigInt(bank) << 25) | (BigInt(0x4) << 12)
  }

  private def initIO(dut: MatTopScaleContextHarness): Unit = {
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

  private def sendInst(
    dut: MatTopScaleContextHarness,
    instWord: BigInt,
    rs1: BigInt = 0,
    rs2: BigInt = 0,
    rd: BigInt = 0
  ): Unit = {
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

  private def writeCsr(dut: MatTopScaleContextHarness, bank: Int, subAddr: Int, data: BigInt): Unit = {
    sendInst(dut, csrInstWord(bank, subAddr), rd = data)
  }

  private def sendSetPtr(dut: MatTopScaleContextHarness, bank: Int, aBase: BigInt, bBase: BigInt): Unit = {
    sendInst(dut, setptrInstWord(bank), rs1 = aBase, rs2 = bBase)
  }

  private def pokeTaskForSnapshot(dut: MatTopScaleContextHarness, instWord: BigInt): Unit = {
    dut.io.instReq.valid.poke(true.B)
    dut.io.instReq.bits.instWord.poke(instWord.U)
    dut.io.instReq.bits.rs1Data.poke(0x10.U)
    dut.io.instReq.bits.rs2Data.poke(0x20.U)
    dut.io.instReq.bits.rdData.poke(0x30.U)
    dut.io.instReq.ready.expect(true.B)
    dut.ctgenCmdReady.expect(true.B)
    dut.ctgenCmdValid.expect(true.B)
  }

  behavior of "MatTop scale context snapshot"

  it should "snapshot same-group setptr bases into an MXFP8 conv task" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopScaleContextHarness(params)) { dut =>
      initIO(dut)
      writeCsr(dut, bank = 2, subAddr = 18, data = 6)
      sendSetPtr(dut, bank = 2, aBase = 0xabcde12345L, bBase = 0x777654321L)

      pokeTaskForSnapshot(dut, convTaskInstWord(bank = 2))
      dut.ctgenScaleEnable.expect(true.B)
      dut.ctgenAScaleBaseAddr.expect(0x12345.U)
      dut.ctgenBScaleBaseAddr.expect(0x54321.U)
    }
  }

  it should "keep setptr bases independent per group" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopScaleContextHarness(params)) { dut =>
      initIO(dut)
      writeCsr(dut, bank = 1, subAddr = 18, data = 6)
      writeCsr(dut, bank = 5, subAddr = 18, data = 6)
      sendSetPtr(dut, bank = 1, aBase = 0x11111, bBase = 0x22222)
      sendSetPtr(dut, bank = 5, aBase = 0x33333, bBase = 0x44444)

      pokeTaskForSnapshot(dut, convTaskInstWord(bank = 5))
      dut.ctgenAScaleBaseAddr.expect(0x33333.U)
      dut.ctgenBScaleBaseAddr.expect(0x44444.U)

      pokeTaskForSnapshot(dut, convTaskInstWord(bank = 1))
      dut.ctgenAScaleBaseAddr.expect(0x11111.U)
      dut.ctgenBScaleBaseAddr.expect(0x22222.U)
    }
  }

  it should "snapshot conv scale strides from CSR offsets 19 through 23" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopScaleContextHarness(params)) { dut =>
      initIO(dut)
      writeCsr(dut, bank = 3, subAddr = 18, data = 6)
      writeCsr(dut, bank = 3, subAddr = 19, data = 11)
      writeCsr(dut, bank = 3, subAddr = 20, data = 22)
      writeCsr(dut, bank = 3, subAddr = 21, data = 33)
      writeCsr(dut, bank = 3, subAddr = 22, data = 44)
      writeCsr(dut, bank = 3, subAddr = 23, data = 55)
      sendSetPtr(dut, bank = 3, aBase = 0x10000, bBase = 0x20000)

      pokeTaskForSnapshot(dut, convTaskInstWord(bank = 3))
      dut.ctgenScaleEnable.expect(true.B)
      dut.ctgenScaleWiStride.expect(11.U)
      dut.ctgenScaleHiStride.expect(22.U)
      dut.ctgenScaleWkStride.expect(33.U)
      dut.ctgenScaleHkStride.expect(44.U)
      dut.ctgenScaleCoStride.expect(55.U)
    }
  }

  it should "snapshot MAT scale strides with GEMM aliases and zero conv-only scale strides" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopScaleContextHarness(params)) { dut =>
      initIO(dut)
      writeCsr(dut, bank = 4, subAddr = 18, data = 6)
      writeCsr(dut, bank = 4, subAddr = 19, data = 0x19)
      writeCsr(dut, bank = 4, subAddr = 20, data = 0x20)
      writeCsr(dut, bank = 4, subAddr = 21, data = 0x21)
      writeCsr(dut, bank = 4, subAddr = 22, data = 0x22)
      writeCsr(dut, bank = 4, subAddr = 23, data = 0x23)
      sendSetPtr(dut, bank = 4, aBase = 0x40000, bBase = 0x50000)

      pokeTaskForSnapshot(dut, matTaskInstWord(bank = 4))
      dut.ctgenScaleEnable.expect(true.B)
      dut.ctgenAScaleBaseAddr.expect(0x40000.U)
      dut.ctgenBScaleBaseAddr.expect(0x50000.U)
      dut.ctgenScaleWiStride.expect(0x19.U)
      dut.ctgenScaleHiStride.expect(0.U)
      dut.ctgenScaleWkStride.expect(0.U)
      dut.ctgenScaleHkStride.expect(0.U)
      dut.ctgenScaleCoStride.expect(0x23.U)
    }
  }

  it should "disable scale context for BF16 tasks" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopScaleContextHarness(params)) { dut =>
      initIO(dut)
      writeCsr(dut, bank = 6, subAddr = 18, data = 2)
      sendSetPtr(dut, bank = 6, aBase = 0x60000, bBase = 0x70000)

      pokeTaskForSnapshot(dut, convTaskInstWord(bank = 6))
      dut.ctgenScaleEnable.expect(false.B)
      dut.ctgenAScaleBaseAddr.expect(0x60000.U)
      dut.ctgenBScaleBaseAddr.expect(0x70000.U)
    }
  }

  it should "disable scale for plain FP4 and enable it for MXFP4" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopScaleContextHarness(params)) { dut =>
      initIO(dut)
      writeCsr(dut, bank = 1, subAddr = 18, data = NeoMatDataType.fp4.litValue)
      sendSetPtr(dut, bank = 1, aBase = 0x11000, bBase = 0x12000)

      pokeTaskForSnapshot(dut, convTaskInstWord(bank = 1))
      dut.ctgenScaleEnable.expect(false.B)
    }

    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopScaleContextHarness(params)) { dut =>
      initIO(dut)
      writeCsr(dut, bank = 1, subAddr = 18, data = NeoMatDataType.mxfp4.litValue)
      sendSetPtr(dut, bank = 1, aBase = 0x11000, bBase = 0x12000)

      pokeTaskForSnapshot(dut, convTaskInstWord(bank = 1))
      dut.ctgenScaleEnable.expect(true.B)
    }
  }
}
