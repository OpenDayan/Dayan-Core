/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: MatTop datatype packing and pre-admission rejection of scaled Conv/reserved tasks.
 * Notes: Keep the datatype matrix small and tied to supported NeoMatDataType values.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}

class MatTopDataTypeHarness(params: MatParams) extends Module {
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
  val ctgenDataType = IO(Output(UInt(8.W)))
  val ctgenBf16 = IO(Output(Bool()))
  val ctgenTaskCi = IO(Output(UInt(params.MNKWidth.W)))
  val csrTaskRead = IO(Output(Bool()))
  val scoreboardIssue = IO(Output(Bool()))

  ctgenCmdValid := BoringUtils.tapAndRead(inner.ctgen.cmdIn.valid)
  ctgenCmdReady := BoringUtils.tapAndRead(inner.ctgen.cmdIn.ready)
  ctgenDataType := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.dataType)
  ctgenBf16 := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.bf16)
  ctgenTaskCi := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.taskCi)
  csrTaskRead := BoringUtils.tapAndRead(inner.csr.sel.read)
  scoreboardIssue := BoringUtils.tapAndRead(inner.sb.instIssue)
}

class MatTopDataTypeSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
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

  private def gemmTaskInstWord(bank: Int): BigInt =
    (BigInt(0x1) << 29) | (BigInt(bank) << 25)

  private def initIO(dut: MatTopDataTypeHarness): Unit = {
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
    dut: MatTopDataTypeHarness,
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

  private def writeConvCsr(dut: MatTopDataTypeHarness, bank: Int, subAddr: Int, data: BigInt): Unit = {
    sendInst(dut, csrInstWord(bank, subAddr), rd = data)
  }

  private def pokeConvTask(dut: MatTopDataTypeHarness, bank: Int): Unit = {
    dut.io.instReq.valid.poke(true.B)
    dut.io.instReq.bits.instWord.poke(convTaskInstWord(bank).U)
    dut.io.instReq.bits.rs1Data.poke(0x10.U)
    dut.io.instReq.bits.rs2Data.poke(0x20.U)
    dut.io.instReq.bits.rdData.poke(0x30.U)
    dut.io.instReq.ready.expect(true.B)
    dut.ctgenCmdReady.expect(true.B)
  }

  behavior of "MatTop datatype task packing"

  Seq(
    ("BF16", NeoMatDataType.bf16.litValue, true, 32),
    ("FP16", NeoMatDataType.fp16.litValue, false, 32),
    ("FP8 E4M3", NeoMatDataType.fp8E4M3.litValue, false, 16),
    ("FP4", NeoMatDataType.fp4.litValue, false, 16),
    ("SINT4", NeoMatDataType.sint4.litValue, false, 16)
  ).foreach { case (name, dataType, expectBf16, expectedTaskCi) =>
    it should s"pack $name datatype metadata into a conv task" in {
      NeomatSramTestUtils.resetSramProtoDefinitions()
      simulate(new MatTopDataTypeHarness(params)) { dut =>
        initIO(dut)
        writeConvCsr(dut, bank = 2, subAddr = 0, data = 16)
        writeConvCsr(dut, bank = 2, subAddr = 18, data = dataType)

        pokeConvTask(dut, bank = 2)
        dut.ctgenCmdValid.expect(true.B)
        dut.ctgenDataType.expect(dataType.U)
        dut.ctgenBf16.expect(expectBf16.B)
        dut.ctgenTaskCi.expect(expectedTaskCi.U)
        dut.csrTaskRead.expect(true.B)
      }
    }
  }

  Seq(
    ("MXFP8 E4M3 Conv", NeoMatDataType.mxfp8E4M3.litValue),
    ("MXFP4 Conv", NeoMatDataType.mxfp4.litValue),
    ("reserved MXFP8 E5M2 Conv", NeoMatDataType.mxfp8E5M2.litValue)
  ).foreach { case (name, dataType) =>
    it should s"consume $name as illegal without task admission" in {
      NeomatSramTestUtils.resetSramProtoDefinitions()
      simulate(new MatTopDataTypeHarness(params)) { dut =>
        initIO(dut)
        writeConvCsr(dut, bank = 2, subAddr = 0, data = 16)
        writeConvCsr(dut, bank = 2, subAddr = 18, data = dataType)

        pokeConvTask(dut, bank = 2)
        dut.ctgenCmdValid.expect(false.B)
        dut.csrTaskRead.expect(false.B)
        dut.scoreboardIssue.expect(false.B)
        dut.clock.step()
        dut.io.instReq.valid.poke(false.B)
        dut.scoreboardIssue.expect(false.B)
      }
    }
  }

  it should "consume reserved MXFP8 E5M2 GEMM without task admission" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopDataTypeHarness(params)) { dut =>
      initIO(dut)
      writeConvCsr(dut, bank = 2, subAddr = 18,
        data = NeoMatDataType.mxfp8E5M2.litValue)

      dut.io.instReq.valid.poke(true.B)
      dut.io.instReq.bits.instWord.poke(gemmTaskInstWord(bank = 2).U)
      dut.io.instReq.ready.expect(true.B)
      dut.ctgenCmdValid.expect(false.B)
      dut.csrTaskRead.expect(false.B)
      dut.scoreboardIssue.expect(false.B)
      dut.clock.step()
      dut.io.instReq.valid.poke(false.B)
      dut.scoreboardIssue.expect(false.B)
    }
  }
}
