/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: MatTop legacy/paired datatype packing and invalid-task no-op admission.
 * Notes: Keep the datatype matrix small and tied to implemented operand formats.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}

import scala.collection.mutable.ArrayBuffer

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
  val ctgenDataType = IO(Output(UInt(NeoMatDataType.width.W)))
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
  private lazy val compiled = compileCached(
    cacheKey = "neomat-mat-top-datatype",
    module = new MatTopDataTypeHarness(params)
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
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
    dut.ctgenCmdReady.expect(true.B)
  }

  behavior of "MatTop datatype task packing"

  private def paired(aBase: Int, bBase: Int,
                     aMX: Boolean = false, bMX: Boolean = false): BigInt =
    BigInt(0x8000) |
      (BigInt((if (bMX) 0x20 else 0) | bBase) << 6) |
      BigInt((if (aMX) 0x20 else 0) | aBase)

  private val validConvCases = Seq(
    ("BF16", NeoMatDataType.bf16.litValue, true, 32),
    ("FP16", NeoMatDataType.fp16.litValue, false, 32),
    ("FP8 E4M3", NeoMatDataType.fp8E4M3.litValue, false, 16),
    ("FP4", NeoMatDataType.fp4.litValue, false, 16),
    ("SINT4", NeoMatDataType.sint4.litValue, false, 16),
    ("paired BF16/FP16", paired(0x12, 0x11), false, 32),
    ("paired S8/U8", paired(0x08, 0x09), false, 16),
    ("paired TF16/E4M3", paired(0x0a, 0x04), false, 16),
    ("paired E2M1/U4", paired(0x18, 0x1a), false, 16)
  )

  private val invalidConvCases = Seq(
    ("unsupported legacy FP32", NeoMatDataType.fp32.litValue),
    ("cross-class paired BF16/S8", paired(0x12, 0x08)),
    ("reserved paired BaseFormat", paired(0x0b, 0x0b)),
    ("MX-enabled paired FP16", paired(0x11, 0x11, aMX = true))
  )

  it should "pack every supported datatype and retire invalid encodings as no-ops" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    val scenarios = ArrayBuffer.empty[(String, MatTopDataTypeHarness => Unit)]
    def scenario(name: String)(body: MatTopDataTypeHarness => Unit): Unit =
      scenarios += name -> { dut =>
        initIO(dut)
        withClue(s"$name: ")(body(dut))
      }

      validConvCases.foreach { case (name, dataType, expectBf16, expectedTaskCi) =>
        scenario(s"valid conv datatype $name") { dut =>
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

      invalidConvCases.foreach { case (name, dataType) =>
        scenario(s"invalid conv datatype $name") { dut =>
        writeConvCsr(dut, bank = 2, subAddr = 0, data = 16)
        writeConvCsr(dut, bank = 2, subAddr = 18, data = dataType)

        pokeConvTask(dut, bank = 2)
        dut.ctgenCmdValid.expect(false.B)
        dut.csrTaskRead.expect(false.B)
        dut.scoreboardIssue.expect(false.B)
        dut.io.finish.expect(true.B)
        dut.clock.step()
        dut.io.instReq.valid.poke(false.B)
        dut.scoreboardIssue.expect(false.B)
        }
      }

      scenario("reserved paired GEMM datatype") { dut =>
        writeConvCsr(dut, bank = 2, subAddr = 18,
          data = paired(0x0f, 0x0f))

        dut.io.instReq.valid.poke(true.B)
        dut.io.instReq.bits.instWord.poke(gemmTaskInstWord(bank = 2).U)
        dut.io.instReq.ready.expect(true.B)
        dut.clock.step()
        dut.io.instReq.valid.poke(false.B)
        dut.ctgenCmdValid.expect(false.B)
        dut.csrTaskRead.expect(false.B)
        dut.scoreboardIssue.expect(false.B)
        dut.io.finish.expect(true.B)
        dut.clock.step()
        dut.io.instReq.valid.poke(false.B)
        dut.scoreboardIssue.expect(false.B)
      }
    compiled.runParallel(scenarios.toSeq: _*)
  }
}
