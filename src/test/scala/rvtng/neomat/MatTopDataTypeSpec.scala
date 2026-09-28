/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: MatTop datatype packing, logical K indices, GEMM-only MX scales, and invalid-datatype no-ops.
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

  val taskGenCmdValid = IO(Output(Bool()))
  val taskGenCmdReady = IO(Output(Bool()))
  val taskGenDataType = IO(Output(UInt(NeoMatDataType.width.W)))
  val taskGenBf16 = IO(Output(Bool()))
  val taskGenTaskCi = IO(Output(UInt(params.MNKWidth.W)))
  val csrTaskRead = IO(Output(Bool()))
  val scoreboardIssue = IO(Output(Bool()))

  taskGenCmdValid := BoringUtils.tapAndRead(inner.taskGen.cmdIn.valid)
  taskGenCmdReady := BoringUtils.tapAndRead(inner.taskGen.cmdIn.ready)
  taskGenDataType := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.dataType)
  taskGenBf16 := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.bf16)
  taskGenTaskCi := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.taskCi)
  csrTaskRead := BoringUtils.tapAndRead(inner.csr.sel.read)
  scoreboardIssue := BoringUtils.tapAndRead(inner.sb.instIssue)
}

class MatTopDataTypeSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    tcsr = MatTcsrParams(),
    sM = 2,
    sN = 2,
    sK = 2,
    cM = 4,
    cN = 8,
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

  private def gemmTaskInstWord(bank: Int, mma: Boolean = false): BigInt =
    (BigInt(0x1) << 29) | (BigInt(bank) << 25) | (BigInt(if (mma) 1 else 0) << 12)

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
    dut.taskGenCmdReady.expect(true.B)
  }

  behavior of "MatTop datatype task packing"

  private def paired(aBase: Int, bBase: Int,
                     aMX: Boolean = false, bMX: Boolean = false): BigInt =
    BigInt(0x8000) |
      (BigInt((if (bMX) 0x20 else 0) | bBase) << 6) |
      BigInt((if (aMX) 0x20 else 0) | aBase)

  private val validConvCases = Seq(
    ("BF16", NeoMatDataType.bf16.litValue, true, 15),
    ("FP16", NeoMatDataType.fp16.litValue, false, 15),
    ("FP8 E4M3", NeoMatDataType.fp8E4M3.litValue, false, 15),
    ("FP4", NeoMatDataType.fp4.litValue, false, 15),
    ("SINT4", NeoMatDataType.sint4.litValue, false, 15),
    ("paired BF16/FP16", paired(0x12, 0x11), false, 15),
    ("paired S8/U8", paired(0x08, 0x09), false, 15),
    ("paired TF16/E4M3", paired(0x0a, 0x04), false, 15),
    ("paired E2M1/U4", paired(0x18, 0x1a), false, 15)
  )

  private val invalidConvCases = Seq(
    ("unsupported legacy FP32", NeoMatDataType.fp32.litValue),
    ("cross-class paired BF16/S8", paired(0x12, 0x08)),
    ("reserved paired BaseFormat", paired(0x0b, 0x0b)),
    ("MX-enabled paired FP16", paired(0x11, 0x11, aMX = true))
  )

  it should "reject scaled convolution without side effects and admit the same MX formats for GEMM" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    val scaledCases = Seq(
      "legacy MXFP8 E4M3" -> NeoMatDataType.mxfp8E4M3.litValue,
      "legacy MXFP8 E5M2" -> NeoMatDataType.mxfp8E5M2.litValue,
      "legacy MXFP4" -> NeoMatDataType.mxfp4.litValue
    ) ++ (for {
      (format, base) <- Seq("E4M3" -> 0x04, "E2M1" -> 0x18)
      (side, aMX, bMX) <- Seq(("A", true, false), ("B", false, true), ("AB", true, true))
    } yield s"paired $format MX on $side" -> paired(base, base, aMX, bMX))

    val scenarios = for {
      (name, dataType) <- scaledCases
      isConv <- Seq(true, false)
      accumulate <- Seq(false, true)
    } yield {
      val op = if (isConv) (if (accumulate) "conv2da" else "conv2d")
        else (if (accumulate) "mma" else "mm")
      s"$op $name" -> { dut: MatTopDataTypeHarness =>
        initIO(dut)
        withClue(s"$op $name: ") {
          for (offset <- 0 until 8) writeConvCsr(dut, 2, offset, 0)
          writeConvCsr(dut, bank = 2, subAddr = 18, data = dataType)
          val inst = if (isConv) convTaskInstWord(2, accumulate)
            else gemmTaskInstWord(2, accumulate)
          // A rejected task must complete even when every memory request is stalled.
          dut.io.uramIfs.foreach(_.a.ready.poke(false.B))
          sendInst(dut, inst, rs1 = 0x1000, rs2 = 0x2000, rd = 0x3000)
          if (isConv) {
            for (cycle <- 0 until 12) {
              dut.taskGenCmdValid.expect(false.B)
              dut.csrTaskRead.expect(false.B)
              dut.scoreboardIssue.expect(false.B)
              dut.io.uramIfs.foreach(_.a.valid.expect(false.B))
              dut.io.finish.expect((cycle == 0).B)
              dut.clock.step()
            }
          } else {
            dut.taskGenCmdReady.expect(true.B)
            dut.taskGenCmdValid.expect(true.B)
            dut.taskGenDataType.expect(dataType.U)
            dut.csrTaskRead.expect(true.B)
            dut.scoreboardIssue.expect(true.B)
            dut.io.finish.expect(false.B)
          }
        }
      }
    }
    compiled.runParallel(scenarios: _*)
  }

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
        for (offset <- 1 until 8) writeConvCsr(dut, 2, offset, 0)
        writeConvCsr(dut, bank = 2, subAddr = 0, data = 15)
        writeConvCsr(dut, bank = 2, subAddr = 18, data = dataType)

        pokeConvTask(dut, bank = 2)
        dut.taskGenCmdValid.expect(true.B)
        dut.taskGenDataType.expect(dataType.U)
        dut.taskGenBf16.expect(expectBf16.B)
        dut.taskGenTaskCi.expect(expectedTaskCi.U)
        dut.csrTaskRead.expect(true.B)
        }
      }

      for ((name, dataType) <- invalidConvCases; unitShape <- Seq(false, true)) {
        scenario(s"invalid conv datatype $name unitShape=$unitShape") { dut =>
        for (offset <- 1 until 8) writeConvCsr(dut, 2, offset, if (unitShape) 0 else 1)
        writeConvCsr(dut, bank = 2, subAddr = 0, data = if (unitShape) 0 else 15)
        writeConvCsr(dut, bank = 2, subAddr = 18, data = dataType)

        pokeConvTask(dut, bank = 2)
        dut.taskGenCmdValid.expect(false.B)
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
        dut.taskGenCmdValid.expect(false.B)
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
