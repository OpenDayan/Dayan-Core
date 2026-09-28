/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: MatTop GEMM/MMA CSR aliases packed into the unified MatTaskGen command.
 * Notes: This protects the non-conv MAT path while MatTaskGen remains the shared backend.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}

class MatTopMatCommandHarness(params: MatParams) extends Module {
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
  val taskGenBF16 = IO(Output(Bool()))
  val taskGenMMA = IO(Output(Bool()))
  val taskGenABase = IO(Output(UInt(params.addrWidth.W)))
  val taskGenBBase = IO(Output(UInt(params.addrWidth.W)))
  val taskGenCBase = IO(Output(UInt(params.addrWidth.W)))
  val taskGenWiStride = IO(Output(UInt(params.addrWidth.W)))
  val taskGenHiStride = IO(Output(UInt(params.addrWidth.W)))
  val taskGenCoStride = IO(Output(UInt(params.addrWidth.W)))
  val taskGenWkStride = IO(Output(UInt(params.addrWidth.W)))
  val taskGenHkStride = IO(Output(UInt(params.addrWidth.W)))
  val taskGenHoStride = IO(Output(UInt(params.addrWidth.W)))
  val taskGenWoStride = IO(Output(UInt(params.addrWidth.W)))
  val taskGenTaskHi = IO(Output(UInt(params.MNKWidth.W)))
  val taskGenTaskWi = IO(Output(UInt(params.MNKWidth.W)))
  val taskGenTaskCi = IO(Output(UInt(params.MNKWidth.W)))
  val taskGenTaskCo = IO(Output(UInt(params.MNKWidth.W)))
  val taskGenTaskHk = IO(Output(UInt(params.MNKWidth.W)))
  val taskGenTaskWk = IO(Output(UInt(params.MNKWidth.W)))
  val taskGenTaskHo = IO(Output(UInt(params.MNKWidth.W)))
  val taskGenTaskWo = IO(Output(UInt(params.MNKWidth.W)))
  val taskGenStrideH = IO(Output(UInt(params.tcsr.convCtrlWidth.W)))
  val taskGenStrideW = IO(Output(UInt(params.tcsr.convCtrlWidth.W)))
  val taskGenDilationH = IO(Output(UInt(params.tcsr.convCtrlWidth.W)))
  val taskGenDilationW = IO(Output(UInt(params.tcsr.convCtrlWidth.W)))
  val taskGenPadU = IO(Output(UInt(params.tcsr.convCtrlWidth.W)))
  val taskGenPadL = IO(Output(UInt(params.tcsr.convCtrlWidth.W)))

  taskGenCmdValid := BoringUtils.tapAndRead(inner.taskGen.cmdIn.valid)
  taskGenCmdReady := BoringUtils.tapAndRead(inner.taskGen.cmdIn.ready)
  taskGenDataType := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.dataType)
  taskGenBF16 := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.bf16)
  taskGenMMA := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.mma)
  taskGenABase := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.aBaseAddr)
  taskGenBBase := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.bBaseAddr)
  taskGenCBase := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.cBaseAddr)
  taskGenWiStride := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.wiStride)
  taskGenHiStride := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.hiStride)
  taskGenCoStride := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.coStride)
  taskGenWkStride := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.wkStride)
  taskGenHkStride := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.hkStride)
  taskGenHoStride := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.hoStride)
  taskGenWoStride := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.woStride)
  taskGenTaskHi := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.taskHi)
  taskGenTaskWi := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.taskWi)
  taskGenTaskCi := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.taskCi)
  taskGenTaskCo := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.taskCo)
  taskGenTaskHk := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.taskHk)
  taskGenTaskWk := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.taskWk)
  taskGenTaskHo := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.taskHo)
  taskGenTaskWo := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.taskWo)
  taskGenStrideH := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.strideH)
  taskGenStrideW := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.strideW)
  taskGenDilationH := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.dilationH)
  taskGenDilationW := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.dilationW)
  taskGenPadU := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.padU)
  taskGenPadL := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.padL)
}

class MatTopMatCommandSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = NeoMatTestSupport.smallMatTopParams
  private lazy val compiled = compileCached(
    cacheKey = "neomat-mat-top-mat-command",
    module = new MatTopMatCommandHarness(params)
  )

  private def initIO(dut: MatTopMatCommandHarness): Unit = {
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
    dut: MatTopMatCommandHarness,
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

  private def writeCsr(dut: MatTopMatCommandHarness, bank: Int, subAddr: Int, data: BigInt): Unit = {
    sendInst(dut, NeoMatTestSupport.matCsrInstWord(bank, subAddr), rd = data)
  }

  private def pokeTaskForSnapshot(dut: MatTopMatCommandHarness, instWord: BigInt): Unit = {
    dut.io.instReq.valid.poke(true.B)
    dut.io.instReq.bits.instWord.poke(instWord.U)
    dut.io.instReq.bits.rs1Data.poke(0x100.U)
    dut.io.instReq.bits.rs2Data.poke(0x200.U)
    dut.io.instReq.bits.rdData.poke(0x300.U)
    dut.io.instReq.ready.expect(true.B)
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
    dut.taskGenCmdReady.expect(true.B)
    dut.taskGenCmdValid.expect(true.B)
  }

  private def scenario(
    name: String
  )(body: MatTopMatCommandHarness => Unit): (String, MatTopMatCommandHarness => Unit) =
    name -> { dut =>
      initIO(dut)
      withClue(s"$name: ")(body(dut))
    }

  behavior of "MatTop MAT command packing"

  it should "preserve zero and maximum GEMM encodings as logical terminal indices" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    val scenarios = for {
      encoded <- Seq(0, 0xfffff)
      format <- Seq(NeoMatDataType.bf16.litValue, NeoMatDataType.fp8E4M3.litValue,
        NeoMatDataType.fp4.litValue)
    } yield scenario(s"GEMM encoding=$encoded format=$format") { dut =>
      for (offset <- Seq(0, 3, 7)) writeCsr(dut, 0, offset, encoded)
      writeCsr(dut, 0, 18, format)
      pokeTaskForSnapshot(dut, NeoMatTestSupport.matTaskInstWord(0))
      dut.taskGenTaskWi.expect(encoded.U)
      dut.taskGenTaskWo.expect(encoded.U)
      dut.taskGenTaskCo.expect(encoded.U)
      dut.taskGenTaskCi.expect(encoded.U)
      dut.taskGenTaskHi.expect(0.U)
      dut.taskGenTaskHk.expect(0.U)
      dut.taskGenTaskWk.expect(0.U)
      dut.taskGenTaskHo.expect(0.U)
    }
    compiled.runParallel(scenarios: _*)
  }

  it should "pack GEMM aliases and preserve the MMA mode bit" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    compiled.runParallel(
      scenario("twenty-bit strides zero extend into the physical address path") { dut =>
        writeCsr(dut, 0, 0, 15)
        writeCsr(dut, 0, 3, 0)
        writeCsr(dut, 0, 7, 0)
        writeCsr(dut, 0, 18, NeoMatDataType.bf16.litValue)
        writeCsr(dut, 0, 8, 0x1fffff)
        writeCsr(dut, 0, 12, 0x180000)
        writeCsr(dut, 0, 13, 0x100004)
        pokeTaskForSnapshot(dut, NeoMatTestSupport.matTaskInstWord(0))
        dut.taskGenWiStride.expect(0xfffff.U)
        dut.taskGenCoStride.expect(0x80000.U)
        dut.taskGenWoStride.expect(4.U)
      },

      scenario("BF16 GEMM CSR aliases") { dut =>
        writeCsr(dut, bank = 0, subAddr = 0, data = 15)  // K -> 16 logical BF16 elements
        writeCsr(dut, bank = 0, subAddr = 3, data = 7)   // M -> 8 columns
        writeCsr(dut, bank = 0, subAddr = 7, data = 3)   // N -> 4 columns
        writeCsr(dut, bank = 0, subAddr = 8, data = 64)  // AStride
        writeCsr(dut, bank = 0, subAddr = 12, data = 96) // BStride
        writeCsr(dut, bank = 0, subAddr = 13, data = 32) // CStride
        writeCsr(dut, bank = 0, subAddr = 18, data = NeoMatDataType.bf16.litValue)

        pokeTaskForSnapshot(dut, NeoMatTestSupport.matTaskInstWord(bank = 0, mma = false))

        dut.taskGenDataType.expect(NeoMatDataType.bf16)
        dut.taskGenBF16.expect(true.B)
        dut.taskGenMMA.expect(false.B)
        dut.taskGenTaskHi.expect(0.U)
        dut.taskGenTaskWi.expect(7.U)
        dut.taskGenTaskCi.expect(15.U)
        dut.taskGenTaskCo.expect(3.U)
        dut.taskGenTaskHk.expect(0.U)
        dut.taskGenTaskWk.expect(0.U)
        dut.taskGenTaskHo.expect(0.U)
        dut.taskGenTaskWo.expect(7.U)
        dut.taskGenWiStride.expect(64.U)
        dut.taskGenCoStride.expect(96.U)
        dut.taskGenWoStride.expect(32.U)
        dut.taskGenHiStride.expect(0.U)
        dut.taskGenWkStride.expect(0.U)
        dut.taskGenHkStride.expect(0.U)
        dut.taskGenHoStride.expect(0.U)
        dut.taskGenStrideH.expect(1.U)
        dut.taskGenStrideW.expect(1.U)
        dut.taskGenDilationH.expect(1.U)
        dut.taskGenDilationW.expect(1.U)
        dut.taskGenPadU.expect(0.U)
        dut.taskGenPadL.expect(0.U)
      },

      scenario("host-encoded MAT accumulation") { dut =>
        writeCsr(dut, bank = 1, subAddr = 0, data = 31)
        writeCsr(dut, bank = 1, subAddr = 3, data = 1)
        writeCsr(dut, bank = 1, subAddr = 7, data = 1)
        writeCsr(dut, bank = 1, subAddr = 18, data = NeoMatDataType.bf16.litValue)

        pokeTaskForSnapshot(dut, NeoMatTestSupport.matTaskInstWord(bank = 1, mma = true))

        dut.taskGenMMA.expect(true.B)
        dut.taskGenTaskCi.expect(31.U)
      }
    )
  }
}
