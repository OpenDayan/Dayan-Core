/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: MatTop GEMM/MMA CSR aliases packed into the unified ConvTaskGen command.
 * Notes: This protects the non-conv MAT path while ConvTaskGen remains the shared backend.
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

  val ctgenCmdValid = IO(Output(Bool()))
  val ctgenCmdReady = IO(Output(Bool()))
  val ctgenDataType = IO(Output(UInt(NeoMatDataType.width.W)))
  val ctgenBF16 = IO(Output(Bool()))
  val ctgenMMA = IO(Output(Bool()))
  val ctgenWiStride = IO(Output(UInt(params.addrWidth.W)))
  val ctgenHiStride = IO(Output(UInt(params.addrWidth.W)))
  val ctgenCoStride = IO(Output(UInt(params.addrWidth.W)))
  val ctgenWkStride = IO(Output(UInt(params.addrWidth.W)))
  val ctgenHkStride = IO(Output(UInt(params.addrWidth.W)))
  val ctgenHoStride = IO(Output(UInt(params.addrWidth.W)))
  val ctgenWoStride = IO(Output(UInt(params.addrWidth.W)))
  val ctgenTaskHi = IO(Output(UInt(params.MNKWidth.W)))
  val ctgenTaskWi = IO(Output(UInt(params.MNKWidth.W)))
  val ctgenTaskCi = IO(Output(UInt(params.MNKWidth.W)))
  val ctgenTaskCo = IO(Output(UInt(params.MNKWidth.W)))
  val ctgenTaskHk = IO(Output(UInt(params.MNKWidth.W)))
  val ctgenTaskWk = IO(Output(UInt(params.MNKWidth.W)))
  val ctgenTaskHo = IO(Output(UInt(params.MNKWidth.W)))
  val ctgenTaskWo = IO(Output(UInt(params.MNKWidth.W)))
  val ctgenStrideH = IO(Output(UInt(params.MNKWidth.W)))
  val ctgenStrideW = IO(Output(UInt(params.MNKWidth.W)))
  val ctgenDilationH = IO(Output(UInt(params.MNKWidth.W)))
  val ctgenDilationW = IO(Output(UInt(params.MNKWidth.W)))
  val ctgenPadU = IO(Output(UInt(params.MNKWidth.W)))
  val ctgenPadL = IO(Output(UInt(params.MNKWidth.W)))

  ctgenCmdValid := BoringUtils.tapAndRead(inner.ctgen.cmdIn.valid)
  ctgenCmdReady := BoringUtils.tapAndRead(inner.ctgen.cmdIn.ready)
  ctgenDataType := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.dataType)
  ctgenBF16 := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.bf16)
  ctgenMMA := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.mma)
  ctgenWiStride := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.wiStride)
  ctgenHiStride := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.hiStride)
  ctgenCoStride := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.coStride)
  ctgenWkStride := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.wkStride)
  ctgenHkStride := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.hkStride)
  ctgenHoStride := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.hoStride)
  ctgenWoStride := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.woStride)
  ctgenTaskHi := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.taskHi)
  ctgenTaskWi := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.taskWi)
  ctgenTaskCi := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.taskCi)
  ctgenTaskCo := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.taskCo)
  ctgenTaskHk := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.taskHk)
  ctgenTaskWk := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.taskWk)
  ctgenTaskHo := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.taskHo)
  ctgenTaskWo := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.taskWo)
  ctgenStrideH := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.strideH)
  ctgenStrideW := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.strideW)
  ctgenDilationH := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.dilationH)
  ctgenDilationW := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.dilationW)
  ctgenPadU := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.padU)
  ctgenPadL := BoringUtils.tapAndRead(inner.ctgen.cmdIn.bits.padL)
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
    dut.ctgenCmdReady.expect(true.B)
    dut.ctgenCmdValid.expect(true.B)
  }

  private def scenario(
    name: String
  )(body: MatTopMatCommandHarness => Unit): (String, MatTopMatCommandHarness => Unit) =
    name -> { dut =>
      initIO(dut)
      withClue(s"$name: ")(body(dut))
    }

  behavior of "MatTop MAT command packing"

  it should "pack GEMM aliases and preserve the MMA mode bit" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    compiled.runParallel(
      scenario("BF16 GEMM CSR aliases") { dut =>
        writeCsr(dut, bank = 0, subAddr = 0, data = 15)  // K -> 32 BF16 bytes
        writeCsr(dut, bank = 0, subAddr = 3, data = 7)   // M -> 8 columns
        writeCsr(dut, bank = 0, subAddr = 7, data = 3)   // N -> 4 columns
        writeCsr(dut, bank = 0, subAddr = 8, data = 64)  // AStride
        writeCsr(dut, bank = 0, subAddr = 12, data = 96) // BStride
        writeCsr(dut, bank = 0, subAddr = 13, data = 32) // CStride
        writeCsr(dut, bank = 0, subAddr = 18, data = NeoMatDataType.bf16.litValue)

        pokeTaskForSnapshot(dut, NeoMatTestSupport.matTaskInstWord(bank = 0, mma = false))

        dut.ctgenDataType.expect(NeoMatDataType.bf16)
        dut.ctgenBF16.expect(true.B)
        dut.ctgenMMA.expect(false.B)
        dut.ctgenTaskHi.expect(1.U)
        dut.ctgenTaskWi.expect(8.U)
        dut.ctgenTaskCi.expect(32.U)
        dut.ctgenTaskCo.expect(4.U)
        dut.ctgenTaskHk.expect(1.U)
        dut.ctgenTaskWk.expect(1.U)
        dut.ctgenTaskHo.expect(1.U)
        dut.ctgenTaskWo.expect(8.U)
        dut.ctgenWiStride.expect(64.U)
        dut.ctgenCoStride.expect(96.U)
        dut.ctgenWoStride.expect(32.U)
        dut.ctgenHiStride.expect(0.U)
        dut.ctgenWkStride.expect(0.U)
        dut.ctgenHkStride.expect(0.U)
        dut.ctgenHoStride.expect(0.U)
        dut.ctgenStrideH.expect(1.U)
        dut.ctgenStrideW.expect(1.U)
        dut.ctgenDilationH.expect(1.U)
        dut.ctgenDilationW.expect(1.U)
        dut.ctgenPadU.expect(0.U)
        dut.ctgenPadL.expect(0.U)
      },

      scenario("host-encoded MAT accumulation") { dut =>
        writeCsr(dut, bank = 1, subAddr = 0, data = 31)
        writeCsr(dut, bank = 1, subAddr = 3, data = 1)
        writeCsr(dut, bank = 1, subAddr = 7, data = 1)
        writeCsr(dut, bank = 1, subAddr = 18, data = NeoMatDataType.bf16.litValue)

        pokeTaskForSnapshot(dut, NeoMatTestSupport.matTaskInstWord(bank = 1, mma = true))

        dut.ctgenMMA.expect(true.B)
        dut.ctgenTaskCi.expect(64.U)
      }
    )
  }
}
