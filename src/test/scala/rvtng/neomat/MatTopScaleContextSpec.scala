/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: GEMM scale-context snapshots, setptr bank isolation, and block-plane strides.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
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

  val taskGenCmdValid = IO(Output(Bool()))
  val taskGenCmdReady = IO(Output(Bool()))
  val taskGenAScaleBaseAddr = IO(Output(UInt(params.addrWidth.W)))
  val taskGenBScaleBaseAddr = IO(Output(UInt(params.addrWidth.W)))
  val taskGenAScaleBlockStride = IO(Output(UInt(params.addrWidth.W)))
  val taskGenBScaleBlockStride = IO(Output(UInt(params.addrWidth.W)))

  taskGenCmdValid := BoringUtils.tapAndRead(inner.taskGen.cmdIn.valid)
  taskGenCmdReady := BoringUtils.tapAndRead(inner.taskGen.cmdIn.ready)
  taskGenAScaleBaseAddr := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.aScaleBaseAddr)
  taskGenBScaleBaseAddr := BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.bScaleBaseAddr)
  taskGenAScaleBlockStride :=
    BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.aScaleBlockStride)
  taskGenBScaleBlockStride :=
    BoringUtils.tapAndRead(inner.taskGen.cmdIn.bits.bScaleBlockStride)
}

class MatTopScaleContextSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = NeoMatTestSupport.smallMatTopParams
  private lazy val compiled = compileCached(
    cacheKey = "neomat-mat-top-scale-context",
    module = new MatTopScaleContextHarness(params)
  )

  private def initIO(dut: MatTopScaleContextHarness): Unit = {
    dut.io.instReq.valid.poke(false.B)
    dut.io.instReq.bits.instWord.poke(0.U)
    dut.io.instReq.bits.rs1Data.poke(0.U)
    dut.io.instReq.bits.rs2Data.poke(0.U)
    dut.io.instReq.bits.rdData.poke(0.U)
    dut.io.instResp.ready.poke(true.B)
    dut.io.sbComp.ready.poke(true.B)
    dut.io.uramIfs.foreach { channel =>
      channel.a.ready.poke(true.B)
      channel.d.valid.poke(false.B)
      channel.d.bits.id.poke(0.U)
      channel.d.bits.data.foreach(_.foreach(_.poke(0.U)))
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
    while (!dut.io.instReq.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
  }

  private def writeCsr(
    dut: MatTopScaleContextHarness,
    bank: Int,
    subAddr: Int,
    data: BigInt
  ): Unit =
    sendInst(dut, NeoMatTestSupport.matCsrInstWord(bank, subAddr), rd = data)

  private def sendSetPtr(
    dut: MatTopScaleContextHarness,
    bank: Int,
    aBase: BigInt,
    bBase: BigInt
  ): Unit =
    sendInst(dut, NeoMatTestSupport.setptrInstWord(bank), rs1 = aBase, rs2 = bBase)

  private def pokeGemmForSnapshot(
    dut: MatTopScaleContextHarness,
    bank: Int
  ): Unit = {
    dut.io.instReq.valid.poke(true.B)
    dut.io.instReq.bits.instWord.poke(NeoMatTestSupport.matTaskInstWord(bank).U)
    dut.io.instReq.bits.rs1Data.poke(0x10.U)
    dut.io.instReq.bits.rs2Data.poke(0x20.U)
    dut.io.instReq.bits.rdData.poke(0x30.U)
    dut.io.instReq.ready.expect(true.B)
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
    dut.taskGenCmdReady.expect(true.B)
    dut.taskGenCmdValid.expect(true.B)
  }

  private def scenario(
    name: String
  )(body: MatTopScaleContextHarness => Unit): (String, MatTopScaleContextHarness => Unit) =
    name -> { dut =>
      initIO(dut)
      withClue(s"$name: ")(body(dut))
    }

  behavior of "MatTop GEMM scale context snapshot"

  it should "snapshot bank-local scale bases and block-plane strides" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    compiled.runParallel(
      scenario("same-bank MXFP8 scale bases") { dut =>
        writeCsr(dut, bank = 2, subAddr = 18, data = NeoMatDataType.mxfp8E4M3.litValue)
        sendSetPtr(dut, bank = 2, aBase = 0xabcde12345L, bBase = 0x777654321L)

        pokeGemmForSnapshot(dut, bank = 2)
        dut.taskGenAScaleBaseAddr.expect(0x12345.U)
        dut.taskGenBScaleBaseAddr.expect(0x54321.U)
      },

      scenario("scale bases remain independent per bank") { dut =>
        writeCsr(dut, bank = 1, subAddr = 18, data = NeoMatDataType.mxfp8E4M3.litValue)
        writeCsr(dut, bank = 5, subAddr = 18, data = NeoMatDataType.mxfp8E4M3.litValue)
        sendSetPtr(dut, bank = 1, aBase = 0x11111, bBase = 0x22222)
        sendSetPtr(dut, bank = 5, aBase = 0x33333, bBase = 0x44444)

        pokeGemmForSnapshot(dut, bank = 5)
        dut.taskGenAScaleBaseAddr.expect(0x33333.U)
        dut.taskGenBScaleBaseAddr.expect(0x44444.U)

        dut.io.instReq.valid.poke(false.B)
        pokeGemmForSnapshot(dut, bank = 1)
        dut.taskGenAScaleBaseAddr.expect(0x11111.U)
        dut.taskGenBScaleBaseAddr.expect(0x22222.U)
      },

      scenario("offsets 19 and 23 select block-plane strides") { dut =>
        writeCsr(dut, bank = 4, subAddr = 18, data = NeoMatDataType.mxfp4.litValue)
        writeCsr(dut, bank = 4, subAddr = 19, data = 0x80)
        writeCsr(dut, bank = 4, subAddr = 20, data = 0xdead)
        writeCsr(dut, bank = 4, subAddr = 21, data = 0xbeef)
        writeCsr(dut, bank = 4, subAddr = 22, data = 0xface)
        writeCsr(dut, bank = 4, subAddr = 23, data = 0x40)
        sendSetPtr(dut, bank = 4, aBase = 0x40000, bBase = 0x50000)

        pokeGemmForSnapshot(dut, bank = 4)
        dut.taskGenAScaleBaseAddr.expect(0x40000.U)
        dut.taskGenBScaleBaseAddr.expect(0x50000.U)
        dut.taskGenAScaleBlockStride.expect(0x80.U)
        dut.taskGenBScaleBlockStride.expect(0x40.U)
      }
    )
  }
}
