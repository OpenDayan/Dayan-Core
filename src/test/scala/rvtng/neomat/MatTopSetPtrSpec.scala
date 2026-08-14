/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: MatTop setptr side effects, address-width masking, hidden scale pointers, and bank isolation.
 * Notes: Setptr must stay invisible to response, scoreboard, and memory side effects.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}
import rvtng.utils.RVTIntRequest

class MatTopSetPtrHarness(params: MatParams) extends Module {
  private val inner = Module(new MatTop(params))

  val io = IO(new Bundle {
    val instReq = Flipped(Decoupled(new TensorInst))
    val instResp = Decoupled(new TensorResp)
    val sbComp = Decoupled(new ScoreboardComp())
    val finish = Output(Bool())
    val decodeError = Output(new RVTIntRequest)
    val uramIfs = MixedVec(inner.io.uramIfs.map(_.cloneType))
  })

  inner.io.instReq <> io.instReq
  inner.io.instResp <> io.instResp
  inner.io.sbComp <> io.sbComp
  inner.io.uramIfs <> io.uramIfs
  io.finish := inner.io.finish
  io.decodeError := inner.io.decodeError

  val scaleABasePtrs = IO(Output(Vec(params.tcsrBanks, UInt(params.addrWidth.W))))
  val scaleBBasePtrs = IO(Output(Vec(params.tcsrBanks, UInt(params.addrWidth.W))))

  scaleABasePtrs := BoringUtils.tapAndRead(inner.scaleABasePtrs)
  scaleBBasePtrs := BoringUtils.tapAndRead(inner.scaleBBasePtrs)
}

class MatTopSetPtrSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = NeoMatTestSupport.smallMatTopParams

  private def initIO(dut: MatTopSetPtrHarness): Unit = {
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

  private def expectNoVisibleSideEffects(dut: MatTopSetPtrHarness): Unit = {
    dut.io.instResp.valid.expect(false.B)
    dut.io.sbComp.valid.expect(false.B)
    dut.io.uramIfs.foreach(_.a.valid.expect(false.B))
  }

  private def sendSetPtr(dut: MatTopSetPtrHarness, bank: Int, aBase: BigInt, bBase: BigInt): Unit = {
    dut.io.instReq.valid.poke(true.B)
    dut.io.instReq.bits.instWord.poke(NeoMatTestSupport.setptrInstWord(bank).U)
    dut.io.instReq.bits.rs1Data.poke(aBase.U)
    dut.io.instReq.bits.rs2Data.poke(bBase.U)
    dut.io.instReq.bits.rdData.poke(0.U)
    dut.io.instReq.ready.expect(true.B)
    expectNoVisibleSideEffects(dut)
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
    expectNoVisibleSideEffects(dut)
  }

  behavior of "MatTop setptr support"

  it should "accept setptr without response, scoreboard completion, or memory traffic" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopSetPtrHarness(params)) { dut =>
      initIO(dut)
      sendSetPtr(dut, bank = 2, aBase = 0xabcde12345L, bBase = 0x777654321L)

      dut.scaleABasePtrs(2).expect(0x12345.U)
      dut.scaleBBasePtrs(2).expect(0x54321.U)
      expectNoVisibleSideEffects(dut)
    }
  }

  it should "save and overwrite hidden A/B scale pointers independently per group" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopSetPtrHarness(params)) { dut =>
      initIO(dut)
      sendSetPtr(dut, bank = 2, aBase = 0x11111, bBase = 0x22222)
      sendSetPtr(dut, bank = 5, aBase = 0x33333, bBase = 0x44444)

      dut.scaleABasePtrs(2).expect(0x11111.U)
      dut.scaleBBasePtrs(2).expect(0x22222.U)
      dut.scaleABasePtrs(5).expect(0x33333.U)
      dut.scaleBBasePtrs(5).expect(0x44444.U)

      sendSetPtr(dut, bank = 2, aBase = 0xaaaaa, bBase = 0xbbbbb)
      dut.scaleABasePtrs(2).expect(0xaaaaa.U)
      dut.scaleBBasePtrs(2).expect(0xbbbbb.U)
      dut.scaleABasePtrs(5).expect(0x33333.U)
      dut.scaleBBasePtrs(5).expect(0x44444.U)
      expectNoVisibleSideEffects(dut)
    }
  }

  it should "report and discard illegal decode requests" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopSetPtrHarness(params)) { dut =>
      initIO(dut)

      val illegalInstruction = BigInt("12345678deadbeef", 16)
      dut.io.instReq.valid.poke(true.B)
      dut.io.instReq.bits.instWord.poke(illegalInstruction.U)
      dut.io.instReq.ready.expect(true.B)
      dut.io.decodeError.valid.expect(true.B)
      dut.io.decodeError.info.expect("hdeadbeef".U)
      expectNoVisibleSideEffects(dut)

      dut.clock.step()
      dut.io.instReq.valid.poke(false.B)
      dut.io.decodeError.valid.expect(false.B)
      expectNoVisibleSideEffects(dut)
    }
  }
}
