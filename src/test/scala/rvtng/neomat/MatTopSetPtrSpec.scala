package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}

class MatTopSetPtrHarness(params: MatParams) extends Module {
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

  val scaleABasePtrs = IO(Output(Vec(params.tcsrBanks, UInt(params.addrWidth.W))))
  val scaleBBasePtrs = IO(Output(Vec(params.tcsrBanks, UInt(params.addrWidth.W))))

  scaleABasePtrs := BoringUtils.tapAndRead(inner.scaleABasePtrs)
  scaleBBasePtrs := BoringUtils.tapAndRead(inner.scaleBBasePtrs)
}

class MatTopSetPtrSpec extends AnyFlatSpec with ChiselSim {
  private val params = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 2,
    sK = 2,
    cM = 2,
    cN = 2,
    cK = 32,
    busChannel = 2,
    channelWidth = 32,
    tcsrBanks = 8
  )

  private def setptrInstWord(bank: Int): BigInt = {
    (BigInt(0x1) << 29) | (BigInt(bank) << 25) | (BigInt(0x4) << 12)
  }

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
    dut.io.instReq.bits.instWord.poke(setptrInstWord(bank).U)
    dut.io.instReq.bits.rs1Data.poke(aBase.U)
    dut.io.instReq.bits.rs2Data.poke(bBase.U)
    dut.io.instReq.bits.rdData.poke(0.U)
    var waitCycles = 0
    while (!dut.io.instReq.ready.peek().litToBoolean) {
      dut.clock.step()
      waitCycles += 1
      assert(waitCycles < 20, "timed out waiting for MatTop setptr ready")
    }
    dut.io.instReq.ready.expect(true.B)
    expectNoVisibleSideEffects(dut)
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
    expectNoVisibleSideEffects(dut)
  }

  behavior of "MatTop setptr support"

  it should "accept setptr without response, scoreboard completion, or memory traffic" in {
    simulate(new MatTopSetPtrHarness(params)) { dut =>
      initIO(dut)
      sendSetPtr(dut, bank = 2, aBase = 0xabcde12345L, bBase = 0x777654321L)

      dut.scaleABasePtrs(2).expect(0x12345.U)
      dut.scaleBBasePtrs(2).expect(0x54321.U)
      expectNoVisibleSideEffects(dut)
    }
  }

  it should "save and overwrite hidden A/B scale pointers independently per group" in {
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
}
