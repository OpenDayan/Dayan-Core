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

class MatTopSetPtrSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = NeoMatTestSupport.smallMatTopParams
  private lazy val compiled = compileCached(
    cacheKey = "neomat-mat-top-setptr",
    module = new MatTopSetPtrHarness(params)
  )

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
    dut.clock.step()
    expectNoVisibleSideEffects(dut)
  }

  private def scenario(
    name: String
  )(body: MatTopSetPtrHarness => Unit): (String, MatTopSetPtrHarness => Unit) =
    name -> { dut =>
      initIO(dut)
      withClue(s"$name: ")(body(dut))
    }

  behavior of "MatTop setptr support"

  it should "cover setptr side effects, bank isolation, and illegal decode" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    compiled.runParallel(
      scenario("setptr has no visible side effects") { dut =>
        sendSetPtr(dut, bank = 2, aBase = 0xabcde12345L, bBase = 0x777654321L)

        dut.scaleABasePtrs(2).expect(0x12345.U)
        dut.scaleBBasePtrs(2).expect(0x54321.U)
        expectNoVisibleSideEffects(dut)
      },

      scenario("hidden A/B pointers remain bank-local") { dut =>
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
      },

      scenario("illegal decode is registered and discarded") { dut =>
        val illegalInstruction = BigInt("12345678deadbeef", 16)
        dut.io.instReq.valid.poke(true.B)
        dut.io.instReq.bits.instWord.poke(illegalInstruction.U)
        dut.io.instReq.ready.expect(true.B)
        expectNoVisibleSideEffects(dut)

        dut.clock.step()
        dut.io.instReq.valid.poke(false.B)
        expectNoVisibleSideEffects(dut)
        dut.clock.step()
        expectNoVisibleSideEffects(dut)
      },

      scenario("four instructions buffer behind a stalled CSR read and retire in order") { dut =>
        dut.io.instResp.ready.poke(false.B)
        for (rd <- 1 to 2) {
          dut.io.instReq.valid.poke(true.B)
          dut.io.instReq.bits.instWord.poke(
            NeoMatTestSupport.matCsrInstWord(bank = 0, subAddr = 0, isRead = true, rd = rd).U)
          dut.io.instReq.ready.expect(true.B)
          dut.clock.step()
        }
        dut.io.instReq.valid.poke(false.B)
        dut.clock.step()
        dut.io.instResp.valid.expect(true.B)

        // The third read stalls at the FIFO head behind the two held responses.
        dut.io.instReq.valid.poke(true.B)
        dut.io.instReq.bits.instWord.poke(
          NeoMatTestSupport.matCsrInstWord(bank = 0, subAddr = 0, isRead = true, rd = 3).U)
        dut.io.instReq.ready.expect(true.B)
        dut.clock.step()
        for (value <- 1 to 3) {
          dut.io.instReq.bits.instWord.poke(NeoMatTestSupport.setptrInstWord(bank = 2).U)
          dut.io.instReq.bits.rs1Data.poke(value.U)
          dut.io.instReq.bits.rs2Data.poke((value + 10).U)
          dut.io.instReq.ready.expect(true.B)
          dut.clock.step()
        }
        for (_ <- 0 until 4) {
          dut.io.instReq.ready.expect(false.B)
          dut.scaleABasePtrs(2).expect(0.U)
          dut.scaleBBasePtrs(2).expect(0.U)
          dut.clock.step()
        }

        dut.io.instReq.valid.poke(false.B)
        dut.io.instResp.ready.poke(true.B)
        var pointerValues = Vector.empty[BigInt]
        var responseRds = Vector.empty[BigInt]
        for (_ <- 0 until 16) {
          val value = dut.scaleABasePtrs(2).peek().litValue
          if (value != 0 && pointerValues.lastOption != Some(value)) {
            pointerValues :+= value
            dut.scaleBBasePtrs(2).expect((value + 10).U)
          }
          if (dut.io.instResp.valid.peek().litToBoolean) {
            responseRds :+= dut.io.instResp.bits.rd.peek().litValue
          }
          dut.clock.step()
        }
        assert(pointerValues == Vector(1, 2, 3))
        assert(responseRds == Vector(1, 2, 3))
        dut.io.instReq.ready.expect(true.B)
        expectNoVisibleSideEffects(dut)
      }
    )
  }
}
