/*
 * NeoMat Chisel test metadata
 * Tier: Regression
 * Covers: integrated ConvTaskGen real-shape flow, PP/writeback ordering, backpressure, and tail completion.
 * Notes: Keep this file focused on end-to-end command contracts inside Chisel, not kernel-level correctness.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ConvTaskGenRealFlowSpec extends AnyFlatSpec with ChiselSim with Matchers {
  private val params = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 2,
    sK = 16,
    cM = 8,
    cN = 8,
    cK = 32
  )

  private def initIO(dut: ConvTaskGen): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.ldA.ready.poke(true.B)
    dut.io.ldB.ready.poke(true.B)
    dut.io.calc.ready.poke(true.B)
    dut.io.pp.ready.poke(true.B)
    dut.io.ldAAck.poke(false.B)
    dut.io.ldARelease.poke(false.B)
    dut.io.ldBAck.poke(false.B)
    dut.io.ldBRelease.poke(false.B)
    dut.io.ppAlloc.valid.poke(true.B)
    dut.io.ppAlloc.bits.poke(false.B)
  }

  private def pokeCmd(dut: ConvTaskGen): Unit = {
    dut.io.cmdIn.bits.dataType.poke(2.U)
    dut.io.cmdIn.bits.bf16.poke(true.B)
    dut.io.cmdIn.bits.mma.poke(false.B)
    dut.io.cmdIn.bits.aBaseAddr.poke(0.U)
    dut.io.cmdIn.bits.bBaseAddr.poke("h1000".U)
    dut.io.cmdIn.bits.cBaseAddr.poke("h2000".U)
    dut.io.cmdIn.bits.scaleEnable.poke(false.B)
    dut.io.cmdIn.bits.aScaleBaseAddr.poke(0.U)
    dut.io.cmdIn.bits.bScaleBaseAddr.poke(0.U)
    dut.io.cmdIn.bits.scaleWiStride.poke(0.U)
    dut.io.cmdIn.bits.scaleHiStride.poke(0.U)
    dut.io.cmdIn.bits.scaleWkStride.poke(0.U)
    dut.io.cmdIn.bits.scaleHkStride.poke(0.U)
    dut.io.cmdIn.bits.scaleCoStride.poke(0.U)
    dut.io.cmdIn.bits.hiStride.poke(1024.U)
    dut.io.cmdIn.bits.wiStride.poke(32.U)
    dut.io.cmdIn.bits.coStride.poke(64.U)
    dut.io.cmdIn.bits.hkStride.poke(1024.U)
    dut.io.cmdIn.bits.wkStride.poke(1024.U)
    dut.io.cmdIn.bits.hoStride.poke(1024.U)
    dut.io.cmdIn.bits.woStride.poke(64.U)
    dut.io.cmdIn.bits.taskHi.poke(1.U)
    dut.io.cmdIn.bits.taskWi.poke(16.U)
    dut.io.cmdIn.bits.taskCi.poke(32.U)
    dut.io.cmdIn.bits.taskCo.poke(16.U)
    dut.io.cmdIn.bits.taskHk.poke(1.U)
    dut.io.cmdIn.bits.taskWk.poke(1.U)
    dut.io.cmdIn.bits.taskHo.poke(1.U)
    dut.io.cmdIn.bits.taskWo.poke(16.U)
    dut.io.cmdIn.bits.strideH.poke(1.U)
    dut.io.cmdIn.bits.strideW.poke(1.U)
    dut.io.cmdIn.bits.dilationH.poke(1.U)
    dut.io.cmdIn.bits.dilationW.poke(1.U)
    dut.io.cmdIn.bits.padU.poke(0.U)
    dut.io.cmdIn.bits.padL.poke(0.U)
    dut.io.cmdIn.bits.ASwizzleMBS.poke(0.U)
    dut.io.cmdIn.bits.BSwizzleMBS.poke(0.U)
    dut.io.cmdIn.bits.CSwizzleMBS.poke(0.U)
    dut.io.cmdIn.bits.persistentMode.poke(0.U)
  }

  behavior of "ConvTaskGen real full-tile flow"

  it should "keep first writeback regC order aligned with first pp tile order under real params" in {
    simulate(new ConvTaskGen(params)) { dut =>
      initIO(dut)
      pokeCmd(dut)

      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      val expectedPpBases = Seq(BigInt("2000", 16), BigInt("2020", 16), BigInt("2200", 16), BigInt("2220", 16))
      val expectedRegCs = Seq(0, 1, 2, 3)
      var ppSeen = Vector.empty[BigInt]
      var regCSeen = Vector.empty[BigInt]

      var cycles = 0
      while ((ppSeen.length < 4 || regCSeen.length < 4) && cycles < 64) {
        dut.io.ldAAck.poke(dut.io.ldA.valid.peek())
        dut.io.ldBAck.poke(dut.io.ldB.valid.peek())

        if (dut.io.pp.valid.peek().litToBoolean && ppSeen.length < 4) {
          ppSeen :+= dut.io.pp.bits.addr.peek().litValue
        }
        if (dut.io.calc.valid.peek().litToBoolean &&
            dut.io.calc.bits.writeback.peek().litToBoolean &&
            regCSeen.length < 4) {
          regCSeen :+= dut.io.calc.bits.regC.peek().litValue
        }

        dut.clock.step()
        cycles += 1
      }

      ppSeen shouldBe expectedPpBases.toVector
      regCSeen shouldBe expectedRegCs.map(BigInt(_)).toVector
    }
  }

  // Regression: the final PP command must remain stable while the downstream sink is stalled.
  it should "hold the fourth pp command under sink backpressure until it fires" in {
    simulate(new ConvTaskGen(params)) { dut =>
      initIO(dut)
      pokeCmd(dut)

      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      var ppFireCount = 0
      var stalledCycles = 0
      var sawHeldFourth = false
      var sawFourthFire = false

      for (_ <- 0 until 96) {
        dut.io.ldAAck.poke(dut.io.ldA.valid.peek())
        dut.io.ldBAck.poke(dut.io.ldB.valid.peek())

        if (ppFireCount >= 3 && !sawFourthFire && stalledCycles < 12) {
          dut.io.pp.ready.poke(false.B)
          stalledCycles += 1
        } else {
          dut.io.pp.ready.poke(true.B)
        }

        val ppValid = dut.io.pp.valid.peek().litToBoolean
        val ppFire = ppValid && dut.io.pp.ready.peek().litToBoolean
        if (ppFire) {
          ppFireCount += 1
          if (ppFireCount == 4) {
            dut.io.pp.bits.addr.expect(BigInt("2220", 16).U)
            dut.io.pp.bits.last.expect(true.B)
            sawFourthFire = true
          }
        } else if (ppFireCount >= 3 && stalledCycles > 0 && ppValid) {
          dut.io.pp.bits.addr.expect(BigInt("2220", 16).U)
          dut.io.pp.bits.last.expect(true.B)
          sawHeldFourth = true
        }

        dut.clock.step()
      }

      assert(sawHeldFourth, "fourth pp command should stay visible while sink is stalled")
      assert(sawFourthFire, "fourth pp command should eventually fire after sink resumes")
    }
  }

  it should "stop issuing pp and writeback calc after the first real full tile completes" in {
    simulate(new ConvTaskGen(params)) { dut =>
      initIO(dut)
      pokeCmd(dut)

      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      var ppFireCount = 0
      var wbFireCount = 0
      var sawLastPp = false

      for (_ <- 0 until 128) {
        dut.io.ldAAck.poke(dut.io.ldA.valid.peek())
        dut.io.ldBAck.poke(dut.io.ldB.valid.peek())

        if (dut.io.pp.valid.peek().litToBoolean && dut.io.pp.ready.peek().litToBoolean) {
          ppFireCount += 1
          if (ppFireCount == 4) {
            dut.io.pp.bits.addr.expect(BigInt("2220", 16).U)
            dut.io.pp.bits.last.expect(true.B)
            sawLastPp = true
          } else {
            dut.io.pp.bits.last.expect(false.B)
          }
        }

        if (dut.io.calc.valid.peek().litToBoolean &&
            dut.io.calc.ready.peek().litToBoolean &&
            dut.io.calc.bits.writeback.peek().litToBoolean) {
          wbFireCount += 1
        }

        dut.clock.step()
      }

      ppFireCount shouldBe 4
      wbFireCount shouldBe 4
      sawLastPp shouldBe true
    }
  }

  // Regression: real 3x3 tail shapes must complete without extra PP/writeback traffic.
  it should "complete a real 3x3 tail shape without extra pp or writeback traffic" in {
    simulate(new ConvTaskGen(params)) { dut =>
      initIO(dut)

      dut.io.cmdIn.bits.bf16.poke(true.B)
      dut.io.cmdIn.bits.dataType.poke(2.U)
      dut.io.cmdIn.bits.mma.poke(false.B)
      dut.io.cmdIn.bits.aBaseAddr.poke(0.U)
      dut.io.cmdIn.bits.bBaseAddr.poke("h1000".U)
      dut.io.cmdIn.bits.cBaseAddr.poke("h2000".U)
      dut.io.cmdIn.bits.scaleEnable.poke(false.B)
      dut.io.cmdIn.bits.aScaleBaseAddr.poke(0.U)
      dut.io.cmdIn.bits.bScaleBaseAddr.poke(0.U)
      dut.io.cmdIn.bits.scaleWiStride.poke(0.U)
      dut.io.cmdIn.bits.scaleHiStride.poke(0.U)
      dut.io.cmdIn.bits.scaleWkStride.poke(0.U)
      dut.io.cmdIn.bits.scaleHkStride.poke(0.U)
      dut.io.cmdIn.bits.scaleCoStride.poke(0.U)
      dut.io.cmdIn.bits.hiStride.poke(256.U)
      dut.io.cmdIn.bits.wiStride.poke(32.U)
      dut.io.cmdIn.bits.coStride.poke(288.U)
      dut.io.cmdIn.bits.hkStride.poke(96.U)
      dut.io.cmdIn.bits.wkStride.poke(96.U)
      dut.io.cmdIn.bits.hoStride.poke(1152.U)
      dut.io.cmdIn.bits.woStride.poke(96.U)
      dut.io.cmdIn.bits.taskHi.poke(4.U)
      dut.io.cmdIn.bits.taskWi.poke(4.U)
      dut.io.cmdIn.bits.taskCi.poke(96.U)
      dut.io.cmdIn.bits.taskCo.poke(24.U)
      dut.io.cmdIn.bits.taskHk.poke(3.U)
      dut.io.cmdIn.bits.taskWk.poke(3.U)
      dut.io.cmdIn.bits.taskHo.poke(2.U)
      dut.io.cmdIn.bits.taskWo.poke(12.U)
      dut.io.cmdIn.bits.strideH.poke(1.U)
      dut.io.cmdIn.bits.strideW.poke(1.U)
      dut.io.cmdIn.bits.dilationH.poke(1.U)
      dut.io.cmdIn.bits.dilationW.poke(1.U)
      dut.io.cmdIn.bits.padU.poke(0.U)
      dut.io.cmdIn.bits.padL.poke(0.U)
      dut.io.cmdIn.bits.ASwizzleMBS.poke(0.U)
      dut.io.cmdIn.bits.BSwizzleMBS.poke(0.U)
      dut.io.cmdIn.bits.CSwizzleMBS.poke(0.U)
      dut.io.cmdIn.bits.persistentMode.poke(0.U)

      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      var ldAFireCount = 0
      var ldBFireCount = 0
      var calcFireCount = 0
      var wbFireCount = 0
      var ppFireCount = 0
      var ppClearCount = 0
      var ppLastCount = 0
      var lastPpAddr = BigInt(0)

      for (_ <- 0 until 1024) {
        val ldAValid = dut.io.ldA.valid.peek().litToBoolean
        val ldBValid = dut.io.ldB.valid.peek().litToBoolean
        val calcValid = dut.io.calc.valid.peek().litToBoolean
        val calcFire = calcValid && dut.io.calc.ready.peek().litToBoolean

        dut.io.ldAAck.poke(ldAValid.B)
        dut.io.ldBAck.poke(ldBValid.B)
        dut.io.ldARelease.poke((calcFire && dut.io.calc.bits.releaseA.peek().litToBoolean).B)
        dut.io.ldBRelease.poke((calcFire && dut.io.calc.bits.releaseB.peek().litToBoolean).B)

        if (ldAValid && dut.io.ldA.ready.peek().litToBoolean) {
          ldAFireCount += 1
        }
        if (ldBValid && dut.io.ldB.ready.peek().litToBoolean) {
          ldBFireCount += 1
        }
        if (calcFire) {
          calcFireCount += 1
          if (dut.io.calc.bits.writeback.peek().litToBoolean) {
            wbFireCount += 1
          }
        }
        if (dut.io.pp.valid.peek().litToBoolean && dut.io.pp.ready.peek().litToBoolean) {
          ppFireCount += 1
          if (dut.io.pp.bits.clear.peek().litToBoolean) {
            ppClearCount += 1
          }
          if (dut.io.pp.bits.last.peek().litToBoolean) {
            ppLastCount += 1
            lastPpAddr = dut.io.pp.bits.addr.peek().litValue
          }
        }

        dut.clock.step()
      }

      ldAFireCount shouldBe 108
      ldBFireCount shouldBe 162
      calcFireCount shouldBe 324
      wbFireCount shouldBe 108
      ppFireCount shouldBe 108
      ppClearCount shouldBe 12
      ppLastCount shouldBe 1
      lastPpAddr shouldBe BigInt("27c0", 16)
      dut.io.ldA.valid.expect(false.B)
      dut.io.ldB.valid.expect(false.B)
      dut.io.calc.valid.expect(false.B)
      dut.io.pp.valid.expect(false.B)
    }
  }
}
