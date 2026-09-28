/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: MatTaskGen fanout, stage-queue backpressure, padding propagation, and first real BF16 tile command.
 * Notes: Backpressure cases may be folded once shared flow scenarios cover the same handshakes.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatTaskGenSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatTaskParams(
    addrWidth = 20,
    tcsr = MatTcsrParams(),
    sM = 2,
    sN = 2,
    sK = 2,
    cM = 2,
    cN = 2,
    cK = 2
  )

  private def initIO(dut: MatTaskGen): Unit = {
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

  private def pokeCmd(dut: MatTaskGen, padL: Int = 0, dataType: Int = 0): Unit = {
    dut.io.cmdIn.bits.dataType.poke(dataType.U)
    dut.io.cmdIn.bits.bf16.poke(false.B)
    dut.io.cmdIn.bits.mma.poke(false.B)
    dut.io.cmdIn.bits.aBaseAddr.poke(16.U)
    dut.io.cmdIn.bits.bBaseAddr.poke(32.U)
    dut.io.cmdIn.bits.cBaseAddr.poke(100.U)
    dut.io.cmdIn.bits.aScaleBaseAddr.poke(0.U)
    dut.io.cmdIn.bits.bScaleBaseAddr.poke(0.U)
    dut.io.cmdIn.bits.aScaleBlockStride.poke(0.U)
    dut.io.cmdIn.bits.bScaleBlockStride.poke(0.U)
    dut.io.cmdIn.bits.hiStride.poke(100.U)
    dut.io.cmdIn.bits.wiStride.poke(10.U)
    dut.io.cmdIn.bits.coStride.poke(100.U)
    dut.io.cmdIn.bits.hkStride.poke(1000.U)
    dut.io.cmdIn.bits.wkStride.poke(10000.U)
    dut.io.cmdIn.bits.hoStride.poke(1000.U)
    dut.io.cmdIn.bits.woStride.poke(20.U)
    dut.io.cmdIn.bits.taskHi.poke(3.U)
    dut.io.cmdIn.bits.taskWi.poke(3.U)
    dut.io.cmdIn.bits.taskCi.poke(3.U)
    dut.io.cmdIn.bits.taskCo.poke(3.U)
    dut.io.cmdIn.bits.taskHk.poke(0.U)
    dut.io.cmdIn.bits.taskWk.poke(0.U)
    dut.io.cmdIn.bits.taskHo.poke(0.U)
    dut.io.cmdIn.bits.taskWo.poke(3.U)
    dut.io.cmdIn.bits.strideH.poke(1.U)
    dut.io.cmdIn.bits.strideW.poke(1.U)
    dut.io.cmdIn.bits.dilationH.poke(1.U)
    dut.io.cmdIn.bits.dilationW.poke(1.U)
    dut.io.cmdIn.bits.strideDilationH.poke(100.U)
    dut.io.cmdIn.bits.strideDilationW.poke(10.U)
    dut.io.cmdIn.bits.padU.poke(0.U)
    dut.io.cmdIn.bits.padL.poke(padL.U)
    dut.io.cmdIn.bits.ASwizzleMBS.poke(3.U)
    dut.io.cmdIn.bits.BSwizzleMBS.poke(5.U)
    dut.io.cmdIn.bits.CSwizzleMBS.poke(7.U)
    dut.io.cmdIn.bits.persistentMode.poke(0.U)
  }

  private def issueCmd(dut: MatTaskGen): Unit = {
    dut.io.cmdIn.valid.poke(true.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  private def stepUntil(cond: => Boolean, dut: MatTaskGen, limit: Int = 64): Unit = {
    var cycles = 0
    while (!cond && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(cond, s"condition was not met within $limit cycles")
  }

  behavior of "MatTaskGen"

  it should "fan out one conv task into A/B/calc/pp activity" in {
    simulate(new MatTaskGen(params)) { dut =>
      initIO(dut)
      // Hold the externally visible queues so the checks below observe the
      // first command from each producer rather than a later command that has
      // already advanced through an always-ready interface.
      dut.io.ldA.ready.poke(false.B)
      dut.io.ldB.ready.poke(false.B)
      dut.io.calc.ready.poke(false.B)
      dut.io.pp.ready.poke(false.B)
      pokeCmd(dut, dataType = 4)
      issueCmd(dut)

      stepUntil(dut.io.ldA.valid.peek().litToBoolean, dut)
      dut.io.ldA.valid.expect(true.B)
      dut.io.ldA.bits.addr.expect(16.U)
      dut.io.ldA.bits.stride.expect(10.U)
      dut.io.ldA.bits.swizzle.expect(3.U)
      dut.io.ldA.bits.zeroPad.hiValid.expect(true.B)
      dut.io.ldA.bits.zeroPad.wiValidMask.expect("b11".U)
      dut.io.ldA.bits.scale.ownerAddr.expect(0.U)
      dut.io.ldA.bits.scale.ownerId.expect(0.U)

      stepUntil(dut.io.ldB.valid.peek().litToBoolean, dut)
      dut.io.ldB.valid.expect(true.B)
      dut.io.ldB.bits.addr.expect(32.U)
      dut.io.ldB.bits.stride.expect(100.U)
      dut.io.ldB.bits.swizzle.expect(5.U)
      dut.io.ldB.bits.zeroPad.hiValid.expect(true.B)
      dut.io.ldB.bits.zeroPad.wiValidMask.expect("b11".U)
      dut.io.ldB.bits.scale.ownerAddr.expect(0.U)
      dut.io.ldB.bits.scale.ownerId.expect(0.U)

      stepUntil(dut.io.pp.valid.peek().litToBoolean, dut)
      dut.io.pp.valid.expect(true.B)
      dut.io.pp.bits.addr.expect(100.U)
      dut.io.pp.bits.stride.expect(20.U)
      dut.io.pp.bits.swizzle.expect(7.U)
      dut.io.pp.bits.clear.expect(true.B)

      dut.io.ldAAck.poke(true.B)
      dut.io.ldBAck.poke(true.B)
      dut.clock.step()
      dut.io.ldAAck.poke(false.B)
      dut.io.ldBAck.poke(false.B)

      stepUntil(dut.io.calc.valid.peek().litToBoolean, dut)
      dut.io.calc.valid.expect(true.B)
      dut.io.calc.bits.regA.expect(0.U)
      dut.io.calc.bits.regB.expect(0.U)
      dut.io.calc.bits.regC.expect(0.U)
      dut.io.calc.bits.dataType.expect(4.U)
      dut.io.calc.bits.clear.expect(true.B)
    }
  }

  it should "propagate A-side zero padding from the top-level conv task" in {
    simulate(new MatTaskGen(params)) { dut =>
      initIO(dut)
      // A performs a short multiplier-free setup phase; retain B while A is
      // preparing so both first commands remain observable.
      dut.io.ldB.ready.poke(false.B)
      pokeCmd(dut, padL = 1)
      issueCmd(dut)

      stepUntil(dut.io.ldA.valid.peek().litToBoolean, dut)
      dut.io.ldA.valid.expect(true.B)
      dut.io.ldA.bits.zeroPad.hiValid.expect(true.B)
      dut.io.ldA.bits.zeroPad.wiValidMask.expect("b10".U)

      stepUntil(dut.io.ldB.valid.peek().litToBoolean, dut)
      dut.io.ldB.valid.expect(true.B)
      dut.io.ldB.bits.zeroPad.wiValidMask.expect("b11".U)
    }
  }

  it should "buffer eight more tasks once the per-stage command queues are filled" in {
    simulate(new MatTaskGen(params)) { dut =>
      initIO(dut)
      dut.io.ldA.ready.poke(false.B)
      dut.io.ldB.ready.poke(false.B)
      dut.io.calc.ready.poke(false.B)
      dut.io.pp.ready.poke(false.B)

      pokeCmd(dut)
      issueCmd(dut)

      pokeCmd(dut)
      issueCmd(dut)

      pokeCmd(dut)
      issueCmd(dut)

      dut.clock.step(8)
      for (_ <- 0 until 8) {
        dut.io.cmdIn.ready.expect(true.B)
        issueCmd(dut)
      }

      pokeCmd(dut)
      dut.io.cmdIn.valid.poke(true.B)
      for (_ <- 0 until 4) {
        dut.io.cmdIn.ready.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "emit aligned first ldA/ldB/pp commands for the real BF16 1x1 full-tile case" in {
    val realParams = MatTaskParams(
      addrWidth = 20,
      tcsr = MatTcsrParams(),
      sM = 2,
      sN = 2,
      sK = 16,
      cM = 8,
      cN = 8,
      cK = 32
    )

    simulate(new MatTaskGen(realParams)) { dut =>
      dut.io.cmdIn.valid.poke(false.B)
      // Retain the first generated commands until they have all been checked.
      dut.io.ldA.ready.poke(false.B)
      dut.io.ldB.ready.poke(false.B)
      dut.io.calc.ready.poke(true.B)
      dut.io.pp.ready.poke(false.B)
      dut.io.ldAAck.poke(false.B)
      dut.io.ldARelease.poke(false.B)
      dut.io.ldBAck.poke(false.B)
      dut.io.ldBRelease.poke(false.B)
      dut.io.ppAlloc.valid.poke(true.B)
      dut.io.ppAlloc.bits.poke(false.B)

      dut.io.cmdIn.bits.bf16.poke(true.B)
      dut.io.cmdIn.bits.dataType.poke(2.U)
      dut.io.cmdIn.bits.mma.poke(false.B)
      dut.io.cmdIn.bits.aBaseAddr.poke(0.U)
      dut.io.cmdIn.bits.bBaseAddr.poke("h1000".U)
      dut.io.cmdIn.bits.cBaseAddr.poke("h2000".U)
      dut.io.cmdIn.bits.aScaleBaseAddr.poke(0.U)
      dut.io.cmdIn.bits.bScaleBaseAddr.poke(0.U)
      dut.io.cmdIn.bits.aScaleBlockStride.poke(0.U)
      dut.io.cmdIn.bits.bScaleBlockStride.poke(0.U)
      dut.io.cmdIn.bits.hiStride.poke(512.U)
      dut.io.cmdIn.bits.wiStride.poke(32.U)
      dut.io.cmdIn.bits.coStride.poke(32.U)
      dut.io.cmdIn.bits.hkStride.poke(32.U)
      dut.io.cmdIn.bits.wkStride.poke(32.U)
      dut.io.cmdIn.bits.hoStride.poke(1024.U)
      dut.io.cmdIn.bits.woStride.poke(64.U)
      dut.io.cmdIn.bits.taskHi.poke(0.U)
      dut.io.cmdIn.bits.taskWi.poke(15.U)
      dut.io.cmdIn.bits.taskCi.poke(15.U)
      dut.io.cmdIn.bits.taskCo.poke(15.U)
      dut.io.cmdIn.bits.taskHk.poke(0.U)
      dut.io.cmdIn.bits.taskWk.poke(0.U)
      dut.io.cmdIn.bits.taskHo.poke(0.U)
      dut.io.cmdIn.bits.taskWo.poke(15.U)
      dut.io.cmdIn.bits.strideH.poke(1.U)
      dut.io.cmdIn.bits.strideW.poke(1.U)
      dut.io.cmdIn.bits.dilationH.poke(1.U)
      dut.io.cmdIn.bits.dilationW.poke(1.U)
      dut.io.cmdIn.bits.strideDilationH.poke(512.U)
      dut.io.cmdIn.bits.strideDilationW.poke(32.U)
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

      stepUntil(dut.io.ldA.valid.peek().litToBoolean, dut, limit = 32)
      dut.io.ldA.bits.addr.expect(0.U)
      dut.io.ldA.bits.stride.expect(32.U)

      stepUntil(dut.io.ldB.valid.peek().litToBoolean, dut, limit = 32)
      dut.io.ldB.bits.addr.expect("h1000".U)
      dut.io.ldB.bits.stride.expect(32.U)

      stepUntil(dut.io.pp.valid.peek().litToBoolean, dut, limit = 32)
      dut.io.pp.bits.addr.expect("h2000".U)
      dut.io.pp.bits.stride.expect(64.U)
      dut.io.pp.bits.clear.expect(true.B)
    }
  }
}
