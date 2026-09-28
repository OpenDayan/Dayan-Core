/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: conv calc/writeback scheduling, register reuse, release, clear, and wide-K reduction rules.
 * Notes: This is the executable contract for consumer-side task ordering.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatConsumerTaskGenSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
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
  private val realParams = MatTaskParams(
    addrWidth = 20,
    tcsr = MatTcsrParams(),
    sM = 2,
    sN = 2,
    sK = 16,
    cM = 8,
    cN = 8,
    cK = 32
  )

  private def pokeCmd(dut: MatConsumerTaskGen): Unit = {
    dut.io.cmdIn.bits.dataType.poke(0.U)
    dut.io.cmdIn.bits.bf16.poke(false.B)
    dut.io.cmdIn.bits.taskCi.poke(3.U)
    dut.io.cmdIn.bits.taskCo.poke(7.U)
    dut.io.cmdIn.bits.taskHk.poke(0.U)
    dut.io.cmdIn.bits.taskWk.poke(0.U)
    dut.io.cmdIn.bits.taskHo.poke(0.U)
    dut.io.cmdIn.bits.taskWo.poke(3.U)
  }

  private def issueCmd(dut: MatConsumerTaskGen): Unit = {
    dut.io.cmdOut.ready.poke(true.B)
    dut.io.aAck.valid.poke(true.B)
    dut.io.bAck.valid.poke(true.B)
    dut.io.ppAlloc.valid.poke(true.B)
    dut.io.cmdIn.valid.poke(true.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  behavior of "MatConsumerTaskGen"

  it should "fetch on first use, reuse scoreboards, and assert release/writeback on conv boundaries" in {
    simulate(new MatConsumerTaskGen(params)) { dut =>
      pokeCmd(dut)
      issueCmd(dut)

      var nextA = 0
      var nextB = 0

      def driveSources(): Unit = {
        dut.io.aAck.bits.regId.poke(nextA.U)
        dut.io.bAck.bits.regId.poke(nextB.U)
      }

      def expectCalc(
        regA: BigInt,
        regB: BigInt,
        regC: BigInt,
        releaseA: Boolean,
        releaseB: Boolean,
        clear: Boolean,
        writeback: Boolean
      ): Unit = {
        driveSources()
        dut.io.cmdOut.valid.expect(true.B)
        dut.io.cmdOut.bits.regA.expect(regA.U)
        dut.io.cmdOut.bits.regB.expect(regB.U)
        dut.io.cmdOut.bits.regC.expect(regC.U)
        dut.io.cmdOut.bits.cSlotMask.expect("b1111".U)
        dut.io.cmdOut.bits.releaseA.expect((if (releaseA) 1 else 0).B)
        dut.io.cmdOut.bits.releaseB.expect((if (releaseB) 1 else 0).B)
        dut.io.cmdOut.bits.clear.expect((if (clear) 1 else 0).B)
        dut.io.cmdOut.bits.writeback.expect((if (writeback) 1 else 0).B)

        val aReady = dut.io.aAck.ready.peek().litToBoolean
        val bReady = dut.io.bAck.ready.peek().litToBoolean
        dut.clock.step()
        if (aReady) {
          nextA = (nextA + 1) % params.countATile
        }
        if (bReady) {
          nextB = (nextB + 1) % params.countBTile
        }
      }

      expectCalc(regA = 0, regB = 0, regC = 0, releaseA = false, releaseB = false, clear = true, writeback = false)
      expectCalc(regA = 0, regB = 1, regC = 1, releaseA = false, releaseB = false, clear = true, writeback = false)
      expectCalc(regA = 1, regB = 0, regC = 2, releaseA = false, releaseB = true, clear = true, writeback = false)
      expectCalc(regA = 1, regB = 1, regC = 3, releaseA = false, releaseB = true, clear = true, writeback = false)
      expectCalc(regA = 2, regB = 2, regC = 0, releaseA = false, releaseB = false, clear = false, writeback = true)
      expectCalc(regA = 2, regB = 3, regC = 1, releaseA = false, releaseB = false, clear = false, writeback = true)
      expectCalc(regA = 3, regB = 2, regC = 2, releaseA = false, releaseB = true, clear = false, writeback = true)
      expectCalc(regA = 3, regB = 3, regC = 3, releaseA = false, releaseB = true, clear = false, writeback = true)

      expectCalc(regA = 0, regB = 0, regC = 0, releaseA = false, releaseB = false, clear = true, writeback = false)
      expectCalc(regA = 0, regB = 1, regC = 1, releaseA = true, releaseB = false, clear = true, writeback = false)
    }
  }

  it should "emit the expected first resident-tile schedule under real conv params" in {
    simulate(new MatConsumerTaskGen(realParams)) { dut =>
      dut.io.cmdIn.bits.dataType.poke(2.U)
      dut.io.cmdIn.bits.bf16.poke(true.B)
      dut.io.cmdIn.bits.taskCi.poke(15.U)
      dut.io.cmdIn.bits.taskCo.poke(15.U)
      dut.io.cmdIn.bits.taskHk.poke(0.U)
      dut.io.cmdIn.bits.taskWk.poke(0.U)
      dut.io.cmdIn.bits.taskHo.poke(0.U)
      dut.io.cmdIn.bits.taskWo.poke(15.U)

      dut.io.cmdOut.ready.poke(true.B)
      dut.io.aAck.valid.poke(true.B)
      dut.io.bAck.valid.poke(true.B)
      dut.io.ppAlloc.valid.poke(true.B)
      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      var nextA = 0
      var nextB = 0

      def driveSources(): Unit = {
        dut.io.aAck.bits.regId.poke(nextA.U)
        dut.io.bAck.bits.regId.poke(nextB.U)
      }

      def expectCalc(
        regA: BigInt,
        regB: BigInt,
        regC: BigInt,
        releaseA: Boolean,
        releaseB: Boolean
      ): Unit = {
        driveSources()
        dut.io.cmdOut.valid.expect(true.B)
        dut.io.cmdOut.bits.regA.expect(regA.U)
        dut.io.cmdOut.bits.regB.expect(regB.U)
        dut.io.cmdOut.bits.regC.expect(regC.U)
        dut.io.cmdOut.bits.cSlotMask.expect("b1111".U)
        dut.io.cmdOut.bits.releaseA.expect((if (releaseA) 1 else 0).B)
        dut.io.cmdOut.bits.releaseB.expect((if (releaseB) 1 else 0).B)
        dut.io.cmdOut.bits.clear.expect(true.B)
        dut.io.cmdOut.bits.writeback.expect(true.B)

        val aReady = dut.io.aAck.ready.peek().litToBoolean
        val bReady = dut.io.bAck.ready.peek().litToBoolean
        dut.clock.step()
        if (aReady) {
          nextA = (nextA + 1) % realParams.countATile
        }
        if (bReady) {
          nextB = (nextB + 1) % realParams.countBTile
        }
      }

      expectCalc(regA = 0, regB = 0, regC = 0, releaseA = false, releaseB = false)
      expectCalc(regA = 0, regB = 1, regC = 1, releaseA = true, releaseB = false)
      expectCalc(regA = 1, regB = 0, regC = 2, releaseA = false, releaseB = true)
      expectCalc(regA = 1, regB = 1, regC = 3, releaseA = true, releaseB = true)
    }
  }

  Seq(NeoMatDataType.fp4 -> "FP4", NeoMatDataType.sint4 -> "SINT4").foreach {
    case (dataType, name) =>
      it should s"advance $name reduction by 128 logical K elements per calc" in {
        simulate(new MatConsumerTaskGen(realParams)) { dut =>
          dut.io.cmdIn.bits.dataType.poke(dataType)
          dut.io.cmdIn.bits.bf16.poke(false.B)
          dut.io.cmdIn.bits.taskCi.poke(127.U)
          dut.io.cmdIn.bits.taskCo.poke(7.U)
          dut.io.cmdIn.bits.taskHk.poke(0.U)
          dut.io.cmdIn.bits.taskWk.poke(0.U)
          dut.io.cmdIn.bits.taskHo.poke(0.U)
          dut.io.cmdIn.bits.taskWo.poke(7.U)

          dut.io.cmdOut.ready.poke(true.B)
          dut.io.aAck.valid.poke(true.B)
          dut.io.bAck.valid.poke(true.B)
          dut.io.ppAlloc.valid.poke(true.B)
          dut.io.cmdIn.valid.poke(true.B)
          while (!dut.io.cmdIn.ready.peek().litToBoolean) {
            dut.clock.step()
          }
          dut.clock.step()
          dut.io.cmdIn.valid.poke(false.B)

          var nextA = 0
          var nextB = 0

          def expectCalc(regA: Int, regB: Int, clear: Boolean, writeback: Boolean): Unit = {
            dut.io.aAck.bits.regId.poke(nextA.U)
            dut.io.bAck.bits.regId.poke(nextB.U)
            dut.io.cmdOut.valid.expect(true.B)
            dut.io.cmdOut.bits.regA.expect(regA.U)
            dut.io.cmdOut.bits.regB.expect(regB.U)
            dut.io.cmdOut.bits.regC.expect(0.U)
            dut.io.cmdOut.bits.cSlotMask.expect("b0001".U)
            dut.io.cmdOut.bits.releaseA.expect(true.B)
            dut.io.cmdOut.bits.releaseB.expect(true.B)
            dut.io.cmdOut.bits.clear.expect((if (clear) 1 else 0).B)
            dut.io.cmdOut.bits.writeback.expect((if (writeback) 1 else 0).B)

            val aReady = dut.io.aAck.ready.peek().litToBoolean
            val bReady = dut.io.bAck.ready.peek().litToBoolean
            dut.clock.step()
            if (aReady) {
              nextA = (nextA + 1) % realParams.countATile
            }
            if (bReady) {
              nextB = (nextB + 1) % realParams.countBTile
            }
          }

          expectCalc(regA = 0, regB = 0, clear = true, writeback = true)
          dut.io.cmdOut.valid.expect(false.B)
        }
      }
    }

  it should "encode all Conv tail shapes as a stable four-slot cohort mask" in {
    val shapes = Seq(
      (8, 8, BigInt("0001", 2), Seq(0)),
      (8, 16, BigInt("0011", 2), Seq(0, 1)),
      (16, 8, BigInt("0101", 2), Seq(0, 2)),
      (16, 16, BigInt("1111", 2), Seq(0, 1, 2, 3))
    )

    shapes.foreach { case (taskWo, taskCo, mask, expectedSlots) =>
      simulate(new MatConsumerTaskGen(realParams)) { dut =>
        dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.bf16)
        dut.io.cmdIn.bits.bf16.poke(true.B)
        dut.io.cmdIn.bits.taskCi.poke(15.U)
        dut.io.cmdIn.bits.taskCo.poke((taskCo - 1).U)
        dut.io.cmdIn.bits.taskHk.poke(0.U)
        dut.io.cmdIn.bits.taskWk.poke(0.U)
        dut.io.cmdIn.bits.taskHo.poke(0.U)
        dut.io.cmdIn.bits.taskWo.poke((taskWo - 1).U)
        dut.io.cmdOut.ready.poke(true.B)
        dut.io.aAck.valid.poke(true.B)
        dut.io.bAck.valid.poke(true.B)
        dut.io.ppAlloc.valid.poke(true.B)
        dut.io.aAck.bits.regId.poke(0.U)
        dut.io.bAck.bits.regId.poke(0.U)
        dut.io.cmdIn.valid.poke(true.B)
        while (!dut.io.cmdIn.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cmdIn.valid.poke(false.B)

        expectedSlots.foreach { slot =>
          dut.io.cmdOut.valid.expect(true.B)
          dut.io.cmdOut.bits.regC.expect(slot.U)
          dut.io.cmdOut.bits.cSlotMask.expect(mask.U)
          dut.clock.step()
        }
        dut.io.cmdOut.valid.expect(false.B)
      }
    }
  }
}
