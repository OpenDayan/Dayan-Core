/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: conv output address generation, clear/last semantics, tails, and wide-K postprocess grouping.
 * Notes: Keep expected addresses tied to documented shapes rather than incidental implementation counters.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatPostProcessTaskGenSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatTaskParams(
    addrWidth = 32,
    tcsr = MatTcsrParams(mnkWidth = 8),
    sM = 2,
    sN = 2,
    sK = 2,
    cM = 2,
    cN = 2,
    cK = 2
  )

  private def pokeCmd(
    dut: MatPostProcessTaskGen,
    addr: BigInt,
    hoStride: BigInt,
    woStride: BigInt,
    taskCi: BigInt,
    taskCo: BigInt,
    taskHk: BigInt,
    taskWk: BigInt,
    taskHo: BigInt,
    taskWo: BigInt,
    accumulate: Boolean,
    dataType: BigInt = 0
  ): Unit = {
    dut.io.cmdIn.bits.dataType.poke(dataType.U)
    dut.io.cmdIn.bits.addr.poke(addr.U)
    dut.io.cmdIn.bits.hoStride.poke(hoStride.U)
    dut.io.cmdIn.bits.woStride.poke(woStride.U)
    dut.io.cmdIn.bits.swizzle.poke(7.U)
    dut.io.cmdIn.bits.taskCi.poke((taskCi - 1).U)
    dut.io.cmdIn.bits.taskCo.poke((taskCo - 1).U)
    dut.io.cmdIn.bits.taskHk.poke((taskHk - 1).U)
    dut.io.cmdIn.bits.taskWk.poke((taskWk - 1).U)
    dut.io.cmdIn.bits.taskHo.poke((taskHo - 1).U)
    dut.io.cmdIn.bits.taskWo.poke((taskWo - 1).U)
    dut.io.cmdIn.bits.accumulate.poke((if (accumulate) 1 else 0).B)
  }

  private def issueCmd(dut: MatPostProcessTaskGen): Unit = {
    dut.io.cmdOut.ready.poke(true.B)
    dut.io.cmdIn.valid.poke(true.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  behavior of "MatPostProcessTaskGen"

  it should "map output tiles onto Ho/Wo/Co addresses" in {
    simulate(new MatPostProcessTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 100,
        hoStride = 1000,
        woStride = 20,
        taskCi = 4,
        taskCo = 4,
        taskHk = 1,
        taskWk = 1,
        taskHo = 1,
        taskWo = 4,
        accumulate = false
      )
      issueCmd(dut)

      dut.io.cmdOut.valid.expect(true.B)
      dut.io.cmdOut.bits.addr.expect(100.U)
      dut.io.cmdOut.bits.stride.expect(20.U)
      dut.io.cmdOut.bits.swizzle.expect(7.U)
      dut.io.cmdOut.bits.clear.expect(true.B)
      dut.io.cmdOut.bits.last.expect(false.B)
      dut.io.cmdOut.bits.slotInCohort.expect(0.U)
      dut.io.cmdOut.bits.cohortLast.expect(false.B)
      dut.io.cmdOut.bits.activeMask.expect("b1111".U)

      dut.clock.step()
      dut.io.cmdOut.bits.addr.expect(108.U)
      dut.io.cmdOut.bits.clear.expect(true.B)
      dut.io.cmdOut.bits.last.expect(false.B)
      dut.io.cmdOut.bits.slotInCohort.expect(1.U)
      dut.io.cmdOut.bits.cohortLast.expect(false.B)

      dut.clock.step()
      dut.io.cmdOut.bits.addr.expect(140.U)
      dut.io.cmdOut.bits.clear.expect(true.B)
      dut.io.cmdOut.bits.last.expect(false.B)
      dut.io.cmdOut.bits.slotInCohort.expect(2.U)
      dut.io.cmdOut.bits.cohortLast.expect(false.B)

      dut.clock.step()
      dut.io.cmdOut.bits.addr.expect(148.U)
      dut.io.cmdOut.bits.clear.expect(true.B)
      dut.io.cmdOut.bits.last.expect(true.B)
      dut.io.cmdOut.bits.slotInCohort.expect(3.U)
      dut.io.cmdOut.bits.cohortLast.expect(true.B)
    }
  }

  it should "only clear on the first reduction pass for each output tile" in {
    simulate(new MatPostProcessTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 256,
        hoStride = 512,
        woStride = 32,
        taskCi = 8,
        taskCo = 4,
        taskHk = 1,
        taskWk = 1,
        taskHo = 1,
        taskWo = 4,
        accumulate = false
      )
      issueCmd(dut)

      dut.io.cmdOut.valid.expect(true.B)
      dut.io.cmdOut.bits.addr.expect(256.U)
      dut.io.cmdOut.bits.clear.expect(true.B)
      dut.io.cmdOut.bits.last.expect(false.B)

      dut.clock.step()
      dut.io.cmdOut.bits.addr.expect(264.U)
      dut.io.cmdOut.bits.clear.expect(true.B)
      dut.io.cmdOut.bits.last.expect(false.B)

      dut.clock.step()
      dut.io.cmdOut.bits.addr.expect(320.U)
      dut.io.cmdOut.bits.clear.expect(true.B)
      dut.io.cmdOut.bits.last.expect(false.B)

      dut.clock.step()
      dut.io.cmdOut.bits.addr.expect(328.U)
      dut.io.cmdOut.bits.clear.expect(true.B)
      dut.io.cmdOut.bits.last.expect(false.B)

      dut.clock.step()
      dut.io.cmdOut.bits.addr.expect(256.U)
      dut.io.cmdOut.bits.clear.expect(false.B)
      dut.io.cmdOut.bits.last.expect(false.B)
    }
  }

  it should "clear again on the first reduction pass of each output row" in {
    simulate(new MatPostProcessTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 256,
        hoStride = 512,
        woStride = 32,
        taskCi = 8,
        taskCo = 4,
        taskHk = 1,
        taskWk = 1,
        taskHo = 2,
        taskWo = 4,
        accumulate = false
      )
      issueCmd(dut)

      dut.io.cmdOut.valid.expect(true.B)
      dut.io.cmdOut.bits.addr.expect(256.U)
      dut.io.cmdOut.bits.clear.expect(true.B)

      dut.clock.step()
      dut.clock.step()
      dut.clock.step()
      dut.clock.step()

      dut.io.cmdOut.bits.addr.expect(256.U)
      dut.io.cmdOut.bits.clear.expect(false.B)

      dut.clock.step()
      dut.clock.step()
      dut.clock.step()
      dut.clock.step()

      dut.io.cmdOut.bits.addr.expect(768.U)
      dut.io.cmdOut.bits.clear.expect(true.B)
    }
  }

  it should "stop after the active Wo and Co tail inside one resident tile" in {
    simulate(new MatPostProcessTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 512,
        hoStride = 256,
        woStride = 16,
        taskCi = 2,
        taskCo = 2,
        taskHk = 1,
        taskWk = 1,
        taskHo = 1,
        taskWo = 2,
        accumulate = false
      )
      issueCmd(dut)

      dut.io.cmdOut.valid.expect(true.B)
      dut.io.cmdOut.bits.addr.expect(512.U)
      dut.io.cmdOut.bits.last.expect(true.B)
      dut.io.cmdOut.bits.slotInCohort.expect(0.U)
      dut.io.cmdOut.bits.cohortLast.expect(true.B)
      dut.io.cmdOut.bits.activeMask.expect("b0001".U)
    }
  }

  it should "emit 32B-aligned full-tile addresses for the real BF16 1x1 conv case" in {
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

    simulate(new MatPostProcessTaskGen(realParams)) { dut =>
      dut.io.cmdOut.ready.poke(true.B)
      dut.io.cmdIn.valid.poke(true.B)
      dut.io.cmdIn.bits.addr.poke("h2000".U)
      dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.bf16)
      dut.io.cmdIn.bits.hoStride.poke(1024.U)
      dut.io.cmdIn.bits.woStride.poke(64.U)
      dut.io.cmdIn.bits.swizzle.poke(0.U)
      dut.io.cmdIn.bits.taskCi.poke(15.U)
      dut.io.cmdIn.bits.taskCo.poke(15.U)
      dut.io.cmdIn.bits.taskHk.poke(0.U)
      dut.io.cmdIn.bits.taskWk.poke(0.U)
      dut.io.cmdIn.bits.taskHo.poke(0.U)
      dut.io.cmdIn.bits.taskWo.poke(15.U)
      dut.io.cmdIn.bits.accumulate.poke(false.B)

      while (!dut.io.cmdIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      dut.io.cmdOut.valid.expect(true.B)
      dut.io.cmdOut.bits.addr.expect("h2000".U)
      dut.io.cmdOut.bits.stride.expect(64.U)
      dut.io.cmdOut.bits.clear.expect(true.B)
      dut.io.cmdOut.bits.last.expect(false.B)

      dut.clock.step()
      dut.io.cmdOut.bits.addr.expect("h2020".U)
      dut.io.cmdOut.bits.last.expect(false.B)

      dut.clock.step()
      dut.io.cmdOut.bits.addr.expect("h2200".U)
      dut.io.cmdOut.bits.last.expect(false.B)

      dut.clock.step()
      dut.io.cmdOut.bits.addr.expect("h2220".U)
      dut.io.cmdOut.bits.last.expect(true.B)
    }
  }

  Seq(NeoMatDataType.fp4.litValue -> "FP4", NeoMatDataType.sint4.litValue -> "SINT4").foreach {
    case (dataType, name) =>
      it should s"advance $name postprocess reduction by four base K groups" in {
        simulate(new MatPostProcessTaskGen(params)) { dut =>
          pokeCmd(
            dut,
            addr = 256,
            hoStride = 512,
            woStride = 32,
            taskCi = 16,
            taskCo = 4,
            taskHk = 1,
            taskWk = 1,
            taskHo = 1,
            taskWo = 4,
            accumulate = false,
            dataType = dataType
          )
          issueCmd(dut)

          dut.io.cmdOut.valid.expect(true.B)
          dut.io.cmdOut.bits.addr.expect(256.U)
          dut.io.cmdOut.bits.clear.expect(true.B)
          dut.io.cmdOut.bits.last.expect(false.B)

          dut.clock.step()
          dut.io.cmdOut.bits.addr.expect(264.U)
          dut.io.cmdOut.bits.clear.expect(true.B)
          dut.io.cmdOut.bits.last.expect(false.B)

          dut.clock.step()
          dut.io.cmdOut.bits.addr.expect(320.U)
          dut.io.cmdOut.bits.clear.expect(true.B)
          dut.io.cmdOut.bits.last.expect(false.B)

          dut.clock.step()
          dut.io.cmdOut.bits.addr.expect(328.U)
          dut.io.cmdOut.bits.clear.expect(true.B)
          dut.io.cmdOut.bits.last.expect(true.B)
        }
      }
    }
}
