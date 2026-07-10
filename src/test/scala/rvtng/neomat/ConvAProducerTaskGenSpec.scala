/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: conv A/payload load sequencing, A-scale metadata, padding masks, and 4-bit wide-K grouping.
 * Notes: Fold one-off padding/scale races into table-driven A-producer scenarios when they stabilize.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class ConvAProducerTaskGenSpec extends AnyFlatSpec with ChiselSim {
  private val params = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 1,
    sK = 2,
    cM = 2,
    cN = 1,
    cK = 2
  )

  private def pokeCmd(
    dut: ConvAProducerTaskGen,
    addr: BigInt,
    hiStride: BigInt,
    wiStride: BigInt,
    taskWi: BigInt,
    padL: BigInt,
    scaleEnable: Boolean = false,
    scaleBaseAddr: BigInt = 0,
    scaleWiStride: BigInt = 0,
    scaleHiStride: BigInt = 0,
    dataType: BigInt = 0,
    taskCi: BigInt = 8
  ): Unit = {
    dut.io.cmdIn.bits.dataType.poke(dataType.U)
    dut.io.cmdIn.bits.bf16.poke(false.B)
    dut.io.cmdIn.bits.addr.poke(addr.U)
    dut.io.cmdIn.bits.scaleEnable.poke((if (scaleEnable) 1 else 0).B)
    dut.io.cmdIn.bits.scaleBaseAddr.poke(scaleBaseAddr.U)
    dut.io.cmdIn.bits.scaleWiStride.poke(scaleWiStride.U)
    dut.io.cmdIn.bits.scaleHiStride.poke(scaleHiStride.U)
    dut.io.cmdIn.bits.hiStride.poke(hiStride.U)
    dut.io.cmdIn.bits.wiStride.poke(wiStride.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.taskHi.poke(8.U)
    dut.io.cmdIn.bits.taskWi.poke(taskWi.U)
    dut.io.cmdIn.bits.taskCi.poke(taskCi.U)
    dut.io.cmdIn.bits.taskHk.poke(1.U)
    dut.io.cmdIn.bits.taskWk.poke(1.U)
    dut.io.cmdIn.bits.taskHo.poke(1.U)
    dut.io.cmdIn.bits.taskWo.poke(8.U)
    dut.io.cmdIn.bits.strideH.poke(1.U)
    dut.io.cmdIn.bits.strideW.poke(1.U)
    dut.io.cmdIn.bits.dilationH.poke(1.U)
    dut.io.cmdIn.bits.dilationW.poke(1.U)
    dut.io.cmdIn.bits.padU.poke(0.U)
    dut.io.cmdIn.bits.padL.poke(padL.U)
  }

  private def issueCmd(dut: ConvAProducerTaskGen): Unit = {
    dut.io.ackIn.poke(false.B)
    dut.io.releaseIn.poke(false.B)
    dut.io.cmdOut.ready.poke(true.B)
    dut.io.cmdIn.valid.poke(true.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  private def expectCmd(
    dut: ConvAProducerTaskGen,
    expectedAddr: BigInt,
    expectedStride: BigInt,
    expectedRegId: BigInt,
    expectedHiValid: Boolean,
    expectedMask: BigInt
  ): Unit = {
    dut.io.cmdOut.valid.expect(true.B)
    dut.io.cmdOut.bits.addr.expect(expectedAddr.U)
    dut.io.cmdOut.bits.stride.expect(expectedStride.U)
    dut.io.cmdOut.bits.regId.expect(expectedRegId.U)
    dut.io.cmdOut.bits.zeroPad.hiValid.expect((if (expectedHiValid) 1 else 0).B)
    dut.io.cmdOut.bits.zeroPad.wiValidMask.expect(expectedMask.U)
  }

  private def expectScale(
    dut: ConvAProducerTaskGen,
    expectedEnable: Boolean,
    expectedAddr: BigInt,
    expectedStride: BigInt,
    expectedHiValid: Boolean,
    expectedMask: BigInt
  ): Unit = {
    dut.io.cmdOut.bits.scale.enable.expect((if (expectedEnable) 1 else 0).B)
    dut.io.cmdOut.bits.scale.addr.expect(expectedAddr.U)
    dut.io.cmdOut.bits.scale.stride.expect(expectedStride.U)
    dut.io.cmdOut.bits.scale.zeroPad.hiValid.expect((if (expectedHiValid) 1 else 0).B)
    dut.io.cmdOut.bits.scale.zeroPad.wiValidMask.expect(expectedMask.U)
  }

  behavior of "ConvAProducerTaskGen"

  it should "emit the expected first load for a simple in-range configuration" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(dut, addr = 16, hiStride = 100, wiStride = 10, taskWi = 8, padL = 0)
      issueCmd(dut)
      expectCmd(dut, expectedAddr = 16, expectedStride = 10, expectedRegId = 0, expectedHiValid = true, expectedMask = 0x3)
    }
  }

  it should "mask off left-padded lanes on the first tile" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(dut, addr = 16, hiStride = 100, wiStride = 10, taskWi = 8, padL = 1)
      issueCmd(dut)
      expectCmd(dut, expectedAddr = 16, expectedStride = 10, expectedRegId = 0, expectedHiValid = true, expectedMask = 0x2)
    }
  }

  it should "advance address and regId across subW and subCi iterations" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(dut, addr = 16, hiStride = 100, wiStride = 10, taskWi = 8, padL = 0)
      issueCmd(dut)

      expectCmd(dut, expectedAddr = 16, expectedStride = 10, expectedRegId = 0, expectedHiValid = true, expectedMask = 0x3)
      dut.clock.step()
      expectCmd(dut, expectedAddr = 36, expectedStride = 10, expectedRegId = 1, expectedHiValid = true, expectedMask = 0x3)
      dut.clock.step()
      expectCmd(dut, expectedAddr = 18, expectedStride = 10, expectedRegId = 2, expectedHiValid = true, expectedMask = 0x3)
      dut.clock.step()
      expectCmd(dut, expectedAddr = 38, expectedStride = 10, expectedRegId = 3, expectedHiValid = true, expectedMask = 0x3)
    }
  }

  Seq(
    NeoMatDataType.fp4.litValue -> "FP4",
    NeoMatDataType.mxfp4.litValue -> "MXFP4",
    NeoMatDataType.sint4.litValue -> "SINT4"
  ).foreach {
    case (dataType, name) =>
      it should s"advance $name subCi by four base K groups and mark wideK" in {
        simulate(new ConvAProducerTaskGen(params)) { dut =>
          pokeCmd(dut, addr = 16, hiStride = 100, wiStride = 10, taskWi = 4, padL = 0, dataType = dataType, taskCi = 16)
          issueCmd(dut)

          expectCmd(dut, expectedAddr = 16, expectedStride = 10, expectedRegId = 0, expectedHiValid = true, expectedMask = 0x3)
          dut.io.cmdOut.bits.wideK.expect(true.B)
          dut.clock.step()
          expectCmd(dut, expectedAddr = 36, expectedStride = 10, expectedRegId = 1, expectedHiValid = true, expectedMask = 0x3)
          dut.io.cmdOut.bits.wideK.expect(true.B)
          dut.clock.step()
          expectCmd(dut, expectedAddr = 20, expectedStride = 10, expectedRegId = 2, expectedHiValid = true, expectedMask = 0x3)
          dut.io.cmdOut.bits.wideK.expect(true.B)
        }
      }
    }

  it should "disable A scale metadata when scaleEnable is false" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 8,
        padL = 0,
        scaleEnable = false,
        scaleBaseAddr = 1000,
        scaleWiStride = 7,
        scaleHiStride = 70
      )
      issueCmd(dut)

      expectCmd(dut, expectedAddr = 16, expectedStride = 10, expectedRegId = 0, expectedHiValid = true, expectedMask = 0x3)
      dut.io.cmdOut.bits.scale.enable.expect(false.B)
    }
  }

  it should "emit A scale address stride and mask for the first in-range tile" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 8,
        padL = 0,
        scaleEnable = true,
        scaleBaseAddr = 1000,
        scaleWiStride = 7,
        scaleHiStride = 70
      )
      issueCmd(dut)

      expectScale(dut, expectedEnable = true, expectedAddr = 1000, expectedStride = 7, expectedHiValid = true, expectedMask = 0x3)
    }
  }

  it should "advance A scale address across subW and subCi iterations" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 8,
        padL = 0,
        scaleEnable = true,
        scaleBaseAddr = 1000,
        scaleWiStride = 7,
        scaleHiStride = 70
      )
      issueCmd(dut)

      expectScale(dut, expectedEnable = true, expectedAddr = 1000, expectedStride = 7, expectedHiValid = true, expectedMask = 0x3)
      dut.clock.step()
      expectScale(dut, expectedEnable = true, expectedAddr = 1014, expectedStride = 7, expectedHiValid = true, expectedMask = 0x3)
      dut.clock.step()
      expectScale(dut, expectedEnable = true, expectedAddr = 1001, expectedStride = 7, expectedHiValid = true, expectedMask = 0x3)
    }
  }

  it should "use one MXFP4 A scale group per four base K groups" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 8,
        padL = 0,
        scaleEnable = true,
        scaleBaseAddr = 1000,
        scaleWiStride = 7,
        scaleHiStride = 70,
        dataType = NeoMatDataType.mxfp4.litValue,
        taskCi = 16
      )
      issueCmd(dut)

      expectScale(dut, expectedEnable = true, expectedAddr = 1000, expectedStride = 7, expectedHiValid = true, expectedMask = 0x3)
      dut.clock.step()
      expectScale(dut, expectedEnable = true, expectedAddr = 1014, expectedStride = 7, expectedHiValid = true, expectedMask = 0x3)
      dut.clock.step()
      expectScale(dut, expectedEnable = true, expectedAddr = 1001, expectedStride = 7, expectedHiValid = true, expectedMask = 0x3)
    }
  }

  it should "pass A padding mask into scale metadata" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 8,
        padL = 1,
        scaleEnable = true,
        scaleBaseAddr = 1000,
        scaleWiStride = 7,
        scaleHiStride = 70
      )
      issueCmd(dut)

      expectScale(dut, expectedEnable = true, expectedAddr = 1000, expectedStride = 7, expectedHiValid = true, expectedMask = 0x2)
    }
  }

  // Regression: an invalid first payload tile due to padding must still start the scale window.
  it should "keep A scale window enabled when the first padded payload tile is invalid" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 8,
        padL = 2,
        scaleEnable = true,
        scaleBaseAddr = 1000,
        scaleWiStride = 7,
        scaleHiStride = 70
      )
      issueCmd(dut)

      dut.io.cmdOut.bits.zeroPad.wiValidMask.expect(0.U)
      dut.io.cmdOut.bits.scale.enable.expect(true.B)
      dut.io.cmdOut.bits.scale.windowStart.expect(true.B)
      dut.io.cmdOut.bits.scale.rowValidMask.expect("b1100".U)
      dut.io.cmdOut.bits.scale.windowCmdCount.expect(2.U)
    }
  }
}
