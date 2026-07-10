/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: conv B/kernel load sequencing, B-scale metadata, BF16 tails, and 4-bit wide-K grouping.
 * Notes: Preserve tail and scale-window cases as regressions until covered by shared producer scenarios.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class ConvBProducerTaskGenSpec extends AnyFlatSpec with ChiselSim {
  private val params = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 2,
    sK = 2,
    cM = 2,
    cN = 2,
    cK = 2
  )

  private def pokeCmd(
    dut: ConvBProducerTaskGen,
    addr: BigInt,
    coStride: BigInt,
    hkStride: BigInt,
    wkStride: BigInt,
    bf16: Boolean,
    taskCi: BigInt = 8,
    taskCo: BigInt = 8,
    taskWo: BigInt = 4,
    taskHk: BigInt = 1,
    taskWk: BigInt = 1,
    scaleEnable: Boolean = false,
    scaleBaseAddr: BigInt = 0,
    scaleWkStride: BigInt = 0,
    scaleHkStride: BigInt = 0,
    scaleCoStride: BigInt = 0,
    dataType: Option[BigInt] = None
  ): Unit = {
    dut.io.cmdIn.bits.dataType.poke(dataType.getOrElse(BigInt(if (bf16) 2 else 0)).U)
    dut.io.cmdIn.bits.bf16.poke((if (bf16) 1 else 0).B)
    dut.io.cmdIn.bits.addr.poke(addr.U)
    dut.io.cmdIn.bits.scaleEnable.poke((if (scaleEnable) 1 else 0).B)
    dut.io.cmdIn.bits.scaleBaseAddr.poke(scaleBaseAddr.U)
    dut.io.cmdIn.bits.scaleWkStride.poke(scaleWkStride.U)
    dut.io.cmdIn.bits.scaleHkStride.poke(scaleHkStride.U)
    dut.io.cmdIn.bits.scaleCoStride.poke(scaleCoStride.U)
    dut.io.cmdIn.bits.coStride.poke(coStride.U)
    dut.io.cmdIn.bits.hkStride.poke(hkStride.U)
    dut.io.cmdIn.bits.wkStride.poke(wkStride.U)
    dut.io.cmdIn.bits.swizzle.poke(5.U)
    dut.io.cmdIn.bits.taskCi.poke(taskCi.U)
    dut.io.cmdIn.bits.taskCo.poke(taskCo.U)
    dut.io.cmdIn.bits.taskHk.poke(taskHk.U)
    dut.io.cmdIn.bits.taskWk.poke(taskWk.U)
    dut.io.cmdIn.bits.taskHo.poke(1.U)
    dut.io.cmdIn.bits.taskWo.poke(taskWo.U)
  }

  private def issueCmd(dut: ConvBProducerTaskGen): Unit = {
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

  private def expectScale(
    dut: ConvBProducerTaskGen,
    expectedEnable: Boolean,
    expectedAddr: BigInt,
    expectedStride: BigInt
  ): Unit = {
    dut.io.cmdOut.bits.scale.enable.expect((if (expectedEnable) 1 else 0).B)
    dut.io.cmdOut.bits.scale.addr.expect(expectedAddr.U)
    dut.io.cmdOut.bits.scale.stride.expect(expectedStride.U)
    dut.io.cmdOut.bits.scale.zeroPad.hiValid.expect(true.B)
    dut.io.cmdOut.bits.scale.zeroPad.wiValidMask.expect("b11".U)
  }

  behavior of "ConvBProducerTaskGen"

  it should "emit the expected first B loads in fp32 mode" in {
    simulate(new ConvBProducerTaskGen(params)) { dut =>
      pokeCmd(dut, addr = 32, coStride = 100, hkStride = 1000, wkStride = 10000, bf16 = false)
      issueCmd(dut)

      dut.io.cmdOut.valid.expect(true.B)
      dut.io.cmdOut.bits.regId.expect(0.U)
      dut.io.cmdOut.bits.addr.expect(32.U)
      dut.io.cmdOut.bits.stride.expect(100.U)
      dut.io.cmdOut.bits.swizzle.expect(5.U)

      dut.clock.step()
      dut.io.cmdOut.bits.regId.expect(1.U)
      dut.io.cmdOut.bits.addr.expect(232.U)

      dut.clock.step()
      dut.io.cmdOut.bits.regId.expect(2.U)
      dut.io.cmdOut.bits.addr.expect(40.U)
    }
  }

  it should "use 2-byte ci strides in bf16 mode" in {
    simulate(new ConvBProducerTaskGen(params)) { dut =>
      pokeCmd(dut, addr = 64, coStride = 80, hkStride = 800, wkStride = 8000, bf16 = true)
      issueCmd(dut)

      dut.io.cmdOut.valid.expect(true.B)
      dut.io.cmdOut.bits.addr.expect(64.U)

      dut.clock.step()
      dut.io.cmdOut.bits.addr.expect(224.U)

      dut.clock.step()
      dut.io.cmdOut.bits.addr.expect(66.U)
    }
  }

  Seq(4 -> "fp8", 6 -> "mxfp8").foreach { case (dataType, name) =>
    it should s"use byte ci strides in $name mode" in {
      simulate(new ConvBProducerTaskGen(params)) { dut =>
        pokeCmd(
          dut,
          addr = 64,
          coStride = 80,
          hkStride = 800,
          wkStride = 8000,
          bf16 = false,
          dataType = Some(dataType)
        )
        issueCmd(dut)

        dut.io.cmdOut.valid.expect(true.B)
        dut.io.cmdOut.bits.addr.expect(64.U)

        dut.clock.step()
        dut.io.cmdOut.bits.addr.expect(224.U)

        dut.clock.step()
        dut.io.cmdOut.bits.addr.expect(66.U)
      }
    }
  }

  Seq(
    NeoMatDataType.fp4.litValue -> "FP4",
    NeoMatDataType.mxfp4.litValue -> "MXFP4",
    NeoMatDataType.sint4.litValue -> "SINT4"
  ).foreach {
    case (dataType, name) =>
      it should s"advance $name subCi by four base K groups and mark wideK" in {
        simulate(new ConvBProducerTaskGen(params)) { dut =>
          pokeCmd(
            dut,
            addr = 64,
            coStride = 80,
            hkStride = 800,
            wkStride = 8000,
            bf16 = false,
            taskCi = 16,
            dataType = Some(dataType)
          )
          issueCmd(dut)

          dut.io.cmdOut.valid.expect(true.B)
          dut.io.cmdOut.bits.addr.expect(64.U)
          dut.io.cmdOut.bits.wideK.expect(true.B)

          dut.clock.step()
          dut.io.cmdOut.bits.addr.expect(224.U)
          dut.io.cmdOut.bits.wideK.expect(true.B)

          dut.clock.step()
          dut.io.cmdOut.bits.addr.expect(68.U)
          dut.io.cmdOut.bits.wideK.expect(true.B)
        }
      }
    }

  // Regression: BF16 tail Ci must cap subCi expansion without dropping later Co tiles.
  it should "stop subCi expansion at the active BF16 ci tail" in {
    simulate(new ConvBProducerTaskGen(params)) { dut =>
      pokeCmd(dut, addr = 64, coStride = 80, hkStride = 800, wkStride = 8000, bf16 = true, taskCi = 2, taskCo = 8, taskWo = 4)
      issueCmd(dut)

      dut.io.cmdOut.valid.expect(true.B)
      dut.io.cmdOut.bits.addr.expect(64.U)
      dut.clock.step()
      dut.io.cmdOut.bits.addr.expect(224.U)
      dut.clock.step()
      dut.io.cmdOut.bits.addr.expect(384.U)
    }
  }

  it should "disable B scale metadata when scaleEnable is false" in {
    simulate(new ConvBProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 32,
        coStride = 100,
        hkStride = 1000,
        wkStride = 10000,
        bf16 = false,
        scaleEnable = false,
        scaleBaseAddr = 2000,
        scaleWkStride = 100,
        scaleHkStride = 1000,
        scaleCoStride = 11
      )
      issueCmd(dut)

      dut.io.cmdOut.valid.expect(true.B)
      dut.io.cmdOut.bits.scale.enable.expect(false.B)
    }
  }

  // Regression: B-scale address loops must advance across subCo, subCi, Wk, and Hk.
  it should "emit B scale addresses across subCo subCi wk and hk iterations" in {
    simulate(new ConvBProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 32,
        coStride = 100,
        hkStride = 1000,
        wkStride = 10000,
        bf16 = false,
        taskCi = 4,
        taskCo = 4,
        taskWo = 1,
        taskHk = 2,
        taskWk = 2,
        scaleEnable = true,
        scaleBaseAddr = 2000,
        scaleWkStride = 100,
        scaleHkStride = 1000,
        scaleCoStride = 11
      )
      issueCmd(dut)
      dut.io.releaseIn.poke(true.B)

      expectScale(dut, expectedEnable = true, expectedAddr = 2000, expectedStride = 11)
      dut.clock.step()
      expectScale(dut, expectedEnable = true, expectedAddr = 2022, expectedStride = 11)
      dut.clock.step()
      expectScale(dut, expectedEnable = true, expectedAddr = 2001, expectedStride = 11)
      dut.clock.step()
      expectScale(dut, expectedEnable = true, expectedAddr = 2023, expectedStride = 11)
      dut.clock.step()
      expectScale(dut, expectedEnable = true, expectedAddr = 2100, expectedStride = 11)
      for (_ <- 0 until 4) {
        dut.clock.step()
      }
      expectScale(dut, expectedEnable = true, expectedAddr = 3000, expectedStride = 11)
    }
  }

  it should "use one MXFP4 B scale group per four base K groups" in {
    simulate(new ConvBProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 32,
        coStride = 100,
        hkStride = 1000,
        wkStride = 10000,
        bf16 = false,
        taskCi = 16,
        taskCo = 4,
        taskWo = 1,
        scaleEnable = true,
        scaleBaseAddr = 2000,
        scaleWkStride = 100,
        scaleHkStride = 1000,
        scaleCoStride = 11,
        dataType = Some(NeoMatDataType.mxfp4.litValue)
      )
      issueCmd(dut)
      dut.io.releaseIn.poke(true.B)

      expectScale(dut, expectedEnable = true, expectedAddr = 2000, expectedStride = 11)
      dut.clock.step()
      expectScale(dut, expectedEnable = true, expectedAddr = 2022, expectedStride = 11)
      dut.clock.step()
      expectScale(dut, expectedEnable = true, expectedAddr = 2001, expectedStride = 11)
    }
  }
}
