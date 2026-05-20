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
    taskWo: BigInt = 4
  ): Unit = {
    dut.io.cmdIn.bits.bf16.poke((if (bf16) 1 else 0).B)
    dut.io.cmdIn.bits.addr.poke(addr.U)
    dut.io.cmdIn.bits.coStride.poke(coStride.U)
    dut.io.cmdIn.bits.hkStride.poke(hkStride.U)
    dut.io.cmdIn.bits.wkStride.poke(wkStride.U)
    dut.io.cmdIn.bits.swizzle.poke(5.U)
    dut.io.cmdIn.bits.taskCi.poke(taskCi.U)
    dut.io.cmdIn.bits.taskCo.poke(taskCo.U)
    dut.io.cmdIn.bits.taskHk.poke(1.U)
    dut.io.cmdIn.bits.taskWk.poke(1.U)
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
}
