package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatConsumerTaskGenSpec extends AnyFlatSpec with ChiselSim {
  private val params = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 2,
    sK = 16,
    cM = 16,
    cN = 8,
    cK = 32
  )

  behavior of "MatConsumerTaskGen"

  it should "emit a stable physical C-slot mask for every GEMM M/N tail shape" in {
    val shapes = Seq(
      (0, 0, BigInt("0001", 2), Seq(0)),
      (0, 1, BigInt("0011", 2), Seq(0, 1)),
      (1, 0, BigInt("0101", 2), Seq(0, 2)),
      (1, 1, BigInt("1111", 2), Seq(0, 1, 2, 3))
    )

    shapes.foreach { case (mTile, nTile, mask, expectedSlots) =>
      simulate(new MatConsumerTaskGen(params)) { dut =>
        dut.io.cmdOut.ready.poke(true.B)
        dut.io.aAck.valid.poke(true.B)
        dut.io.aAck.bits.regId.poke(0.U)
        dut.io.bAck.valid.poke(true.B)
        dut.io.bAck.bits.regId.poke(0.U)
        dut.io.ppAlloc.valid.poke(true.B)
        dut.io.cmdIn.bits.mTile.poke(mTile.U)
        dut.io.cmdIn.bits.nTile.poke(nTile.U)
        dut.io.cmdIn.bits.kTile.poke(0.U)
        dut.io.cmdIn.bits.bf16.poke(true.B)
        dut.io.cmdIn.valid.poke(true.B)
        while (!dut.io.cmdIn.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cmdIn.valid.poke(false.B)

        expectedSlots.foreach { slot =>
          dut.io.cmdOut.valid.expect(true.B)
          dut.io.cmdOut.bits.regC.expect(slot.U)
          dut.io.cmdOut.bits.cSlotMask.expect(mask.U)
          dut.io.cmdOut.bits.clear.expect(true.B)
          dut.io.cmdOut.bits.writeback.expect(true.B)
          dut.clock.step()
        }
        dut.io.cmdOut.valid.expect(false.B)
      }
    }
  }
}
