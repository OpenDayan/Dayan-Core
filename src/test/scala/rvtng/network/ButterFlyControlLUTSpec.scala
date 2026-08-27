package rvtng.network

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util._
import org.scalatest.flatspec.AnyFlatSpec

class ButterFlyControlLUTHarness(n: Int) extends Module {
  private val idxWidth = log2Ceil(n)

  val io = IO(new Bundle {
    val inValid = Input(Bool())
    val in = Input(Vec(n, UInt(32.W)))
    val amount = Input(UInt(idxWidth.W))
    val outValid = Output(Bool())
    val out = Output(Vec(n, UInt(32.W)))
  })

  private def bitReverse(value: Int): Int = {
    var v = value
    var result = 0
    for (_ <- 0 until idxWidth) {
      result = (result << 1) | (v & 1)
      v = v >> 1
    }
    result
  }

  val core = Module(new ButterflyNet(UInt(32.W), n))
  core.io.inValid := io.inValid
  core.io.in := io.in
  core.io.inControl := ButterFlyControlLUT(n, 6.U(3.W), io.amount)._1

  for (lane <- 0 until n) {
    io.out(lane) := core.io.out(bitReverse(lane))
  }
  io.outValid := core.io.outValid
}

class ButterFlyControlLUTSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "ButterFlyControlLUT"

  it should "route and repeat every compressed group-zero lane" in {
    val n = 64

    simulate(new ButterFlyControlLUTHarness(n)) { dut =>
      dut.io.inValid.poke(false.B)
      dut.clock.step(4)

      for (lane <- 0 until n) {
        dut.io.in(lane).poke((0x1000 + lane).U)
      }

      for (amount <- 0 to 4) {
        dut.io.inValid.poke(true.B)
        dut.io.amount.poke(amount.U)
        dut.clock.step()
        dut.io.inValid.poke(false.B)

        while (!dut.io.outValid.peek().litToBoolean) {
          dut.clock.step()
        }

        val groupSize = 1 << (amount + 1)
        val packedLaneCount = n / groupSize
        for (lane <- 0 until n) {
          val packedLane = lane % packedLaneCount
          dut.io.out(lane).expect((0x1000 + packedLane * groupSize).U)
        }
      }
    }
  }
}
