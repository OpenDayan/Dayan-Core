package rvtng.utils

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util.log2Ceil
import org.scalatest.flatspec.AnyFlatSpec

class WrappingCounterProbe(modulus: Int) extends Module {
  private val width = math.max(1, log2Ceil(modulus))
  val io = IO(new Bundle {
    val enable = Input(Bool())
    val value = Output(UInt(width.W))
  })

  val value = RegInit(0.U(width.W))
  value := WrappingCounter.increment(value, io.enable, modulus)
  io.value := value
}

class WrappingCounterSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "WrappingCounter.increment"

  it should "hold and naturally wrap a power-of-two modulus" in {
    simulate(new WrappingCounterProbe(4)) { dut =>
      dut.io.enable.poke(false.B)
      dut.clock.step(2)
      dut.io.value.expect(0.U)

      dut.io.enable.poke(true.B)
      Seq(1, 2, 3, 0, 1).foreach { expected =>
        dut.clock.step()
        dut.io.value.expect(expected.U)
      }
    }
  }

  it should "explicitly wrap a non-power-of-two modulus" in {
    simulate(new WrappingCounterProbe(3)) { dut =>
      dut.io.enable.poke(true.B)
      Seq(1, 2, 0, 1).foreach { expected =>
        dut.clock.step()
        dut.io.value.expect(expected.U)
      }
    }
  }

  it should "remain zero for modulus one" in {
    simulate(new WrappingCounterProbe(1)) { dut =>
      dut.io.enable.poke(true.B)
      dut.clock.step(4)
      dut.io.value.expect(0.U)
    }
  }
}
