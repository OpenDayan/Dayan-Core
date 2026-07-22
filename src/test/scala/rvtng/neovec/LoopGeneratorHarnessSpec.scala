package rvtng.neovec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable

class LoopGeneratorHarnessSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "LoopGeneratorHarness chiselsim test"

  it should "walk all four dimensions and generate strided iterators" in {
    val dim0 = 5
    val dim1 = 0
    val dim2 = 4
    val dim3 = 3
    val init0 = 233
    val init1 = 455
    val strides = Vector(
      Vector(5, 6),
      Vector(7, 8),
      Vector(9, 10),
      Vector(11, 12)
    )
    val expected = mutable.Queue.empty[Vector[Int]]
    for {
      d3 <- 0 to dim3
      d2 <- 0 to dim2
      d1 <- 0 to dim1
      d0 <- 0 to dim0
    } expected.enqueue(Vector(d0, d1, d2, d3))

    simulate(new LoopGeneratorHarness) { dut =>
      dut.io.inFire.poke(true.B)
      dut.io.outFire.poke(false.B)
      dut.io.dims(0).poke(dim0.U)
      dut.io.dims(1).poke(dim1.U)
      dut.io.dims(2).poke(dim2.U)
      dut.io.dims(3).poke(dim3.U)
      dut.io.inits(0).poke(init0.U)
      dut.io.inits(1).poke(init1.U)
      for (dim <- 0 until 4; base <- 0 until 2) {
        dut.io.strides(dim)(base).poke(strides(dim)(base).U)
      }
      dut.clock.step()
      dut.io.inFire.poke(false.B)

      var cycle = 1
      while (expected.nonEmpty) {
        val dims = expected.front
        dims.zipWithIndex.foreach { case (value, idx) =>
          dut.io.curDims(idx).expect(value.U)
        }
        val iter0 = init0 + dims.indices.map(i => dims(i) * strides(i)(0)).sum
        val iter1 = init1 + dims.indices.map(i => dims(i) * strides(i)(1)).sum
        dut.io.iters(0).expect(iter0.U)
        dut.io.iters(1).expect(iter1.U)
        dut.io.last.expect((expected.size == 1).B)

        val fire = cycle % 3 == 1
        dut.io.outFire.poke(fire.B)
        dut.clock.step()
        if (fire) {
          expected.dequeue()
        }
        cycle += 1
      }
    }
  }
}
