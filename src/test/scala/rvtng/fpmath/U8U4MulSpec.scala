package rvtng.fpmath

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.fpmath.DPArray._

import scala.collection.mutable
import scala.util.Random

trait U8U4MulChecks extends rvtng.IsolatedChiselSim { this: AnyFlatSpec =>
  private sealed trait MulMode
  private case class U8Expected(out: Vector[Vector[Int]]) extends MulMode
  private case class U4Expected(out: Vector[Vector[Vector[Int]]]) extends MulMode

  protected def checkMul[T <: Module with U8U4FusedMxNyKzMul](
      gen: => T,
      mSize: Int,
      nSize: Int,
      seed: Int
  ): Unit = {
    val rng = new Random(seed)
    val pending = mutable.Queue.empty[Option[MulMode]]

    simulate(gen) { dut =>
      val effectiveLatency = 1
      dut.valid.poke(false.B)
      dut.clock.step(4)

      def stepAndCheck(): Unit = {
        dut.clock.step()
        if (pending.length > effectiveLatency) {
          pending.dequeue().foreach {
            case U8Expected(out) =>
              for (m <- out.indices; n <- out(m).indices) {
                dut.u8_out(m)(n).expect(out(m)(n).U)
              }
            case U4Expected(out) =>
              for (m <- out.indices; n <- out(m).indices; k <- out(m)(n).indices) {
                dut.u4_out(m)(n)(k).expect(out(m)(n)(k).U)
              }
          }
        }
      }

      for (_ <- 0 until 200) {
        val useU8 = rng.nextBoolean()
        dut.valid.poke(true.B)
        dut.u8.poke(useU8.B)
        if (useU8) {
          val a = Vector.fill(mSize)(rng.nextInt(256))
          val b = Vector.fill(nSize)(rng.nextInt(256))
          for (m <- 0 until mSize) {
            dut.a_u8(m).poke(a(m).U)
            dut.a_u4(m)(0).poke(0.U)
            dut.a_u4(m)(1).poke(0.U)
          }
          for (n <- 0 until nSize) {
            dut.b_u8(n).poke(b(n).U)
            dut.b_u4(n)(0).poke(0.U)
            dut.b_u4(n)(1).poke(0.U)
          }
          pending.enqueue(Some(U8Expected(Vector.tabulate(mSize, nSize)((m, n) => a(m) * b(n)))))
        } else {
          val a = Vector.fill(mSize, 2)(rng.nextInt(16))
          val b = Vector.fill(nSize, 2)(rng.nextInt(16))
          for (m <- 0 until mSize) {
            dut.a_u8(m).poke(0.U)
            dut.a_u4(m)(0).poke(a(m)(0).U)
            dut.a_u4(m)(1).poke(a(m)(1).U)
          }
          for (n <- 0 until nSize) {
            dut.b_u8(n).poke(0.U)
            dut.b_u4(n)(0).poke(b(n)(0).U)
            dut.b_u4(n)(1).poke(b(n)(1).U)
          }
          pending.enqueue(Some(U4Expected(Vector.tabulate(mSize, nSize, 2)((m, n, k) => a(m)(k) * b(n)(k)))))
        }
        stepAndCheck()
      }

      dut.valid.poke(false.B)
      for (_ <- 0 until effectiveLatency + 1) {
        pending.enqueue(None)
        stepAndCheck()
      }
    }
  }
}

class U8m1n1k1U4m1n1k2MulSpec extends AnyFlatSpec with U8U4MulChecks {
  behavior of "U8m1n1k1U4m1n1k2Mul"

  it should "match the scalar U8 and U4 multiplication scoreboard" in {
    checkMul(new U8m1n1k1U4m1n1k2Mul(1, 1, 2), 1, 1, 11)
  }
}

class U8m2n2k1U4m2n2k2MulSpec extends AnyFlatSpec with U8U4MulChecks {
  behavior of "U8m2n2k1U4m2n2k2Mul"

  it should "match the 2x2 U8 and U4 multiplication scoreboard" in {
    checkMul(new U8m2n2k1U4m2n2k2Mul(2, 2, 2), 2, 2, 12)
  }
}

class U8k1U4k2MulAsicSpec extends AnyFlatSpec with U8U4MulChecks {
  behavior of "U8k1U4k2MulAsic"

  it should "match the generic U8 and U4 multiplication scoreboard" in {
    checkMul(new U8k1U4k2MulAsic(2, 2, 2), 2, 2, 13)
  }
}
