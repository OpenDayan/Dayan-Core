package rvtng.neouram

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

class ArbTestHarnessSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "ArbTestHarness"

  private val InputCount = 49

  private def drive(dut: ArbTestHarness, valid: IndexedSeq[Boolean], qosCount: IndexedSeq[Int]): Unit = {
    for (i <- 0 until InputCount) {
      dut.io.inValid(i).poke(valid(i).B)
      dut.io.inQosThresholds(i).poke(((1 << qosCount(i)) - 1).U)
    }
  }

  private def expectedWinner(
    valid: IndexedSeq[Boolean],
    qosCount: IndexedSeq[Int],
    lastGrant: Int
  ): Option[Int] = {
    val hasUrgent = valid.indices.exists(i => valid(i) && qosCount(i) >= AtomicArbiterQos.UrgentLevel)
    val eligible = valid.indices.filter(i =>
      valid(i) && (!hasUrgent || qosCount(i) >= AtomicArbiterQos.UrgentLevel)
    )
    eligible.find(_ > lastGrant).orElse(eligible.headOption)
  }

  it should "match the legacy 49-input RR policy including QoS and wraparound" in {
    simulate(new ArbTestHarness) { dut =>
      val idleValid = IndexedSeq.fill(InputCount)(false)
      val idleQos = IndexedSeq.fill(InputCount)(0)
      drive(dut, idleValid, idleQos)
      dut.clock.step(3)

      val rng = new Random(11)
      val directed = IndexedSeq.fill(InputCount * 2)(
        IndexedSeq.fill(InputCount)(true) -> idleQos
      )
      val qosThreshold = IndexedSeq(
        IndexedSeq.tabulate(InputCount)(i => i == 1 || i == 40) ->
          IndexedSeq.tabulate(InputCount)(i => if (i == 1) 2 else if (i == 40) 3 else 0)
      )
      val randomized = IndexedSeq.fill(500) {
        IndexedSeq.fill(InputCount)(rng.nextInt(100) < 45) ->
          IndexedSeq.fill(InputCount)(rng.nextInt(AtomicArbiterQos.LevelCount + 1))
      }

      var lastGrant = 0
      var expectedS1 = Option.empty[Int]
      var expectedS2 = Option.empty[Int]

      for (((valid, qosCount), cycle) <- (directed ++ qosThreshold ++ randomized).zipWithIndex) {
        drive(dut, valid, qosCount)

        val legacyOutValid = dut.io.legacyOut.valid.peek().litToBoolean
        val optimizedOutValid = dut.io.optimizedOut.valid.peek().litToBoolean
        assert(legacyOutValid == expectedS2.nonEmpty,
          s"legacy output valid mismatch at cycle $cycle")
        assert(optimizedOutValid == expectedS2.nonEmpty,
          s"optimized output valid mismatch at cycle $cycle")
        expectedS2.foreach { expected =>
          assert(dut.io.legacyOut.bits.peek().litValue == expected,
            s"legacy output mismatch at cycle $cycle")
          assert(dut.io.optimizedOut.bits.peek().litValue == expected,
            s"optimized output mismatch at cycle $cycle")
        }

        val expected = expectedWinner(valid, qosCount, lastGrant)
        val legacyWinner = valid.indices.filter(i =>
          valid(i) && dut.io.legacyReady(i).peek().litToBoolean)
        val optimizedWinner = valid.indices.filter(i =>
          valid(i) && dut.io.optimizedReady(i).peek().litToBoolean)
        assert(legacyWinner == expected.toSeq,
          s"legacy winner mismatch at cycle $cycle: $legacyWinner != $expected")
        assert(optimizedWinner == expected.toSeq,
          s"optimized winner mismatch at cycle $cycle: $optimizedWinner != $expected")

        dut.clock.step()
        expectedS2 = expectedS1
        expectedS1 = expected
        expected.foreach(lastGrant = _)
      }

      drive(dut, idleValid, idleQos)
      for (_ <- 0 until 3) {
        assert(dut.io.legacyOut.valid.peek().litToBoolean == expectedS2.nonEmpty)
        assert(dut.io.optimizedOut.valid.peek().litToBoolean == expectedS2.nonEmpty)
        expectedS2.foreach { expected =>
          dut.io.legacyOut.bits.expect(expected.U)
          dut.io.optimizedOut.bits.expect(expected.U)
        }
        dut.clock.step()
        expectedS2 = expectedS1
        expectedS1 = None
      }
    }
  }
}
