package rvtng.neouram

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

class AtomicArbiterSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "AtomicArbiter"

  private val DataWidth = 16

  private def lit(v: Int): UInt = BigInt(v & 0xffff).U(DataWidth.W)

  private def clearInputs(dut: AtomicArbiter[UInt], defaultReady: Boolean = true): Unit = {
    dut.io.in.zipWithIndex.foreach { case (port, idx) =>
      port.valid.poke(false.B)
      port.bits.poke(0.U(DataWidth.W))
      dut.io.inQosThresholds(idx).poke(0.U)
    }
    dut.io.inDelay.zipWithIndex.foreach { case (value, _) =>
      value.poke(0.U(DataWidth.W))
    }
    dut.io.inGrantSel.poke(0.U)
    dut.io.out.ready.poke(defaultReady.B)
  }

  private def driveInput(
    dut: AtomicArbiter[UInt],
    idx: Int,
    valid: Boolean,
    bits: Int,
    delayed: Int
  ): Unit = {
    dut.io.in(idx).valid.poke(valid.B)
    dut.io.in(idx).bits.poke(lit(bits))
    dut.io.inDelay(idx).poke(lit(delayed))
  }

  private def outValue(dut: AtomicArbiter[UInt]): Option[Int] = {
    if (dut.io.out.valid.peek().litToBoolean) {
      Some(dut.io.out.bits.peek().litValue.toInt)
    } else {
      None
    }
  }

  private def sourceTag(idx: Int, token: Int): Int = (((idx + 1) << 8) | (token & 0xff)) & 0xffff

  it should "pass through a single input and source payload from inDelay" in {
    simulate(new AtomicArbiter(UInt(DataWidth.W), 1)) { dut =>
      clearInputs(dut)

      driveInput(dut, idx = 0, valid = true, bits = 0x12, delayed = 0x34)
      dut.io.out.valid.expect(false.B)

      dut.clock.step()
      // Keep inDelay stable until the chosen entry moves from s1 to s2.
      driveInput(dut, idx = 0, valid = false, bits = 0x56, delayed = 0x34)
      dut.io.out.valid.expect(false.B)

      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.expect(lit(0x34))

      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "round-robin between two valid inputs" in {
    simulate(new AtomicArbiter(UInt(DataWidth.W), 4)) { dut =>
      clearInputs(dut)

      val d0 = sourceTag(0, 0x11)
      val d2 = sourceTag(2, 0x22)
      driveInput(dut, idx = 0, valid = true, bits = 0x01, delayed = d0)
      driveInput(dut, idx = 1, valid = false, bits = 0x00, delayed = 0x00)
      driveInput(dut, idx = 2, valid = true, bits = 0x02, delayed = d2)
      driveInput(dut, idx = 3, valid = false, bits = 0x00, delayed = 0x00)

      var outputs = Vector.empty[Int]
      while (outputs.size < 6) {
        outValue(dut).foreach(v => outputs :+= v)
        dut.clock.step()
      }

      assert(outputs.toSet == Set(d0, d2), s"unexpected output sources: $outputs")
      assert(outputs.sliding(2).forall {
        case Seq(a, b) => a != b
        case _         => true
      }, s"expected alternating outputs, got $outputs")
      assert(outputs(0) == outputs(2) && outputs(1) == outputs(3),
        s"expected stable RR alternation after pipeline fill, got $outputs")
    }
  }

  it should "pulse output for one cycle when the sink remains ready" in {
    simulate(new AtomicArbiter(UInt(DataWidth.W), 4)) { dut =>
      clearInputs(dut)

      val heldValue = sourceTag(3, 0x5a)
      driveInput(dut, idx = 3, valid = true, bits = 0x33, delayed = heldValue)
      dut.clock.step()

      // Keep inDelay stable until the selected payload is captured into s2.
      driveInput(dut, idx = 3, valid = false, bits = 0x44, delayed = heldValue)
      dut.clock.step()

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.expect(lit(heldValue))

      // The new contract requires the sink to be ready whenever valid is high,
      // so the output is only a one-cycle pulse instead of a backpressure-held beat.
      dut.io.out.ready.expect(true.B)
      dut.clock.step()

      dut.io.out.valid.expect(false.B)
    }
  }

  it should "require out.ready to stay high whenever out.valid is asserted" in {
    val thrown = intercept[Exception] {
      simulate(new AtomicArbiter(UInt(DataWidth.W), 4)) { dut =>
        clearInputs(dut)

        val value = sourceTag(1, 0x77)
        driveInput(dut, idx = 1, valid = true, bits = 0x12, delayed = value)
        dut.clock.step()

        // Keep issuing one more chosen entry so the pipeline reaches a state
        // where out.valid is already high when ready is dropped.
        driveInput(dut, idx = 1, valid = true, bits = 0x34, delayed = value)
        dut.clock.step()

        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.expect(lit(value))
        dut.io.out.ready.poke(false.B)
        dut.clock.step()
      }
    }
    assert(thrown.getMessage != null)
  }

  it should "remain idle when no input is valid" in {
    simulate(new AtomicArbiter(UInt(DataWidth.W), 4)) { dut =>
      clearInputs(dut)

      for (_ <- 0 until 6) {
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "provide basic fairness across all requesters" in {
    simulate(new AtomicArbiter(UInt(DataWidth.W), 4)) { dut =>
      clearInputs(dut)

      val tags = (0 until 4).map(i => sourceTag(i, 0x40 + i))
      for (i <- 0 until 4) {
        driveInput(dut, idx = i, valid = true, bits = 0x10 + i, delayed = tags(i))
      }

      var outputs = Vector.empty[Int]
      while (outputs.size < 8) {
        outValue(dut).foreach(v => outputs :+= v)
        dut.clock.step()
      }

      val firstRound = outputs.take(4)
      val secondRound = outputs.slice(4, 8)
      assert(firstRound.toSet == tags.toSet, s"first round should cover all inputs, got $outputs")
      assert(firstRound.distinct.size == 4, s"first round should not repeat before full rotation, got $outputs")
      assert(secondRound == firstRound, s"expected repeated RR order under constant load, got $outputs")
    }
  }

  it should "match a lightweight randomized pipeline scoreboard" in {
    simulate(new AtomicArbiter(UInt(DataWidth.W), 4)) { dut =>
      val rng = new Random(7)
      clearInputs(dut)
      dut.clock.step(3)

      var s1Chosen: Option[Int] = None
      var s2Payload: Option[Int] = None

      def setRandomInputs(): (Vector[Boolean], Vector[Int]) = {
        val valids = Vector.fill(4)(rng.nextInt(100) < 60)
        val delays = Vector.tabulate(4)(i => sourceTag(i, rng.nextInt(256)))
        for (i <- 0 until 4) {
          val bits = (delays(i) ^ 0x55aa) & 0xffff
          driveInput(dut, i, valids(i), bits, delays(i))
        }
        (valids, delays)
      }

      for (_ <- 0 until 160) {
        dut.io.out.ready.poke(true.B)
        val (valids, delays) = setRandomInputs()

        s2Payload match {
          case Some(expected) =>
            dut.io.out.valid.expect(true.B)
            dut.io.out.bits.expect(lit(expected))
          case None =>
            dut.io.out.valid.expect(false.B)
        }

        val readyVec = (0 until 4).map(i => dut.io.in(i).ready.peek().litToBoolean)
        val chosenCandidates = readyVec.zip(valids).zipWithIndex.collect {
          case ((true, true), idx) => idx
        }
        assert(chosenCandidates.size <= 1, s"more than one input ready in atomic arbiter: $chosenCandidates")

        val nextS2 = s1Chosen.map(delays)
        val nextS1 = chosenCandidates.headOption

        dut.clock.step()
        s1Chosen = nextS1
        s2Payload = nextS2
      }

      dut.io.out.ready.poke(true.B)
      dut.io.in.zipWithIndex.foreach { case (port, idx) =>
        port.valid.poke(false.B)
        port.bits.poke(0.U(DataWidth.W))
        dut.io.inDelay(idx).poke(0.U(DataWidth.W))
      }

      while (s1Chosen.nonEmpty || s2Payload.nonEmpty) {
        s2Payload match {
          case Some(expected) =>
            dut.io.out.valid.expect(true.B)
            dut.io.out.bits.expect(lit(expected))
          case None =>
            dut.io.out.valid.expect(false.B)
        }

        val nextS2 = s1Chosen.map(_ => 0)
        val nextS1 = Option.empty[Int]

        dut.clock.step()
        s1Chosen = nextS1
        s2Payload = nextS2
      }

      dut.io.out.valid.expect(false.B)
    }
  }
}
