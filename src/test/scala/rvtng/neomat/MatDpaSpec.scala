package rvtng.neomat

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

class MatDpaSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "MatDpa's same-cycle operand and complete-row-block interface"

  for (m <- Seq(4, 8, 16)) {
    it should s"preserve ${m}x8 result cycles, arithmetic and metadata through mixed formats and sparse cohorts" in {
      checkShape(m, stallFinalPhase = m > 4)
    }
  }

  // Regression: S3 must wait for its token even when it is the terminal state.
  it should "wait for a stalled fourth writeback token in a 4x8 DPA" in {
    checkShape(4, stallFinalPhase = true)
  }

  private def checkShape(m: Int, stallFinalPhase: Boolean): Unit = {
    val params = MatParams(cM = m, cN = 8, sK = 2)
    val hw = params.dpa
    simulate(new MatDpa(params)) { dut =>
      case class Token(batch: Int, slot: Int, real: Boolean, writeback: Boolean) {
        def mode: Int = (batch + slot) % 6
      }
      case class Result(token: Token, rowBase: Int, last: Boolean)
      val inputs = scala.collection.mutable.Map.empty[Int, Token]
      val cohorts = scala.collection.mutable.Map.empty[Int, Int]
      val expected = scala.collection.mutable.Map.empty[Int, Result]
      var start = 4
      // Two reduction rounds per mask test clear and accumulation. The
      // final round includes long real-phase stalls, leading/trailing dummy
      // phases, minimum-spacing cohorts and wake-up after an idle interval.
      for ((mask, batch) <- (1 to 15).zipWithIndex) {
        val slots = (0 until 4).filter(slot => (mask & (1 << slot)) != 0)
        for (slot <- 0 until 4) {
          inputs(start + slot) = Token(batch, slot, slots.contains(slot), writeback = false)
        }
        val finalStart = start + 4
        cohorts(finalStart - 1) = mask
        var next = finalStart
        val times = (0 until 4).map { slot =>
          // Compare the original stimulus and a delayed final-phase stimulus.
          if (batch % 3 == 0 && slot > 0 && slots.contains(slot) &&
              (slot != 3 || stallFinalPhase)) next += 20
          val time = next
          inputs(time) = Token(batch, slot, slots.contains(slot), writeback = true)
          next += 1
          time
        }
        for (block <- 0 until hw.tileRows * 4) {
          val slot = block % 4
          val source = if (block < 4) times(slot) else times.last + block - 3
          // One wrapper capture stage, then the measured raw DPA timing.
          val cycle = source + 1 + DpaContract.resultLatency +
            (hw.tileRows - 1) * DpaContract.rowHopCycles +
            DpaContract.columnOutputOffset(hw.tileCols - 1) + 1
          if (slots.contains(slot)) {
            assert(!expected.contains(cycle))
            expected(cycle) = Result(inputs(times(slot)),
              (hw.tileRows - 1 - block / 4) * hw.bM, slot == slots.last)
          }
        }
        start = times.last + DpaContract.collectorTailCycles(hw) + 1 +
          (if (batch % 4 == 3) 40 else 0)
      }

      def dataType(mode: Int): UInt = mode match {
        case 0 => NeoMatDataType.bf16
        case 1 => NeoMatDataType.mxfp8E4M3
        case 2 => NeoMatDataType.mxfp4
        case 3 => NeoMatDataType.fp4
        case 4 => NeoMatDataType.sint4
        case 5 => (0x8000 | (0x19 << 6) | 0x18).U(NeoMatDataType.width.W)
      }
      def scale(lane: Int, group: Int, token: Token, left: Boolean): Int =
        (lane + group + token.batch + (if (left) 0 else 1)) % 3 - 1

      def storageWord(lane: Int, token: Token, left: Boolean): BigInt = {
        if (left && lane == 0) BigInt(0)
        else token.mode match {
          case 0 => BigInt(1024 + lane * 16) |
            (if (left && lane % 2 == 1) BigInt(1) << 31 else BigInt(0))
          case 1 => BigInt(0x8080)
          case 4 => BigInt("11111111", 16)
          case 5 if !left => BigInt("11111111", 16)
          case _ => BigInt("22222222", 16)
        }
      }
      def dot(row: Int, col: Int, token: Token): Double = {
        if (row == 0) 0.0
        else token.mode match {
          case 0 => 16.0 * (1024 + row * 16) * (1024 + col * 16) /
            (1024 * 1024) * (if (row % 2 == 1) -1 else 1)
          case 1 => 32.0 * math.pow(2.0,
            scale(row, 0, token, true) + scale(col, 0, token, false))
          case 2 => (0 until 4).map(group => 32.0 * math.pow(2.0,
            scale(row, group, token, true) + scale(col, group, token, false))).sum
          case _ => 128.0
        }
      }

      // Change even invalid input data/modes so pipeline bubbles cannot hide
      // accidental use of a later cycle's scale selection or control.
      for (cycle <- 0 until start + 48) {
        val token = inputs.get(cycle)
        val selected = token.getOrElse(Token(cycle % 15, 0, false, false))
        dut.io.compute.valid.poke(token.exists(_.real).B)
        dut.io.compute.bits.dataType.poke(dataType(selected.mode))
        dut.io.compute.bits.regC.poke(selected.slot.U)
        dut.io.compute.bits.clear.poke((!selected.writeback).B)
        dut.io.compute.bits.writeback.poke(selected.writeback.B)
        dut.io.dummyWriteback.poke(token.exists(t => t.writeback && !t.real).B)
        dut.io.cohort.valid.poke(cohorts.contains(cycle).B)
        dut.io.cohort.bits.cSlotMask.poke(cohorts.getOrElse(cycle, 0).U)
        if (cohorts.contains(cycle)) dut.io.cohort.ready.expect(true.B)

        for ((bytes, scales, lanes, left) <- Seq(
          (dut.io.compute.bits.aData, dut.io.compute.bits.aScale, m, true),
          (dut.io.compute.bits.bData, dut.io.compute.bits.bScale, 8, false))) {
          for (lane <- 0 until lanes) {
            val word = storageWord(lane, selected, left)
            for (byte <- 0 until 64) {
              bytes(lane * 64 + byte).poke(((word >> ((byte % 4) * 8)) & 255).U)
            }
            for (group <- 0 until 4) {
              scales(lane)(group).poke(scale(lane, group, selected, left).S)
            }
          }
        }

        val want = expected.get(cycle)
        assert(dut.io.result.valid.peek().litToBoolean == want.nonEmpty,
          s"${m}x8 result timing/dummy filtering mismatch at cycle $cycle: $want")
        want.foreach { result =>
          dut.io.result.bits.rowBase.expect(result.rowBase.U)
          dut.io.result.bits.cSlot.expect(result.token.slot.U)
          dut.io.result.bits.lastInGroup.expect(result.last.B)
          for (r <- 0 until 4; c <- 0 until 8) {
            val value = dut.io.result.bits.data(r)(c)
            val exp = value.exp.peekValue().asBigInt.toInt
            val frac = value.frac.peekValue().asBigInt
            val actual = frac.toDouble * math.pow(2.0, exp - (params.wF - 1))
            val expectedValue = 2.0 * dot(result.rowBase + r, c, result.token)
            assert(actual == expectedValue,
              s"cycle=$cycle row=${result.rowBase + r} col=$c token=${result.token}: " +
                s"expected=$expectedValue actual=$actual")
            if (expectedValue == 0.0) value.exp.expect((-(1 << (params.wE - 1))).S)
          }
        }
        dut.clock.step()
      }
    }
  }
}
