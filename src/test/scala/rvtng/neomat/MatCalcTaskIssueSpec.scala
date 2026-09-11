package rvtng.neomat

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

class MatCalcTaskIssueSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "MatCalcTaskIssue physical phase admission"

  for (m <- Seq(4, 8, 16)) {
    it should s"issue ${m}x8 sparse cohorts through command stalls and metadata backpressure" in {
      val params = MatParams(cM = m, cN = 8, sK = 2)
      simulate(new MatCalcTaskIssue(params)) { dut =>
        var cycle = 0
        var lastWritebackEnd = -100
        val drainCycles = (m / 4 - 1) * 4
        var realCount = 0
        var dummyCount = 0
        var cohortCount = 0

        def tick(valid: Boolean, slot: Int, mask: Int, writeback: Boolean,
                 metadataReady: Boolean, ready: Boolean,
                 real: Boolean = false, dummy: Boolean = false,
                 cohort: Boolean = false): Unit = {
          dut.io.calc.valid.poke(valid.B)
          dut.io.calc.bits.regC.poke(slot.U)
          dut.io.calc.bits.cSlotMask.poke(mask.U)
          dut.io.calc.bits.writeback.poke(writeback.B)
          dut.io.cohort.ready.poke(metadataReady.B)
          withClue(s"cycle=$cycle slot=$slot mask=$mask writeback=$writeback: ") {
            dut.io.calc.ready.expect(ready.B)
            assert((valid && dut.io.calc.ready.peek().litToBoolean) == real)
            dut.io.dummyWriteback.expect(dummy.B)
            dut.io.cohort.valid.expect(cohort.B)
            if (cohort) dut.io.cohort.bits.cSlotMask.expect(mask.U)
          }
          if (real) realCount += 1
          if (dummy) dummyCount += 1
          if (cohort) cohortCount += 1
          dut.clock.step()
          cycle += 1
        }

        def sendCohort(mask: Int, writeback: Boolean): Unit = {
          val slots = (0 until 4).filter(slot => (mask & (1 << slot)) != 0)
          val before = (realCount, dummyCount, cohortCount)
          // Keep a request pending at the earliest possible boundary. A
          // reduction may proceed during drain; another writeback must wait.
          while (writeback && cycle <= lastWritebackEnd + drainCycles) {
            tick(true, slots.head, mask, true, metadataReady = true, ready = false)
          }
          if (writeback) {
            // No physical phase, including a leading dummy, may start until
            // the descriptor can be accepted.
            for (_ <- 0 until 3) {
              tick(true, slots.head, mask, true, metadataReady = false, ready = false)
            }
          }

          for (phase <- 0 until 4) {
            val real = slots.contains(phase)
            val pendingSlot = slots.find(_ >= phase).getOrElse(0)
            if (real && phase > 0) {
              for (_ <- 0 until 1 + (mask + phase) % 7) {
                // Metadata backpressure after admission must not block the
                // remaining real phases; a missing command still waits.
                tick(false, phase, mask, writeback,
                  metadataReady = false, ready = true)
              }
            }
            tick(real || phase == 0, pendingSlot, mask, writeback,
              metadataReady = writeback && phase == 0, ready = real,
              real = real, dummy = !real && writeback,
              cohort = phase == 0 && writeback)
          }
          if (writeback) lastWritebackEnd = cycle - 1
          assert(realCount - before._1 == slots.size)
          assert(dummyCount - before._2 == (if (writeback) 4 - slots.size else 0))
          assert(cohortCount - before._3 == (if (writeback) 1 else 0))
        }

        tick(false, 0, 1, false, metadataReady = false, ready = true)
        for (mask <- 1 to 15) {
          // Exercise both direct writeback-to-writeback admission and ordinary
          // reductions with no metadata capacity, then a final writeback.
          sendCohort(mask, writeback = true)
          sendCohort(mask, writeback = true)
          sendCohort(mask, writeback = false)
          sendCohort(mask, writeback = true)
        }
        for (_ <- 0 until 40) {
          tick(false, 0, 1, false, metadataReady = false, ready = true)
        }
      }
    }
  }
}
