package rvtng.uram

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

class SparseMemSyncBarSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "SparseMemSyncBar"

  private val params = SparseMemParms()
  private val channel = SparseMemChannelParms(
    laneCount = 32, addressBits = 16, idWidth = 4, fifoSize = 16)

  for (stalled <- Seq(false, true)) {
    it should (if (stalled) "preserve lane groups under independent Bank stalls"
      else "issue a group per Bank per cycle across vector boundaries") in {
      simulate(new SparseMemSyncBar(params, channel, 1, 1, 32)) { dut =>
        val requestCount = 12
        val activeBanks = 4
        val received = Array.fill(activeBanks)(0)
        val lastFire = Array.fill(activeBanks)(-1)
        dut.io.reqIn.valid.poke(false.B)
        dut.io.respOut.ready.poke(false.B)
        for (bank <- 0 until params.bankCount) {
          dut.io.reqOut(bank).ready.poke(false.B)
          dut.io.respIn(bank).valid.poke(false.B)
          dut.io.respIn(bank).bits.source.poke(1.U)
          dut.io.respIn(bank).bits.data.poke(0.U)
          dut.io.respIn(bank).bits.laneMask.poke(0.U)
          dut.io.respIn(bank).bits.hasData.poke(false.B)
        }
        dut.clock.step(5)

        // Four vectors with eight stores per Bank, then four merged loads and
        // four merged binary adds. All fit in the channel's reserved credits.
        var sent = 0
        var cycle = 0
        val groupsPerBank = 4 * 8 + 4 + 4
        while (received.exists(_ < groupsPerBank)) {
          dut.io.reqIn.valid.poke((sent < requestCount).B)
          dut.io.reqIn.bits.id.poke(sent.U)
          dut.io.reqIn.bits.baseAddress.poke(0.U)
          dut.io.reqIn.bits.op.poke(
            if (sent < 4) SparseMemOp.store
            else if (sent < 8) SparseMemOp.load
            else SparseMemOp.atomic)
          dut.io.reqIn.bits.atomicOp.poke(SparseMemAtomicOp.add)
          for (lane <- 0 until channel.laneCount) {
            val row = if (sent < 4) lane / activeBanks else sent
            dut.io.reqIn.bits.lanes(lane).valid.poke(true.B)
            dut.io.reqIn.bits.lanes(lane).bits.offset
              .poke(((row * params.bankCount + lane % activeBanks) * 4).U)
            dut.io.reqIn.bits.lanes(lane).bits.data.poke(
              (if (sent < 8) sent * 100 + lane else (lane / activeBanks) % 2).U)
          }
          val accepted = sent < requestCount &&
            dut.io.reqIn.ready.peek().litToBoolean

          for (bank <- 0 until params.bankCount) {
            val ready = !stalled || (cycle + bank * 3) % 11 >= 4
            val out = dut.io.reqOut(bank)
            out.ready.poke(ready.B)
            if (out.valid.peek().litToBoolean && ready) {
              assert(bank < activeBanks, s"unexpected request to Bank $bank")
              val index = received(bank)
              out.bits.source.expect(1.U)
              if (index < 32) {
                val vector = index / 8
                val row = index % 8
                val lane = row * activeBanks + bank
                out.bits.op.expect(SparseMemOp.store)
                out.bits.row.expect(row.U)
                out.bits.operand.expect((vector * 100 + lane).U)
                out.bits.laneMask.expect((BigInt(1) << lane).U)
              } else {
                val vector = index - 32 + 4
                val lanes = (bank until channel.laneCount by activeBanks)
                val mask = lanes.foldLeft(BigInt(0))((m, lane) => m.setBit(lane))
                out.bits.row.expect(vector.U)
                out.bits.laneMask.expect(mask.U)
                out.bits.op.expect(
                  if (vector < 8) SparseMemOp.load else SparseMemOp.atomic)
                if (vector >= 8) {
                  val ones = lanes.filter(lane => (lane / activeBanks) % 2 == 1)
                    .foldLeft(BigInt(0))((m, lane) => m.setBit(lane))
                  out.bits.operand.expect(ones.U)
                }
              }
              if (!stalled && lastFire(bank) >= 0) {
                assert(cycle == lastFire(bank) + 1,
                  s"Bank $bank inserted a scheduling bubble before group $index")
              }
              lastFire(bank) = cycle
              received(bank) += 1
            }
          }
          dut.clock.step()
          if (accepted) sent += 1
          cycle += 1
          assert(cycle < 300, "SparseMem Bank scheduling did not complete")
        }
        assert(sent == requestCount)
        println(s"[SparseMem scheduler] stalled=$stalled groups/Bank=$groupsPerBank cycles=$cycle")
      }
    }
  }
}
