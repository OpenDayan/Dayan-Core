package rvtng.res

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

class ResourceGlobalMgrSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "ResourceGlobalMgr"

  it should "serialize cluster allocation, reserve responses independently, and clear the table" in {
    simulate(new ResourceGlobalMgr(2)) { dut =>
      dut.io.clear.poke(0.U)
      for (client <- dut.io.clients) {
        client.req.valid.poke(true.B)
        client.req.bits.op.poke(ResourceOp.tryAlloc)
        client.req.bits.ready.poke(0.U)
        client.req.bits.free.poke(1.U)
        client.req.bits.publish.poke(0.U)
        client.req.bits.consumers.poke(0.U)
        client.req.bits.phase.poke(false.B)
        client.resp.ready.poke(false.B)
      }
      val accepted = Array.fill(2)(false)
      for (_ <- 0 until 3) {
        val fires = dut.io.clients.map(c => c.req.valid.peek().litToBoolean && c.req.ready.peek().litToBoolean)
        dut.clock.step()
        for (i <- 0 until 2 if fires(i)) {
          accepted(i) = true
          dut.io.clients(i).req.valid.poke(false.B)
        }
      }
      assert(accepted.forall(identity))
      val won = dut.io.clients.map(_.resp.bits.success.peek().litToBoolean)
      assert(won.count(identity) == 1)
      for (client <- dut.io.clients) {
        client.resp.valid.expect(true.B)
        client.resp.bits.state.busy.expect(1.U)
        client.resp.bits.error.expect(false.B)
      }

      dut.io.clients(1).resp.ready.poke(true.B)
      dut.clock.step()
      dut.io.clients(1).req.valid.poke(true.B)
      dut.io.clients(1).req.bits.free.poke(2.U)
      dut.io.clients(1).req.ready.expect(true.B)
      dut.clock.step()
      dut.io.clients(1).req.valid.poke(false.B)
      dut.io.clients(1).resp.bits.success.expect(true.B)
      dut.io.clients(1).resp.bits.state.busy.expect(3.U)
      dut.io.clients(0).resp.valid.expect(true.B)
      dut.io.clients(0).resp.bits.state.busy.expect(1.U)

      dut.io.clients(0).resp.ready.poke(true.B)
      dut.clock.step()
      // Clearing only Shared[0] leaves the second reservation intact.
      dut.io.clear.poke(1.U)
      dut.io.clients(0).req.bits.op.poke(ResourceOp.snapshot)
      dut.io.clients(0).req.valid.poke(true.B)
      for (client <- dut.io.clients) client.req.ready.expect(false.B)
      dut.clock.step()
      dut.io.clear.poke(0.U)
      dut.io.clients(0).req.ready.expect(true.B)
      dut.clock.step()
      dut.io.clients(0).req.valid.poke(false.B)
      dut.io.clients(0).resp.valid.expect(true.B)
      dut.io.clients(0).resp.bits.state.valid.expect(0.U)
      dut.io.clients(0).resp.bits.state.busy.expect(2.U)
      dut.io.clients(0).resp.bits.state.phase.expect(0.U)

      dut.io.clients(0).resp.ready.poke(true.B)
      dut.clock.step()
      dut.io.clients(0).resp.ready.poke(false.B)
      dut.io.clear.poke("hffffffff".U)
      dut.clock.step()
      dut.io.clear.poke(0.U)
    }
  }
}
