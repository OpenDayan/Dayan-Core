package rvtng.res

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

class ResourceTableSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "ResourceTable"

  it should "consume only at completion and reject a whole invalid transaction" in {
    simulate(new ResourceTable) { dut =>
      dut.io.clear.poke(0.U)
      dut.io.commit.poke(false.B)
      dut.io.command.op.poke(ResourceOp.snapshot)
      dut.io.command.ready.poke(0.U)
      dut.io.command.free.poke(0.U)
      dut.io.command.publish.poke(0.U)
      dut.io.command.consumers.poke(0.U)
      dut.io.command.phase.poke(false.B)

      def commit(): Unit = {
        dut.io.result.success.expect(true.B)
        dut.io.commit.poke(true.B)
        dut.clock.step()
        dut.io.commit.poke(false.B)
      }
      def produce(consume: BigInt, output: BigInt, count: Int): Unit = {
        dut.io.command.op.poke(ResourceOp.produce)
        dut.io.command.ready.poke(consume.U)
        dut.io.command.free.poke(0.U)
        dut.io.command.publish.poke(output.U)
        dut.io.command.consumers.poke(count.U)
      }

      dut.io.command.op.poke(ResourceOp.tryAlloc)
      dut.io.command.free.poke(3.U)
      commit()
      dut.io.state.busy.expect(3.U)
      dut.io.state.phase.expect(0.U)
      produce(0, 1, 2)
      commit()
      dut.io.state.valid.expect(1.U)
      dut.io.state.busy.expect(2.U)

      dut.io.command.op.poke(ResourceOp.tryAlloc)
      dut.io.command.ready.poke(1.U)
      dut.io.command.publish.poke(0.U)
      dut.io.command.consumers.poke(0.U)
      commit()
      commit()

      produce(9, 2, 1)
      dut.io.result.error.expect(true.B)
      dut.io.result.state.valid.expect(1.U)
      dut.io.result.state.busy.expect(2.U)
      dut.clock.step()
      produce(1, 2, 0)
      dut.io.result.error.expect(true.B)
      produce(1, 2, 1)
      commit()
      dut.io.state.valid.expect(3.U)
      dut.io.state.busy.expect(0.U)
      produce(1, 0, 0)
      commit()
      dut.io.state.valid.expect(2.U)
      dut.io.state.phase.expect(1.U)
      produce(3, 0, 0)
      dut.io.result.error.expect(true.B)
      dut.io.result.state.valid.expect(2.U)
      produce(2, 0, 0)
      commit()
      dut.io.state.valid.expect(0.U)
      dut.io.state.phase.expect(3.U)

      // 覆盖完整的 8 位消费计数范围，并检查最后一次消费确实释放资源。
      dut.io.command.op.poke(ResourceOp.tryAlloc)
      dut.io.command.ready.poke(0.U)
      dut.io.command.free.poke(1.U)
      commit()
      dut.io.state.phase.expect(3.U)
      produce(0, 1, 255)
      commit()
      produce(1, 0, 0)
      for (_ <- 0 until 254) {
        commit()
        dut.io.state.valid.expect(1.U)
      }
      commit()
      dut.io.state.valid.expect(0.U)
      dut.io.state.phase.expect(2.U)
      dut.io.result.error.expect(true.B)
    }
  }

  it should "elect one producer per phase and defer next-generation candidates" in {
    simulate(new ResourceTable) { dut =>
      dut.io.clear.poke(0.U)
      dut.io.commit.poke(false.B)
      dut.io.command.op.poke(ResourceOp.tryAlloc)
      dut.io.command.ready.poke(1.U)
      dut.io.command.free.poke(1.U)
      dut.io.command.publish.poke(0.U)
      dut.io.command.consumers.poke(0.U)
      dut.io.command.phase.poke(false.B)

      def commit(): Unit = {
        dut.io.result.success.expect(true.B)
        dut.io.commit.poke(true.B)
        dut.clock.step()
        dut.io.commit.poke(false.B)
      }
      dut.io.result.role.expect(ResourceRole.producer)
      commit()
      dut.io.state.phase.expect(0.U)
      dut.io.result.success.expect(false.B)
      dut.io.result.error.expect(false.B)

      dut.io.command.op.poke(ResourceOp.produce)
      dut.io.command.ready.poke(0.U)
      dut.io.command.free.poke(0.U)
      dut.io.command.publish.poke(1.U)
      dut.io.command.consumers.poke(1.U)
      commit()
      dut.io.command.op.poke(ResourceOp.tryAlloc)
      dut.io.command.ready.poke(1.U)
      dut.io.command.free.poke(1.U)
      dut.io.command.publish.poke(0.U)
      dut.io.command.consumers.poke(0.U)
      dut.io.result.role.expect(ResourceRole.consumer)
      commit()
      dut.io.state.valid.expect(1.U)
      dut.io.state.phase.expect(0.U)
      dut.io.command.phase.poke(true.B)
      dut.io.result.success.expect(false.B)
      dut.io.command.op.poke(ResourceOp.produce)
      dut.io.command.free.poke(0.U)
      commit()
      dut.io.state.phase.expect(1.U)
      dut.io.command.op.poke(ResourceOp.tryAlloc)
      dut.io.command.free.poke(1.U)
      dut.io.command.phase.poke(false.B)
      dut.io.result.success.expect(false.B)
      dut.io.command.phase.poke(true.B)
      dut.io.result.role.expect(ResourceRole.producer)
      commit()
      dut.io.state.phase.expect(1.U)

      dut.io.command.ready.poke(3.U)
      dut.io.command.free.poke(3.U)
      dut.io.result.error.expect(true.B)
      dut.io.result.state.busy.expect(1.U)
    }
  }

}
