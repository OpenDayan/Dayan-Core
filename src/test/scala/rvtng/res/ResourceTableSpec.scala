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
      dut.io.command.phase.poke(0.U)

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
      dut.io.command.phase.poke(0.U)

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
      dut.io.command.phase.poke(1.U)
      dut.io.result.success.expect(false.B)
      dut.io.command.op.poke(ResourceOp.produce)
      dut.io.command.free.poke(0.U)
      commit()
      dut.io.state.phase.expect(1.U)
      dut.io.command.op.poke(ResourceOp.tryAlloc)
      dut.io.command.free.poke(1.U)
      dut.io.command.phase.poke(0.U)
      dut.io.result.success.expect(false.B)
      dut.io.command.phase.poke(1.U)
      dut.io.result.role.expect(ResourceRole.producer)
      commit()
      dut.io.state.phase.expect(1.U)

      dut.io.command.ready.poke(3.U)
      dut.io.command.free.poke(3.U)
      dut.io.result.error.expect(true.B)
      dut.io.result.state.busy.expect(1.U)
    }
  }

  it should "match each READY input phase and ignore phases outside the input mask" in {
    simulate(new ResourceTable) { dut =>
      dut.io.clear.poke(0.U)
      dut.io.commit.poke(false.B)
      val high = BigInt(1) << 31
      def command(op: ResourceOp.Type, ready: BigInt = 0, free: BigInt = 0,
        publish: BigInt = 0, count: Int = 0, phase: BigInt = 0): Unit = {
        dut.io.command.op.poke(op)
        dut.io.command.ready.poke(ready.U)
        dut.io.command.free.poke(free.U)
        dut.io.command.publish.poke(publish.U)
        dut.io.command.consumers.poke(count.U)
        dut.io.command.phase.poke(phase.U)
      }
      def commit(): Unit = {
        dut.io.result.success.expect(true.B)
        dut.io.commit.poke(true.B)
        dut.clock.step()
        dut.io.commit.poke(false.B)
      }
      command(ResourceOp.tryAlloc, free = high | 1)
      commit()
      command(ResourceOp.produce, publish = high, count = 1)
      commit()
      command(ResourceOp.produce, ready = high)
      commit()
      dut.io.state.phase.expect(high.U)
      command(ResourceOp.tryAlloc, free = high)
      commit()
      command(ResourceOp.produce, publish = high, count = 1)
      commit()
      command(ResourceOp.produce, publish = 1, count = 1)
      commit()

      // Mismatched inputs must not reserve any of the otherwise FREE outputs.
      for (phase <- Seq(BigInt(0), high | 1)) {
        command(ResourceOp.tryAlloc, ready = high | 1, free = 2, phase = phase)
        dut.io.result.success.expect(false.B)
        dut.io.result.error.expect(false.B)
        dut.io.result.state.busy.expect(0.U)
        dut.io.result.state.valid.expect((high | 1).U)
      }
      command(ResourceOp.tryAlloc, ready = high | 1, free = 2, phase = high | 2 | 4)
      commit()
      command(ResourceOp.tryAlloc, ready = high | 1, phase = high)
      commit()
      // The elected resource and its ordinary inputs have independent phases.
      command(ResourceOp.tryAlloc, ready = high | 1, free = high, phase = high | 1)
      dut.io.result.success.expect(false.B)
      command(ResourceOp.tryAlloc, ready = high | 1, free = high, phase = high)
      dut.io.result.role.expect(ResourceRole.consumer)
      commit()
      command(ResourceOp.produce, ready = high | 1)
      commit()
      dut.io.state.valid.expect(0.U)
      dut.io.state.phase.expect(1.U)
    }
  }

  it should "reject multiple election bits across every pair of physical resources" in {
    simulate(new ResourceTable) { dut =>
      dut.io.clear.poke(0.U)
      dut.io.commit.poke(false.B)
      dut.io.command.op.poke(ResourceOp.tryAlloc)
      dut.io.command.publish.poke(0.U)
      dut.io.command.consumers.poke(0.U)
      dut.io.command.phase.poke(0.U)
      for (a <- 0 until 32; b <- a until 32) {
        val mask = (BigInt(1) << a) | (BigInt(1) << b)
        dut.io.command.ready.poke(mask.U)
        dut.io.command.free.poke(mask.U)
        dut.io.result.error.expect((a != b).B)
        dut.io.result.success.expect((a == b).B)
        dut.io.result.state.busy.expect((if (a == b) mask else BigInt(0)).U)
      }
    }
  }

}
