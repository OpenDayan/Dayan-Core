package rvtng.res

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.{RVTNGTopConfig, TensorInst}
import rvtng.utils.RVTIntHandler

/** 核级资源指令回归；本地四单元链和跨核共享链与 cmodel 的资源测试使用相同操作序列。 */
class ResourceIntegrationSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "Resource integration in RVTNGTop"

  private def initialize(dut: ResourceIntegrationHarness): Unit = {
    for (i <- dut.io.instReq.indices) {
      dut.io.instReq(i).valid.poke(false.B)
      dut.io.instReq(i).bits.poke(0.U.asTypeOf(new TensorInst))
      dut.io.instResp(i).ready.poke(false.B)
      dut.io.clear(i).poke(false.B)
      dut.io.reqEnable(i).poke(true.B)
      dut.io.respEnable(i).poke(true.B)
    }
    dut.clock.step(2)
  }

  private def until(dut: ResourceIntegrationHarness, clue: String)(condition: => Boolean): Unit = {
    var cycles = 0
    while (!condition && cycles < 1000) {
      dut.clock.step()
      cycles += 1
    }
    assert(condition, clue)
  }

  private def send(dut: ResourceIntegrationHarness, core: Int, address: Int,
    value: BigInt = 0, read: Boolean = false, unit: Int = 0): Unit = {
    val req = dut.io.instReq(core)
    req.bits.instWord.poke(((BigInt(unit) << 23) | (BigInt(address) << 13) |
      (BigInt(if (read) 1 else 0) << 12) | (BigInt(7) << 7) | 0x0b).U)
    req.bits.rdData.poke(value.U)
    req.valid.poke(true.B)
    until(dut, s"core $core CSR $address request timed out")(req.ready.peek().litToBoolean)
    dut.clock.step()
    req.valid.poke(false.B)
  }

  private def read(dut: ResourceIntegrationHarness, core: Int, address: Int, unit: Int = 0): BigInt = {
    send(dut, core, address, read = true, unit = unit)
    val resp = dut.io.instResp(core)
    until(dut, s"core $core CSR $address response timed out")(resp.valid.peek().litToBoolean)
    resp.bits.rd.expect(7.U)
    val value = resp.bits.data.peek().litValue
    // 响应背压期间保持数据，并确保恢复后每个读操作只返回一次。
    dut.clock.step(3)
    resp.valid.expect(true.B)
    resp.bits.data.expect(value.U)
    resp.ready.poke(true.B)
    dut.clock.step()
    resp.ready.poke(false.B)
    value
  }

  private def waitFor(dut: ResourceIntegrationHarness, core: Int,
    free: BigInt, ready: BigInt, token: BigInt): Unit = {
    send(dut, core, ResourceTcsr.waitFree, free)
    send(dut, core, ResourceTcsr.waitReady, ready)
    send(dut, core, ResourceTcsr.waitToken, token)
  }

  private def pop(dut: ResourceIntegrationHarness, core: Int, expected: BigInt, role: Int = 0): Unit = {
    var value = read(dut, core, 0)
    var attempts = 0
    while (value == 0 && expected != 0 && attempts < 100) {
      value = read(dut, core, 0)
      attempts += 1
    }
    assert(value == expected, s"core $core token $value != $expected")
    assert(read(dut, core, ResourceTcsr.tokenExt) == role)
  }

  it should "route all four unit completions and preserve CSR and token semantics" in {
    simulate(new ResourceIntegrationHarness(Seq(RVTNGTopConfig()))) { dut =>
      initialize(dut)
      assert(read(dut, 0, ResourceTcsr.context) == 0x200400)
      assert(read(dut, 0, ResourceTcsr.waitPhase) == 0)
      val allPhases = (BigInt(1) << 64) - 1
      send(dut, 0, ResourceTcsr.waitPhase, allPhases)
      assert(read(dut, 0, ResourceTcsr.waitPhase) == allPhases)
      send(dut, 0, ResourceTcsr.waitQos, 0xff)
      assert(read(dut, 0, ResourceTcsr.waitQos) == 7)
      waitFor(dut, 0, 1, 0, 0x100)
      pop(dut, 0, 0x100)
      assert(read(dut, 0, ResourceTcsr.waitFree) == 0)
      assert(read(dut, 0, ResourceTcsr.waitQos) == 0)
      assert(read(dut, 0, ResourceTcsr.waitPhase) == 0)

      // LSU -> MAT -> VEC -> MACRO 逐级消费前驱；每个普通 Produce 标记也经过真实完成出口。
      for (unit <- 1 to 4) {
        if (unit > 1) {
          waitFor(dut, 0, BigInt(1) << (unit - 1), BigInt(1) << (unit - 2), 0x100 + unit)
          pop(dut, 0, 0x100 + unit)
          send(dut, 0, ResourceTcsr.consumeReady, BigInt(1) << (unit - 2))
        }
        send(dut, 0, ResourceTcsr.produce + unit, 0x100 | (unit - 1))
        assert(read(dut, 0, ResourceTcsr.consumeReady) == 0)
        assert(read(dut, 0, ResourceTcsr.produce + unit) == 0)
        waitFor(dut, 0, 0, BigInt(1) << (unit - 1), 0x110 + unit)
        pop(dut, 0, 0x110 + unit)
        assert(read(dut, 0, 0) == 0, "Resource Produce must not create an extra token")
        send(dut, 0, unit, 0x120 + unit)
        pop(dut, 0, 0x120 + unit)
      }
      send(dut, 0, ResourceTcsr.consumeReady, 8)
      send(dut, 0, ResourceTcsr.produce + 4, 0xff)
      waitFor(dut, 0, 8, 0, 0x130)
      pop(dut, 0, 0x130)
      send(dut, 0, ResourceTcsr.waitPhase, 8)
      waitFor(dut, 0, 0, 8, 0x131)
      assert(read(dut, 0, ResourceTcsr.waitPhase) == 0)
      assert(read(dut, 0, 0) == 0)
      send(dut, 0, ResourceTcsr.produce + 4, 0x103)
      pop(dut, 0, 0x131)
      send(dut, 0, ResourceTcsr.localClear, 0xffffffffL)
      waitFor(dut, 0, 1, 1, 0)
      dut.clock.step(20)
      // Produce/Bar[0] 写入不能弹出零值 token，TOKEN_EXT 直到真正读取才变化。
      send(dut, 0, 0, 0xdead)
      assert(read(dut, 0, ResourceTcsr.tokenExt) == 0)
      pop(dut, 0, 0, role = 1)
      assert(read(dut, 0, 0) == 0)
      assert(read(dut, 0, ResourceTcsr.tokenExt) == 1)
      dut.io.instResp(0).valid.expect(false.B)
      dut.io.interrupt(0).expect(false.B)

      // 非法 Context2 不覆盖窗口；非法 Produce 不转发完成，后续合法 Produce 仍准确匹配。
      send(dut, 0, ResourceTcsr.context, 31 | (2 << 5))
      assert(read(dut, 0, ResourceTcsr.context) == 0x200400)
      send(dut, 0, ResourceTcsr.produce + 1, 0x10100)
      send(dut, 0, ResourceTcsr.produce + 1, 0x100)
      waitFor(dut, 0, 0, 1, 0x140)
      pop(dut, 0, 0x140)
      assert(read(dut, 0, RVTIntHandler.InterruptCountAddress, RVTIntHandler.UnitId) == 2)
      assert(read(dut, 0, RVTIntHandler.EarliestBaseAddress, RVTIntHandler.UnitId) ==
        (BigInt(dut.resourceErrorIds.head) << 32 | ResourceTcsr.context))
      // 输出已 READY，再次发布在异步完成时失败，错误地址仍必须指向 Resource Produce。
      send(dut, 0, ResourceTcsr.produce + 1, 0x100)
      assert(read(dut, 0, 1) == 0)
      assert(read(dut, 0, RVTIntHandler.InterruptCountAddress, RVTIntHandler.UnitId) == 3)
      assert(read(dut, 0, RVTIntHandler.EarliestBaseAddress + 2, RVTIntHandler.UnitId) ==
        (BigInt(dut.resourceErrorIds.head) << 32 | (ResourceTcsr.produce + 1)))
    }
  }

  it should "arbitrate two real cores and hold mixed local updates until a shared response" in {
    val config = RVTNGTopConfig(enableMat = false, enableVec = false, enableMacro = false)
    simulate(new ResourceIntegrationHarness(Seq.fill(2)(config))) { dut =>
      initialize(dut)
      val shared = BigInt(1) << 32
      // A 预留 Shared[0]，B 对同一资源的申请保留到最后一个消费者完成才可重试成功。
      waitFor(dut, 0, shared, 0, 0x200)
      pop(dut, 0, 0x200)
      waitFor(dut, 1, shared, 0, 0x201)
      until(dut, "contention must fail the first Try-Alloc")(dut.io.allocationFailures(1).peek().litValue > 0)
      assert(read(dut, 1, 0) == 0)
      send(dut, 0, ResourceTcsr.produce + 1, 0x120)
      waitFor(dut, 1, 0, shared, 0x202)
      pop(dut, 1, 0x202)
      waitFor(dut, 1, 1, shared, 0x203)
      pop(dut, 1, 0x203)
      send(dut, 1, ResourceTcsr.consumeReady, shared)
      send(dut, 1, ResourceTcsr.produce + 1, 0x100)
      pop(dut, 1, 0x201)

      // 人为延迟 Global 响应，本地输出 token 和年轻的无依赖 Wait 都必须等待解锁。
      dut.io.respEnable(0).poke(false.B)
      waitFor(dut, 0, (shared << 1) | 2, 0, 0x210)
      until(dut, "shared Try-Alloc request missing")(dut.io.sharedReq(0).valid.peek().litToBoolean)
      dut.io.sharedReq(0).bits.op.expect(ResourceOp.tryAlloc)
      assert(read(dut, 0, 0) == 0)
      send(dut, 0, ResourceTcsr.waitToken, 0x211)
      dut.clock.step(10)
      dut.io.respEnable(0).poke(true.B)
      pop(dut, 0, 0x210)
      pop(dut, 0, 0x211)
      dut.io.interrupt.foreach(_.expect(false.B))

      // 不弹出任何 token，先预留全部 32 项 Local Resource。发布最后一项必须成功，
      // 若出口不足 32 项，最后一个 Wait 尚未发射，Produce 会因输出仍 FREE 而报错。
      send(dut, 0, ResourceTcsr.localClear, 0xffffffffL)
      for (index <- 0 until 32) waitFor(dut, 0, BigInt(1) << index, 0, 0x400 + index)
      dut.clock.step(100)
      send(dut, 0, ResourceTcsr.produce + 1, 0x11f)
      assert(read(dut, 0, 1) == 0)
      assert(read(dut, 0, RVTIntHandler.InterruptCountAddress, RVTIntHandler.UnitId) == 0)
      send(dut, 0, ResourceTcsr.localClear, 0xffffffffL)
      until(dut, "initialization must reject unpopped resource tokens")(dut.io.interrupt(0).peek().litToBoolean)
      assert(read(dut, 0, RVTIntHandler.InterruptCountAddress, RVTIntHandler.UnitId) == 1)
      for (index <- 0 until 32) pop(dut, 0, 0x400 + index)
    }
  }

  it should "keep resource CSRs usable with all execution units disabled" in {
    val config = RVTNGTopConfig(enableMat = false, enableLSU = false, enableVec = false, enableMacro = false)
    simulate(new ResourceIntegrationHarness(Seq(config))) { dut =>
      initialize(dut)
      send(dut, 0, ResourceTcsr.waitPhase, BigInt(1) << 63)
      assert(read(dut, 0, ResourceTcsr.waitPhase) == (BigInt(1) << 63))
      waitFor(dut, 0, 1, 0, 0x300)
      pop(dut, 0, 0x300)
      assert(read(dut, 0, ResourceTcsr.waitPhase) == 0)
      send(dut, 0, ResourceTcsr.produce + 1, 0x100)
      assert(read(dut, 0, ResourceTcsr.produce + 1) == 0)
      assert(read(dut, 0, RVTIntHandler.InterruptCountAddress, RVTIntHandler.UnitId) == 2)
      send(dut, 0, ResourceTcsr.localClear, 0xffffffffL)
      waitFor(dut, 0, 1, 0, 0x301)
      pop(dut, 0, 0x301)
    }
  }
}
