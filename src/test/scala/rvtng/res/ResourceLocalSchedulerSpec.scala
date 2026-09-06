package rvtng.res

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec
import scala.collection.mutable.ArrayBuffer

class ResourceLocalSchedulerSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "ResourceLocalScheduler"

  private class Driver(dut: ResourceClusterHarness) {
    val tokens = Array.fill(2)(ArrayBuffer.empty[(BigInt, Int)])
    val errors = Array.fill(2)(0)
    for (i <- 0 until 2) {
      dut.io.instReq(i).valid.poke(false.B)
      dut.io.instReq(i).bits.instWord.poke(0.U)
      dut.io.instReq(i).bits.rdData.poke(0.U)
      dut.io.instReq(i).bits.rs1Data.poke(0.U)
      dut.io.instReq(i).bits.rs2Data.poke(0.U)
      dut.io.instResp(i).ready.poke(false.B)
      dut.io.token(i).ready.poke(true.B)
      dut.io.clear(i).poke(false.B)
      dut.io.sharedReqEnable(i).poke(true.B)
      dut.io.sharedRespEnable(i).poke(true.B)
      for (u <- 0 until 2) {
        dut.io.issue(i)(u).poke(false.B)
        dut.io.commit(i)(u).poke(false.B)
      }
    }

    def step(n: Int = 1): Unit = for (_ <- 0 until n) {
      for (i <- 0 until 2) {
        if (dut.io.token(i).valid.peek().litToBoolean && dut.io.token(i).ready.peek().litToBoolean)
          tokens(i) += ((dut.io.token(i).bits.token.peek().litValue, dut.io.token(i).bits.role.peek().litValue.toInt))
        if (dut.io.error(i).peek().litToBoolean) errors(i) += 1
      }
      dut.clock.step()
    }

    def until(label: String)(done: => Boolean): Unit = {
      var cycles = 0
      while (!done && cycles < 1000) { step(); cycles += 1 }
      assert(done, s"Timed out waiting for $label")
    }

    def request(core: Int, addr: Int, data: BigInt, read: Boolean = false): Unit = {
      dut.io.instReq(core).bits.instWord.poke(((addr << 13) | (if (read) 0x1000 else 0) | 0x8b).U)
      dut.io.instReq(core).bits.rdData.poke(data.U)
      dut.io.instReq(core).valid.poke(true.B)
      until("CSR acceptance") { dut.io.instReq(core).ready.peek().litToBoolean }
      step()
      dut.io.instReq(core).valid.poke(false.B)
    }

    def read(core: Int, addr: Int): BigInt = {
      request(core, addr, 0, read = true)
      until("CSR response") { dut.io.instResp(core).valid.peek().litToBoolean }
      dut.io.instResp(core).bits.rd.expect(1.U)
      val result = dut.io.instResp(core).bits.data.peek().litValue
      dut.io.instResp(core).ready.poke(true.B)
      step()
      dut.io.instResp(core).ready.poke(false.B)
      result
    }

    def context(core: Int, base: Int = 0, count: Int = 32, sharedBase: Int = 0, sharedCount: Int = 32): Unit =
      request(core, ResourceTcsr.context, base | (count << 5) | (sharedBase << 11) | (sharedCount << 16))

    def waitFor(core: Int, token: Int, ready: BigInt = 0, free: BigInt = 0, qos: Int = 0): Unit = {
      request(core, ResourceTcsr.waitReady, ready)
      request(core, ResourceTcsr.waitFree, free)
      request(core, ResourceTcsr.waitQos, qos & 7)
      request(core, ResourceTcsr.waitToken, token)
    }

    def produce(core: Int, output: Int, count: Int, consume: BigInt = 0, unit: Int = 1): Unit = {
      request(core, ResourceTcsr.consumeReady, consume)
      request(core, ResourceTcsr.produce + unit, output | (count << 8))
    }

    def token(core: Int, value: Int, role: Int = 0): Unit =
      until(s"token $value with role $role on core $core") { tokens(core).contains((BigInt(value), role)) }

    def fillTokens(core: Int): Unit = {
      dut.io.token(core).ready.poke(false.B)
      waitFor(core, 900)
      waitFor(core, 901)
      step(8)
    }
  }

  it should "snapshot Context2 and consume masks until the addressed unit completes" in {
    simulate(new ResourceClusterHarness) { dut =>
      val d = new Driver(dut)
      d.context(0, base = 4, count = 4)
      d.waitFor(0, 100, free = 1)
      d.token(0, 100)
      dut.io.issue(0)(0).poke(true.B)
      d.step()
      dut.io.issue(0)(0).poke(false.B)
      d.produce(0, output = 0, count = 2)
      assert(d.read(0, ResourceTcsr.produce + 1) == 0)
      d.context(0, base = 8, count = 4)
      d.waitFor(0, 200, ready = 1)
      d.context(0, base = 4, count = 4)
      d.waitFor(0, 201, ready = 1)
      d.step(8)
      assert(d.tokens(0).map(_._1).toSeq == Seq(BigInt(100)))

      dut.io.commit(0)(0).poke(true.B)
      d.step()
      dut.io.commit(0)(0).poke(false.B)
      d.token(0, 201)
      assert(!d.tokens(0).exists(_._1 == 200))
      d.waitFor(0, 202, free = 1)
      dut.io.issue(0)(1).poke(true.B)
      d.step()
      dut.io.issue(0)(1).poke(false.B)
      d.produce(0, output = 255, count = 0, consume = 1, unit = 2)
      assert(d.read(0, ResourceTcsr.consumeReady) == 0)
      d.context(0, base = 8, count = 4)
      dut.io.commit(0)(1).poke(true.B)
      d.step()
      dut.io.commit(0)(1).poke(false.B)
      d.step(8)
      assert(!d.tokens(0).exists(_._1 == 202))
      d.context(0, base = 4, count = 4)
      d.produce(0, output = 255, count = 0, consume = 1)
      d.token(0, 202)
      assert(d.errors.forall(_ == 0))
    }
  }

  it should "schedule by signed QoS then registration age and backpressure at 64 waits" in {
    simulate(new ResourceClusterHarness) { dut =>
      val d = new Driver(dut)
      d.context(0)
      d.fillTokens(0)
      d.waitFor(0, 1, qos = -4)
      d.waitFor(0, 2, qos = 0)
      d.waitFor(0, 3, qos = 3)
      d.waitFor(0, 4, qos = 3)
      d.step(8)
      assert(d.read(0, ResourceTcsr.waitFree) == 0)
      assert(d.read(0, ResourceTcsr.waitReady) == 0)
      assert(d.read(0, ResourceTcsr.waitQos) == 0)
      dut.io.token(0).ready.poke(true.B)
      d.until("QoS tokens") { d.tokens(0).size == 6 }
      assert(d.tokens(0).map(_._1).toSeq == Seq(900, 901, 3, 4, 2, 1).map(BigInt(_)))

      d.fillTokens(0)
      for (i <- 0 until 64) d.request(0, ResourceTcsr.waitToken, 1000 + i)
      dut.io.instReq(0).bits.instWord.poke(((ResourceTcsr.waitToken << 13) | 0x0b).U)
      dut.io.instReq(0).bits.rdData.poke(1064.U)
      dut.io.instReq(0).valid.poke(true.B)
      for (_ <- 0 until 5) {
        dut.io.instReq(0).ready.expect(false.B)
        d.step()
      }
      dut.io.token(0).ready.poke(true.B)
      d.until("Wait credit after issue") { dut.io.instReq(0).ready.peek().litToBoolean }
      d.step()
      dut.io.instReq(0).valid.poke(false.B)
      d.token(0, 1064)
      assert(d.tokens(0).filter(_._1 >= 1000).map(_._1).toSeq == (1000 to 1064).map(BigInt(_)))
      assert(d.errors.forall(_ == 0))
    }
  }

  for (issueEntries <- Seq(1, 3)) {
    it should s"schedule only the $issueEntries active waits before admitting queued commands" in {
      simulate(new ResourceClusterHarness(waitEntries = issueEntries + 1, issueEntries = issueEntries)) { dut =>
        val d = new Driver(dut)
        d.context(0)
        d.waitFor(0, 290, free = 1)
        d.token(0, 290)
        d.fillTokens(0)

        // 用未就绪的 Wait 填满调度窗口；更年轻且无依赖的高 QoS Wait 只能在等待队列中排队。
        for (i <- 0 until issueEntries) d.waitFor(0, 300 + i, ready = 1)
        d.waitFor(0, 400, qos = 3)
        dut.io.token(0).ready.poke(true.B)
        d.step(12)
        assert(d.tokens(0).map(_._1).toSeq == Seq(290, 900, 901).map(BigInt(_)))

        // 发布输入后，先发射窗口中最老的 Wait，再允许窗口外的项目补入并参与仲裁。
        d.produce(0, output = 0, count = 1)
        d.token(0, 400)
        d.token(0, 300 + issueEntries - 1)
        val issued = d.tokens(0).map(_._1).drop(3).toSeq
        assert(issued.head == BigInt(300))
        assert(issued.sorted == ((300 until 300 + issueEntries) :+ 400).map(BigInt(_)).sorted)
        assert(d.errors.forall(_ == 0))
      }
    }
  }

  it should "keep failed shared reservations local-state-free and retry after the resource is released" in {
    simulate(new ResourceClusterHarness) { dut =>
      val d = new Driver(dut)
      val shared = BigInt(1) << 32
      for (i <- 0 until 2) {
        d.context(i)
        d.fillTokens(i)
        d.waitFor(i, 10 + i, free = shared | 1)
      }
      dut.io.token(0).ready.poke(true.B)
      dut.io.token(1).ready.poke(true.B)
      d.until("one cluster winner") { d.tokens.indices.exists(i => d.tokens(i).exists(_._1 == 10 + i)) }
      d.step(20)
      val winners = d.tokens.indices.filter(i => d.tokens(i).exists(_._1 == 10 + i))
      assert(winners.size == 1)
      val loser = 1 - winners.head
      d.waitFor(loser, 20, free = 1)
      d.token(loser, 20)
      assert(!d.tokens(loser).exists(_._1 == 10 + loser))

      // 失败请求仍在 Issue Queue 中。释放两侧依赖后，原 Wait 必须自行重试并成功发射。
      d.produce(loser, output = 0, count = 1)
      d.produce(loser, output = 255, count = 0, consume = 1)
      val winner = winners.head
      d.produce(winner, output = 32, count = 1)
      d.produce(winner, output = 255, count = 0, consume = shared)
      d.token(loser, 10 + loser)
      assert(d.tokens(loser).count(_._1 == 10 + loser) == 1)
      assert(d.errors.forall(_ == 0))
    }
  }

  it should "publish and consume mixed resources atomically and refresh stale shared copies" in {
    simulate(new ResourceClusterHarness) { dut =>
      val d = new Driver(dut)
      val shared = BigInt(1) << 32
      d.context(0)
      d.context(1)
      d.waitFor(0, 30, free = shared | 1)
      d.token(0, 30)
      d.produce(0, output = 32, count = 1)
      d.waitFor(1, 31, ready = shared)
      d.token(1, 31)
      // 本地输出处于 FREE，先拒绝整组操作，不向 GlobalMgr 发起消费请求。
      d.produce(0, output = 1, count = 1, consume = shared)
      d.until("local completion error") { d.errors(0) == 1 }
      // 本地输出 0 虽为 BUSY，共享输入 33 却是 FREE，因此两侧都不能提交。
      d.produce(0, output = 0, count = 1, consume = shared << 1)
      d.until("shared completion error") { d.errors(0) == 2 }
      d.waitFor(0, 32, ready = 1)
      d.step(20)
      assert(!d.tokens(0).exists(_._1 == 32))
      d.produce(0, output = 0, count = 1, consume = shared)
      d.token(0, 32)
      // 核 1 曾缓存共享资源 32 为 READY，需要刷新后才能发现它已经 FREE。
      d.waitFor(1, 33, free = shared)
      d.token(1, 33)
      d.produce(0, output = 255, count = 0, consume = 1)
      d.waitFor(0, 34, free = 1)
      d.token(0, 34)
      assert(d.errors.toSeq == Seq(2, 0))
    }
  }

  it should "hold shared requests and reserve token capacity across delayed responses" in {
    simulate(new ResourceClusterHarness) { dut =>
      val d = new Driver(dut)
      val shared = BigInt(1) << 32
      d.context(0)
      dut.io.sharedReqEnable(0).poke(false.B)
      dut.io.sharedRespEnable(0).poke(false.B)
      d.waitFor(0, 60, free = shared | 1)
      d.until("stalled allocation request") { dut.io.sharedReq(0).valid.peek().litToBoolean }
      for (_ <- 0 until 12) {
        dut.io.sharedReq(0).valid.expect(true.B)
        dut.io.sharedReq(0).bits.op.expect(ResourceOp.tryAlloc)
        dut.io.sharedReq(0).bits.free.expect(1.U)
        dut.io.sharedReq(0).bits.ready.expect(0.U)
        dut.io.instReq(0).ready.expect(false.B)
        assert(d.tokens(0).isEmpty)
        d.step()
      }
      dut.io.token(0).ready.poke(false.B)
      dut.io.sharedReqEnable(0).poke(true.B)
      d.step(12)
      dut.io.token(0).valid.expect(false.B)
      dut.io.instReq(0).ready.expect(false.B)
      dut.io.sharedRespEnable(0).poke(true.B)
      d.until("reserved token enqueue") { dut.io.token(0).valid.peek().litToBoolean }
      for (_ <- 0 until 8) {
        dut.io.token(0).bits.token.expect(60.U)
        dut.io.token(0).bits.role.expect(0.U)
        d.step()
      }
      dut.io.token(0).ready.poke(true.B)
      d.token(0, 60)
      d.waitFor(0, 61, free = 1)
      d.step(12)
      assert(!d.tokens(0).exists(_._1 == 61))
      d.produce(0, output = 0, count = 1)
      d.produce(0, output = 255, count = 0, consume = 1)
      d.token(0, 61)
      assert(d.errors.forall(_ == 0))
    }
  }

  it should "lock younger Issue Queue entries until the shared allocation response commits" in {
    simulate(new ResourceClusterHarness) { dut =>
      val d = new Driver(dut)
      val shared = BigInt(1) << 32
      d.context(0)
      d.fillTokens(0)
      d.waitFor(0, 500, free = shared | 1, qos = 3)
      d.waitFor(0, 501, free = 2)
      d.waitFor(0, 502, free = 1, qos = -1)
      dut.io.sharedReqEnable(0).poke(false.B)
      dut.io.sharedRespEnable(0).poke(false.B)
      dut.io.token(0).ready.poke(true.B)
      d.until("shared Try-Alloc request") { dut.io.sharedReq(0).valid.peek().litToBoolean }

      // 即使后继 Wait 已在 Issue Queue 且资源满足，也不能在请求或响应受阻时越过当前分配。
      for (_ <- 0 until 8) {
        dut.io.sharedReq(0).valid.expect(true.B)
        dut.io.sharedReq(0).bits.op.expect(ResourceOp.tryAlloc)
        dut.io.sharedReq(0).bits.free.expect(1.U)
        assert(!d.tokens(0).exists(t => t._1 >= 500 && t._1 <= 502))
        d.step()
      }
      dut.io.sharedReqEnable(0).poke(true.B)
      d.step(8)
      dut.io.sharedReq(0).valid.expect(false.B)
      assert(!d.tokens(0).exists(t => t._1 >= 500 && t._1 <= 502))

      dut.io.sharedRespEnable(0).poke(true.B)
      d.token(0, 500)
      d.token(0, 501)
      d.step(8)
      assert(!d.tokens(0).exists(_._1 == 502))
      assert(d.tokens(0).filter(t => t._1 >= 500 && t._1 <= 502).map(_._1).toSeq ==
        Seq(500, 501).map(BigInt(_)))

      // 成功响应已预留本地资源 0；只有发布并消费完成后，等待同一资源的 502 才可发射。
      d.produce(0, output = 0, count = 1)
      d.produce(0, output = 255, count = 0, consume = 1)
      d.token(0, 502)
      assert(d.errors.forall(_ == 0))
    }
  }

  it should "snapshot shared election phases and report roles at token pop" in {
    simulate(new ResourceClusterHarness) { dut =>
      val d = new Driver(dut)
      val shared = BigInt(1) << 32
      for (i <- 0 until 2) {
        d.context(i)
        d.fillTokens(i)
        d.waitFor(i, 40 + i, ready = shared, free = shared)
      }
      d.step(20)
      dut.io.token(0).ready.poke(true.B)
      dut.io.token(1).ready.poke(true.B)
      d.until("election producer") { d.tokens.indices.exists(i => d.tokens(i).contains((BigInt(40 + i), 1))) }
      val winner = d.tokens.indices.find(i => d.tokens(i).contains((BigInt(40 + i), 1))).get
      val loser = 1 - winner
      assert(d.read(winner, ResourceTcsr.tokenExt) == 1)
      d.produce(winner, output = 32, count = 2)
      d.token(loser, 40 + loser, role = 2)
      assert(d.read(loser, ResourceTcsr.tokenExt) == 2)
      // READY 期间登记的候选快照同一生命周期的 phase，应直接作为 Consumer 发射。
      d.waitFor(winner, 42, ready = shared, free = shared)
      d.token(winner, 42, role = 2)
      d.produce(loser, output = 255, count = 0, consume = shared)
      d.produce(winner, output = 255, count = 0, consume = shared)
      // 最后一次消费结束生命周期并翻转 phase，之后登记的候选进入下一代。
      d.waitFor(winner, 43, ready = shared, free = shared)
      d.token(winner, 43, role = 1)
      assert(d.errors.forall(_ == 0))
    }
  }

  it should "refresh blocked shared dependencies while lower-QoS local work remains runnable" in {
    simulate(new ResourceClusterHarness) { dut =>
      val d = new Driver(dut)
      val shared = BigInt(1) << 32
      d.context(0)
      d.context(1)
      d.waitFor(0, 70, free = shared)
      d.token(0, 70)
      d.fillTokens(1)
      d.waitFor(1, 71, ready = shared, qos = 3)
      d.step(20)
      for (i <- 0 until 12) d.waitFor(1, 100 + i, qos = -4)
      d.produce(0, output = 32, count = 1)
      d.waitFor(0, 72, ready = shared)
      d.token(0, 72)
      dut.io.token(1).ready.poke(true.B)
      d.token(1, 71)
      val beforeShared = d.tokens(1).takeWhile(_._1 != 71)
      assert(beforeShared.count(t => t._1 >= 100 && t._1 < 112) <= 1)
      d.token(1, 111)
      assert(d.errors.forall(_ == 0))
    }
  }

  it should "snapshot a new shared lifecycle after an earlier lifecycle completes" in {
    simulate(new ResourceClusterHarness) { dut =>
      val d = new Driver(dut)
      val shared = BigInt(1) << 32
      d.context(0)
      d.context(1)
      dut.io.sharedReqEnable(1).poke(false.B)
      dut.io.sharedRespEnable(1).poke(false.B)
      d.request(1, ResourceTcsr.waitReady, shared)
      d.request(1, ResourceTcsr.waitFree, shared)
      dut.io.instReq(1).bits.instWord.poke(((ResourceTcsr.waitToken << 13) | 0x0b).U)
      dut.io.instReq(1).bits.rdData.poke(80.U)
      dut.io.instReq(1).valid.poke(true.B)
      dut.io.instReq(1).ready.expect(false.B)
      d.step(8)
      dut.io.sharedReq(1).valid.expect(true.B)
      dut.io.sharedReq(1).bits.op.expect(ResourceOp.snapshot)

      d.waitFor(0, 81, free = shared)
      d.token(0, 81)
      d.produce(0, output = 32, count = 1)
      d.waitFor(0, 82, ready = shared)
      d.token(0, 82)
      d.produce(0, output = 255, count = 0, consume = shared)
      d.until("earlier shared lifecycle completion") { !dut.io.busy(0).peek().litToBoolean }
      dut.io.sharedReqEnable(1).poke(true.B)
      d.step(8)
      dut.io.instReq(1).ready.expect(false.B)
      dut.io.sharedRespEnable(1).poke(true.B)
      d.until("election snapshot return") { dut.io.instReq(1).ready.peek().litToBoolean }
      d.step()
      dut.io.instReq(1).valid.poke(false.B)
      d.token(1, 80, role = 1)
      assert(d.errors.forall(_ == 0))
    }
  }

  it should "reject invalid windows, malformed operations, and initialization with pending waits" in {
    simulate(new ResourceClusterHarness) { dut =>
      val d = new Driver(dut)
      d.context(0, base = 30, count = 2)
      val original = d.read(0, ResourceTcsr.context)
      d.context(0, base = 31, count = 2)
      assert(d.read(0, ResourceTcsr.context) == original)
      d.waitFor(0, 50, free = 4)
      d.waitFor(0, 51, ready = 3, free = 3)
      d.produce(0, output = 64, count = 1)
      d.produce(0, output = 0, count = 0)
      d.produce(0, output = 255, count = 0)
      d.produce(0, output = 0, count = 1, consume = 1)
      d.waitFor(0, 52, free = 1)
      d.token(0, 52)
      // 已登记的 Wait 尚未满足，内部状态必须阻止软件初始化清表。
      d.waitFor(0, 53, ready = 1)
      d.request(0, ResourceTcsr.localClear, 0)
      d.produce(0, output = 0, count = 1)
      d.token(0, 53)
      d.until("scheduler drain") { !dut.io.busy(0).peek().litToBoolean }
      d.request(0, ResourceTcsr.localClear, 0)
      d.waitFor(0, 54, free = 1)
      d.token(0, 54)
      assert(d.errors.toSeq == Seq(8, 0))
      assert(!d.tokens(0).exists(t => t._1 == 50 || t._1 == 51))
    }
  }

  it should "clear local resources without letting old unit completions update a new allocation" in {
    simulate(new ResourceClusterHarness) { dut =>
      val d = new Driver(dut)
      d.context(0)
      d.waitFor(0, 200, free = 1)
      d.token(0, 200)
      dut.io.issue(0)(0).poke(true.B)
      d.step()
      dut.io.issue(0)(0).poke(false.B)
      d.produce(0, output = 0, count = 2)
      dut.io.clear(0).poke(true.B)
      d.step()
      dut.io.clear(0).poke(false.B)

      d.waitFor(0, 201, free = 1)
      d.token(0, 201)
      d.produce(0, output = 0, count = 1, unit = 2)
      d.waitFor(0, 202, ready = 1)
      d.token(0, 202)
      dut.io.commit(0)(0).poke(true.B)
      d.step()
      dut.io.commit(0)(0).poke(false.B)
      d.step(8)
      d.waitFor(0, 203, free = 1)
      d.produce(0, output = 255, count = 0, consume = 1, unit = 2)
      d.token(0, 203)
      assert(d.errors.forall(_ == 0))
    }
  }

  it should "discard a shared Produce response that returns after clear" in {
    simulate(new ResourceClusterHarness) { dut =>
      val d = new Driver(dut)
      val shared = BigInt(1) << 32
      d.context(0)
      d.waitFor(0, 210, free = shared | 1)
      d.token(0, 210)
      d.produce(0, output = 32, count = 1)
      d.waitFor(0, 211, ready = shared)
      d.token(0, 211)
      dut.io.sharedRespEnable(0).poke(false.B)
      d.produce(0, output = 0, count = 1, consume = shared)
      d.until("shared Produce request") { dut.io.sharedReq(0).valid.peek().litToBoolean }
      dut.io.sharedReq(0).bits.op.expect(ResourceOp.produce)
      d.step(4)
      dut.io.clear(0).poke(true.B)
      d.step()
      dut.io.clear(0).poke(false.B)
      dut.io.sharedRespEnable(0).poke(true.B)
      d.waitFor(0, 212, free = 1)
      d.token(0, 212)
      assert(d.errors.forall(_ == 0))
    }
  }
}
