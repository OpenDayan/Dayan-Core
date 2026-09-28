/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: GEMM-only B packed-scale owner recurrence and metadata stability.
 */
package rvtng.neomat

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

class MatBProducerTaskGenSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatTaskParams(
    addrWidth = 21,
    tcsr = MatTcsrParams(),
    sM = 2,
    sN = 2,
    sK = 16,
    cM = 16,
    cN = 8,
    cK = 32,
    channelWidth = 32
  )

  private case class ScaleObs(
    slot: BigInt,
    ownerAddr: BigInt,
    ownerId: BigInt,
    groupSel: BigInt,
    ownerLast: Boolean
  )

  private def init(dut: MatBProducerTaskGen): Unit = {
    dut.reset.poke(true.B)
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdOut.ready.poke(true.B)
    dut.io.ackIn.poke(false.B)
    dut.io.ackOut.ready.poke(true.B)
    dut.io.releaseIn.poke(false.B)
    dut.clock.step(2)
    dut.reset.poke(false.B)
  }

  private def issueGemm(
    dut: MatBProducerTaskGen,
    dataType: BigInt,
    m: Int,
    n: Int,
    k: Int,
    scaleBase: BigInt,
    scaleBlockStride: BigInt,
    elementBytes: Int = 1
  ): Unit = {
    val wideK = dataType == NeoMatDataType.mxfp4.litValue ||
      dataType == NeoMatDataType.fp4.litValue ||
      dataType == NeoMatDataType.sint4.litValue
    val payloadRowBytes = if (wideK) k / 2 else k * elementBytes
    val cmd = dut.io.cmdIn.bits
    cmd.dataType.poke(dataType.U)
    cmd.bf16.poke(false.B)
    cmd.addr.poke(0x6000.U)
    cmd.scaleBaseAddr.poke(scaleBase.U)
    cmd.scaleBlockStride.poke(scaleBlockStride.U)
    cmd.coStride.poke(payloadRowBytes.U)
    cmd.hkStride.poke(0.U)
    cmd.wkStride.poke(0.U)
    cmd.swizzle.poke(0.U)
    cmd.uramRange.lo.poke(0.U)
    cmd.uramRange.hi.poke(0xff.U)
    cmd.taskCi.poke((k - 1).U)
    cmd.taskCo.poke((n - 1).U)
    cmd.taskHk.poke(0.U)
    cmd.taskWk.poke(0.U)
    cmd.taskHo.poke(0.U)
    cmd.taskWo.poke((m - 1).U)

    dut.io.cmdIn.valid.poke(true.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  private def issuePlainConv(dut: MatBProducerTaskGen): Unit = {
    val cmd = dut.io.cmdIn.bits
    cmd.dataType.poke(NeoMatDataType.fp4)
    cmd.bf16.poke(false.B)
    cmd.addr.poke(0x2000.U)
    cmd.scaleBaseAddr.poke(0x1f000.U)
    cmd.scaleBlockStride.poke(0x40.U)
    cmd.coStride.poke(64.U)
    cmd.hkStride.poke(64.U)
    cmd.wkStride.poke(64.U)
    cmd.swizzle.poke(0.U)
    cmd.uramRange.lo.poke(0.U)
    cmd.uramRange.hi.poke(0xff.U)
    cmd.taskCi.poke(127.U)
    cmd.taskCo.poke(7.U)
    cmd.taskHk.poke(0.U)
    cmd.taskWk.poke(0.U)
    cmd.taskHo.poke(0.U)
    cmd.taskWo.poke(15.U)
    dut.io.cmdIn.valid.poke(true.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  private def collect(dut: MatBProducerTaskGen, count: Int): Seq[ScaleObs] = {
    val result = collection.mutable.ArrayBuffer.empty[ScaleObs]
    var guard = 0
    while (result.size < count && guard < 2000) {
      val valid = dut.io.cmdOut.valid.peek().litToBoolean
      dut.io.releaseIn.poke(valid.B)
      if (valid) {
        result += ScaleObs(
          dut.io.cmdOut.bits.regId.peek().litValue,
          dut.io.cmdOut.bits.scale.ownerAddr.peek().litValue,
          dut.io.cmdOut.bits.scale.ownerId.peek().litValue,
          dut.io.cmdOut.bits.scale.groupSel.peek().litValue,
          dut.io.cmdOut.bits.scale.ownerLast.peek().litToBoolean
        )
      }
      dut.clock.step()
      guard += 1
    }
    dut.io.releaseIn.poke(false.B)
    assert(result.size == count, s"collected ${result.size}/$count B loads")
    result.toSeq
  }

  private def collectAddresses(dut: MatBProducerTaskGen, count: Int): Seq[BigInt] = {
    val result = collection.mutable.ArrayBuffer.empty[BigInt]
    var guard = 0
    while (result.size < count && guard < 2000) {
      val valid = dut.io.cmdOut.valid.peek().litToBoolean
      dut.io.releaseIn.poke(valid.B)
      if (valid)
        result += dut.io.cmdOut.bits.addr.peek().litValue
      dut.clock.step()
      guard += 1
    }
    dut.io.releaseIn.poke(false.B)
    assert(result.size == count, s"collected ${result.size}/$count B addresses")
    result.toSeq
  }

  behavior of "MatBProducerTaskGen GEMM packed scale metadata"

  it should "advance FP16 K blocks in bytes" in {
    simulate(new MatBProducerTaskGen(params)) { dut =>
      init(dut)
      issueGemm(dut, NeoMatDataType.fp16.litValue,
        m = 16, n = 8, k = 32, scaleBase = 0, scaleBlockStride = 0, elementBytes = 2)
      assert(collectAddresses(dut, 2) == Seq(0x6000, 0x6020))
      dut.io.cmdOut.valid.expect(false.B)
      dut.io.cmdIn.ready.expect(true.B)
    }
  }

  it should "advance TF16 storage by two bytes while keeping 8-bit K geometry" in {
    simulate(new MatBProducerTaskGen(params)) { dut =>
      init(dut)
      val pairedE4M3TF16 = 0x8000 | (0x0a << 6) | 0x04
      issueGemm(dut, pairedE4M3TF16,
        m = 16, n = 8, k = 64, scaleBase = 0, scaleBlockStride = 0, elementBytes = 2)
      assert(collectAddresses(dut, 2) == Seq(0x6000, 0x6040))
      dut.io.cmdOut.valid.expect(false.B)
      dut.io.cmdIn.ready.expect(true.B)
    }
  }

  it should "share MXFP8 owners across groups and close a one-group final block" in {
    simulate(new MatBProducerTaskGen(params)) { dut =>
      init(dut)
      issueGemm(dut, NeoMatDataType.mxfp8E4M3.litValue,
        m = 32, n = 16, k = 160, scaleBase = 0x10000, scaleBlockStride = 0x40)
      val got = collect(dut, 10)
      val expected = for {
        group <- 0 until 5
        stream <- 0 until 2
      } yield ScaleObs(
        slot = group * 2 + stream,
        ownerAddr = 0x10000 + (group / 4) * 0x40 + stream * 32,
        ownerId = stream * 16 + group / 4,
        groupSel = group % 4,
        ownerLast = group == 3 || group == 4
      )
      assert(got == expected)
    }
  }

  it should "emit current-command ownerLast for two- and three-group tails" in {
    Seq(64 -> 2, 96 -> 3).foreach { case (k, groupCount) =>
      simulate(new MatBProducerTaskGen(params)) { dut =>
        init(dut)
        issueGemm(dut, NeoMatDataType.mxfp8E4M3.litValue,
          m = 16, n = 8, k = k, scaleBase = 0x12000, scaleBlockStride = 0x20)
        val got = collect(dut, groupCount)
        assert(got.map(_.groupSel) == (0 until groupCount))
        assert(got.dropRight(1).forall(obs => !obs.ownerLast))
        assert(got.last.ownerLast)
      }
    }
  }

  it should "reuse local owner IDs after the MXFP8 resident window" in {
    simulate(new MatBProducerTaskGen(params)) { dut =>
      init(dut)
      issueGemm(dut, NeoMatDataType.mxfp8E4M3.litValue,
        m = 16, n = 8, k = 640, scaleBase = 0x14000, scaleBlockStride = 0x20)
      val got = collect(dut, 20)
      assert(got.take(16).map(_.ownerId).distinct == Seq(0, 1, 2, 3))
      assert(got.drop(16).forall(_.ownerId == 0))
      assert(got(16).ownerAddr == 0x14000 + 4 * 0x20)
    }
  }

  it should "emit one closed MXFP4 owner per K128 block with 32-byte stream steps" in {
    simulate(new MatBProducerTaskGen(params)) { dut =>
      init(dut)
      issueGemm(dut, NeoMatDataType.mxfp4.litValue,
        m = 32, n = 16, k = 256, scaleBase = 0x18000, scaleBlockStride = 0x40)
      val got = collect(dut, 4)
      val expected = Seq(
        ScaleObs(0, 0x18000, 0, 0, ownerLast = true),
        ScaleObs(1, 0x18020, 16, 0, ownerLast = true),
        ScaleObs(2, 0x18040, 1, 0, ownerLast = true),
        ScaleObs(3, 0x18060, 17, 0, ownerLast = true)
      )
      assert(got == expected)
    }
  }

  it should "repeat the same B scale block across M resident tiles" in {
    simulate(new MatBProducerTaskGen(params)) { dut =>
      init(dut)
      issueGemm(dut, NeoMatDataType.mxfp4.litValue,
        m = 64, n = 8, k = 128, scaleBase = 0x1a000, scaleBlockStride = 0x20)
      val got = collect(dut, 2)
      assert(got.map(_.ownerAddr) == Seq(0x1a000, 0x1a000))
      assert(got.map(_.ownerId) == Seq(0, 0))
    }
  }

  it should "drive deterministic zero scale metadata for a plain Conv datatype" in {
    simulate(new MatBProducerTaskGen(params)) { dut =>
      init(dut)
      issuePlainConv(dut)
      val got = collect(dut, 1).head
      assert(got.ownerAddr == 0)
      assert(got.ownerId == 0)
      assert(got.groupSel == 0)
      assert(!got.ownerLast)
    }
  }

  it should "hold owner metadata stable under output backpressure" in {
    simulate(new MatBProducerTaskGen(params)) { dut =>
      init(dut)
      issueGemm(dut, NeoMatDataType.mxfp8E4M3.litValue,
        m = 16, n = 8, k = 32, scaleBase = 0x1c000, scaleBlockStride = 0x20)
      dut.io.cmdOut.ready.poke(false.B)
      while (!dut.io.cmdOut.valid.peek().litToBoolean) dut.clock.step()
      val snapshot = (
        dut.io.cmdOut.bits.regId.peek().litValue,
        dut.io.cmdOut.bits.scale.ownerAddr.peek().litValue,
        dut.io.cmdOut.bits.scale.ownerId.peek().litValue,
        dut.io.cmdOut.bits.scale.groupSel.peek().litValue,
        dut.io.cmdOut.bits.scale.ownerLast.peek().litToBoolean
      )
      dut.clock.step(4)
      val held = (
        dut.io.cmdOut.bits.regId.peek().litValue,
        dut.io.cmdOut.bits.scale.ownerAddr.peek().litValue,
        dut.io.cmdOut.bits.scale.ownerId.peek().litValue,
        dut.io.cmdOut.bits.scale.groupSel.peek().litValue,
        dut.io.cmdOut.bits.scale.ownerLast.peek().litToBoolean
      )
      assert(held == snapshot)
    }
  }
}
