/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: GEMM-only A packed-scale owner recurrence and metadata stability.
 */
package rvtng.neomat

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

class MatAProducerTaskGenSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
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

  private def init(dut: MatAProducerTaskGen): Unit = {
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
    dut: MatAProducerTaskGen,
    dataType: BigInt,
    m: Int,
    k: Int,
    scaleBase: BigInt,
    scaleBlockStride: BigInt
  ): Unit = {
    val wideK = dataType == NeoMatDataType.mxfp4.litValue ||
      dataType == NeoMatDataType.fp4.litValue ||
      dataType == NeoMatDataType.sint4.litValue
    val payloadRowBytes = if (wideK) k / 2 else k
    val cmd = dut.io.cmdIn.bits
    cmd.dataType.poke(dataType.U)
    cmd.bf16.poke(false.B)
    cmd.addr.poke(0x4000.U)
    cmd.scaleBaseAddr.poke(scaleBase.U)
    cmd.scaleBlockStride.poke(scaleBlockStride.U)
    cmd.hiStride.poke(0.U)
    cmd.wiStride.poke(payloadRowBytes.U)
    cmd.swizzle.poke(0.U)
    cmd.uramRange.lo.poke(0.U)
    cmd.uramRange.hi.poke(0xff.U)
    cmd.taskHi.poke(0.U)
    cmd.taskWi.poke((m - 1).U)
    cmd.taskCi.poke((k - 1).U)
    cmd.taskHk.poke(0.U)
    cmd.taskWk.poke(0.U)
    cmd.taskHo.poke(0.U)
    cmd.taskWo.poke((m - 1).U)
    cmd.strideH.poke(1.U)
    cmd.strideW.poke(1.U)
    cmd.dilationH.poke(1.U)
    cmd.dilationW.poke(1.U)
    cmd.strideDilationH.poke(0.U)
    cmd.strideDilationW.poke(payloadRowBytes.U)
    cmd.padU.poke(0.U)
    cmd.padL.poke(0.U)

    dut.io.cmdIn.valid.poke(true.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  private def issuePlainConv(dut: MatAProducerTaskGen): Unit = {
    val cmd = dut.io.cmdIn.bits
    cmd.dataType.poke(NeoMatDataType.fp4)
    cmd.bf16.poke(false.B)
    cmd.addr.poke(0x1000.U)
    cmd.scaleBaseAddr.poke(0x1f000.U)
    cmd.scaleBlockStride.poke(0x80.U)
    cmd.hiStride.poke(64.U)
    cmd.wiStride.poke(4.U)
    cmd.swizzle.poke(0.U)
    cmd.uramRange.lo.poke(0.U)
    cmd.uramRange.hi.poke(0xff.U)
    cmd.taskHi.poke(0.U)
    cmd.taskWi.poke(15.U)
    cmd.taskCi.poke(127.U)
    cmd.taskHk.poke(0.U)
    cmd.taskWk.poke(0.U)
    cmd.taskHo.poke(0.U)
    cmd.taskWo.poke(15.U)
    cmd.strideH.poke(1.U)
    cmd.strideW.poke(1.U)
    cmd.dilationH.poke(1.U)
    cmd.dilationW.poke(1.U)
    cmd.strideDilationH.poke(64.U)
    cmd.strideDilationW.poke(4.U)
    cmd.padU.poke(0.U)
    cmd.padL.poke(0.U)
    dut.io.cmdIn.valid.poke(true.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  private def collect(dut: MatAProducerTaskGen, count: Int): Seq[ScaleObs] = {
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
    assert(result.size == count, s"collected ${result.size}/$count A loads")
    result.toSeq
  }

  behavior of "MatAProducerTaskGen GEMM packed scale metadata"

  it should "finish setup in sixteen cycles with twenty-bit dimensions and eight-bit controls" in {
    simulate(new MatAProducerTaskGen(params)) { dut =>
      init(dut)
      issueGemm(dut, NeoMatDataType.mxfp8E4M3.litValue,
        m = 16, k = 32, scaleBase = 0x10000, scaleBlockStride = 0x40)
      for (_ <- 0 until 16) {
        dut.io.cmdOut.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.cmdOut.valid.expect(true.B)
      dut.io.cmdOut.bits.zeroPad.wiValidMask.expect(0xffff.U)
      dut.io.cmdOut.bits.stride.expect(32.U)
    }
  }

  it should "share MXFP8 owners across groups and close a one-group final block" in {
    simulate(new MatAProducerTaskGen(params)) { dut =>
      init(dut)
      issueGemm(dut, NeoMatDataType.mxfp8E4M3.litValue,
        m = 32, k = 160, scaleBase = 0x10000, scaleBlockStride = 0x80)
      val got = collect(dut, 10)

      val expected = for {
        group <- 0 until 5
        stream <- 0 until 2
      } yield ScaleObs(
        slot = group * 2 + stream,
        ownerAddr = 0x10000 + (group / 4) * 0x80 + stream * 64,
        ownerId = stream * 16 + group / 4,
        groupSel = group % 4,
        ownerLast = group == 3 || group == 4
      )
      assert(got == expected)
    }
  }

  it should "emit the current ownerLast on two- and three-group MXFP8 tails" in {
    Seq(64 -> 2, 96 -> 3).foreach { case (k, groupCount) =>
      simulate(new MatAProducerTaskGen(params)) { dut =>
        init(dut)
        issueGemm(dut, NeoMatDataType.mxfp8E4M3.litValue,
          m = 16, k = k, scaleBase = 0x12000, scaleBlockStride = 0x40)
        val got = collect(dut, groupCount)
        assert(got.map(_.groupSel) == (0 until groupCount))
        assert(got.dropRight(1).forall(obs => !obs.ownerLast))
        assert(got.last.ownerLast)
        assert(got.map(_.ownerId).distinct == Seq(0))
      }
    }
  }

  it should "reuse local owner IDs after the MXFP8 resident window" in {
    simulate(new MatAProducerTaskGen(params)) { dut =>
      init(dut)
      issueGemm(dut, NeoMatDataType.mxfp8E4M3.litValue,
        m = 16, k = 640, scaleBase = 0x14000, scaleBlockStride = 0x40)
      val got = collect(dut, 20)
      assert(got.take(16).map(_.ownerId).distinct == Seq(0, 1, 2, 3))
      assert(got.drop(16).forall(_.ownerId == 0))
      assert(got(16).ownerAddr == 0x14000 + 4 * 0x40)
      assert(got(16).groupSel == 0)
    }
  }

  it should "emit one closed MXFP4 owner per K128 block with 64-byte stream steps" in {
    simulate(new MatAProducerTaskGen(params)) { dut =>
      init(dut)
      issueGemm(dut, NeoMatDataType.mxfp4.litValue,
        m = 32, k = 256, scaleBase = 0x18000, scaleBlockStride = 0x80)
      val got = collect(dut, 4)
      val expected = Seq(
        ScaleObs(0, 0x18000, 0, 0, ownerLast = true),
        ScaleObs(1, 0x18040, 16, 0, ownerLast = true),
        ScaleObs(2, 0x18080, 1, 0, ownerLast = true),
        ScaleObs(3, 0x180c0, 17, 0, ownerLast = true)
      )
      assert(got == expected)
    }
  }

  it should "advance MXFP4 block planes and reuse owner zero after sixteen blocks" in {
    simulate(new MatAProducerTaskGen(params)) { dut =>
      init(dut)
      issueGemm(dut, NeoMatDataType.mxfp4.litValue,
        m = 16, k = 17 * 128, scaleBase = 0x1a000, scaleBlockStride = 0x40)
      val got = collect(dut, 17)
      assert(got.take(16).map(_.ownerId) == (0 until 16))
      assert(got.last.ownerId == 0)
      assert(got.last.ownerAddr == 0x1a000 + 16 * 0x40)
      assert(got.forall(_.ownerLast))
    }
  }

  it should "drive deterministic zero scale metadata for a plain Conv datatype" in {
    simulate(new MatAProducerTaskGen(params)) { dut =>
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
    simulate(new MatAProducerTaskGen(params)) { dut =>
      init(dut)
      issueGemm(dut, NeoMatDataType.mxfp8E4M3.litValue,
        m = 16, k = 32, scaleBase = 0x1c000, scaleBlockStride = 0x40)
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
