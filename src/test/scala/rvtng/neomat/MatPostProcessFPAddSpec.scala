/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: MatPostProcess custom-SignedFP plus FP32 C accumulation and writeback backpressure.
 * Notes: Keep this as the focused arithmetic contract when the post-process adder pipeline changes.
 */
package rvtng.neomat

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MatPostProcessFPAddSpec
    extends AnyFlatSpec
    with rvtng.IsolatedChiselSim
    with Matchers {

  private val params = MatTaskParams(
    addrWidth = 20,
    tcsr = MatTcsrParams(),
    sM = 2,
    sN = 2,
    sK = 16,
    cM = 8,
    cN = 2,
    channelWidth = 8,
    uramParms = rvtng.neouram.URAMParms(uramWord = 8))

  private val resultParams = MatResultParams(
    rows = params.cM, cols = params.cN, slotCount = params.countCTile,
    wordBytes = params.channelWidth, bufferedTiles = 8,
    rowsPerBlock = params.resultRowsPerBlock)

  private def fp32Bits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  private def fp32Value(bits: BigInt): Float =
    java.lang.Float.intBitsToFloat(bits.toInt)

  private def fp32Add(a: BigInt, b: BigInt): BigInt =
    fp32Bits(fp32Value(a) + fp32Value(b))

  private def signedFPFromFP32(bits: BigInt): (Int, BigInt) = {
    val sign = ((bits >> 31) & 1) != 0
    val exponent = ((bits >> 23) & 0xff).toInt
    val fraction = bits & 0x7fffff
    val signedExponent =
      if (exponent == 0 && fraction != 0) -125 else exponent + 1 - 127
    val magnitude = (if (exponent == 0) BigInt(0) else BigInt(1) << 23) | fraction
    (signedExponent, if (sign) -magnitude else magnitude)
  }

  private def initIO(dut: MatPostProcess): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdIn.bits.poke(0.U.asTypeOf(dut.io.cmdIn.bits))
    dut.io.ppAlloc.ready.poke(false.B)
    dut.io.result.valid.poke(false.B)
    dut.io.result.bits.poke(0.U.asTypeOf(dut.io.result.bits))
    dut.io.busRReq.ready.poke(false.B)
    dut.io.busRResp.valid.poke(false.B)
    dut.io.busRResp.bits.poke(0.U.asTypeOf(dut.io.busRResp.bits))
    dut.io.busWReq.ready.poke(false.B)
    dut.io.busWResp.valid.poke(false.B)
    dut.io.busWResp.last.poke(false.B)
  }

  private def reserveResultTile(dut: MatPostProcess): Unit = {
    var guard = 0
    while (!dut.io.ppAlloc.valid.peek().litToBoolean && guard < 16) {
      dut.clock.step()
      guard += 1
    }
    require(guard < 16, "timed out waiting for MatPostProcess result capacity")
    dut.io.ppAlloc.ready.poke(true.B)
    dut.clock.step()
    dut.io.ppAlloc.ready.poke(false.B)
  }

  private def issueRmw(dut: MatPostProcess): Unit = {
    dut.io.cmdIn.valid.poke(true.B)
    dut.io.cmdIn.bits.addr.poke(0x100.U)
    dut.io.cmdIn.bits.stride.poke(params.channelWidth.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.uramRange.poke(0.U.asTypeOf(dut.io.cmdIn.bits.uramRange))
    dut.io.cmdIn.bits.clear.poke(false.B)
    dut.io.cmdIn.bits.last.poke(true.B)
    dut.io.cmdIn.bits.slotInCohort.poke(0.U)
    dut.io.cmdIn.bits.cohortLast.poke(true.B)
    dut.io.cmdIn.bits.activeMask.poke(1.U)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  private def driveResultBlock(
    dut: MatPostProcess,
    rowBase: Int,
    result: Seq[BigInt]
  ): Unit = {
    dut.io.result.valid.poke(true.B)
    dut.io.result.bits.rowBase.poke(rowBase.U)
    dut.io.result.bits.cSlot.poke(0.U)
    dut.io.result.bits.lastInGroup.poke(true.B)
    for (row <- 0 until 4; col <- 0 until params.cN) {
      val (exp, frac) = signedFPFromFP32(result((rowBase + row) * params.cN + col))
      dut.io.result.bits.data(row)(col).exp.poke(exp.S(params.wE.W))
      dut.io.result.bits.data(row)(col).frac.poke(frac.S(params.wF.W))
    }
    dut.clock.step()
    dut.io.result.valid.poke(false.B)
  }

  private def respondToCRead(
    dut: MatPostProcess,
    cData: Seq[BigInt]
  ): Unit = {
    var guard = 0
    while (!dut.io.busRReq.valid.peek().litToBoolean && guard < 32) {
      dut.clock.step()
      guard += 1
    }
    require(guard < 32, "timed out waiting for MatPostProcess C read")

    val position = dut.io.busRReq.bits.position.peek().litValue
    val rowBase = if (position == 0) 4 else 0
    dut.io.busRReq.ready.poke(true.B)
    dut.clock.step()
    dut.io.busRReq.ready.poke(false.B)

    dut.io.busRResp.valid.poke(true.B)
    dut.io.busRResp.bits.position.poke(position.U)
    dut.io.busRResp.bits.data.foreach(_.foreach(_.poke(0.U)))
    for (row <- 0 until 4; col <- 0 until params.cN) {
      dut.io.busRResp.bits.data(row)(col)
        .poke(cData((rowBase + row) * params.cN + col).U)
    }
    while (!dut.io.busRResp.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.busRResp.valid.poke(false.B)
  }

  private def unpackWriteWords(dut: MatPostProcess): Seq[BigInt] = {
    (0 until params.resultRowsPerBlock).flatMap { lane =>
      val bytes = dut.io.busWReq.bits.data(lane).map(_.peek().litValue)
      (0 until params.cN).map { col =>
        val byteBase = col * 4
        bytes.slice(byteBase, byteBase + 4).zipWithIndex
          .map { case (byte, shift) => byte << (8 * shift) }
          .reduce(_ | _)
      }
    }
  }

  behavior of "MatPostProcess floating-point accumulation"

  it should "add custom SignedFP results to FP32 C values" in {
    val resultPattern = Seq(
      fp32Bits(1.5f),
      fp32Bits(-1.5f),
      fp32Bits(1.0f),
      fp32Bits(-2.5f),
      fp32Bits(java.lang.Math.scalb(1.0f, -10)),
      fp32Bits(1024.0f),
      BigInt("00100000", 16),
      fp32Bits(1.0f)
    )
    val cPattern = Seq(
      fp32Bits(2.25f),
      fp32Bits(2.25f),
      fp32Bits(-1.0f),
      fp32Bits(-0.75f),
      fp32Bits(java.lang.Math.scalb(1.0f, -12)),
      fp32Bits(-1.0f),
      fp32Bits(0.0f),
      fp32Bits(java.lang.Math.scalb(1.0f, -25))
    )
    val result = Seq.fill(2)(resultPattern).flatten
    val cData = Seq.fill(2)(cPattern).flatten
    val expected = result.zip(cData).map { case (a, b) => fp32Add(a, b) }

    simulate(new MatPostProcess(params, resultParams)) { dut =>
      initIO(dut)
      reserveResultTile(dut)
      issueRmw(dut)

      respondToCRead(dut, cData)
      respondToCRead(dut, cData)
      driveResultBlock(dut, rowBase = 4, result)
      driveResultBlock(dut, rowBase = 0, result)

      dut.io.busWReq.ready.poke(false.B)
      var guard = 0
      while (!dut.io.busWReq.valid.peek().litToBoolean && guard < 64) {
        dut.clock.step()
        guard += 1
      }
      require(guard < 64, "timed out waiting for MatPostProcess FP writeback")

      val stalledWords = unpackWriteWords(dut)
      dut.clock.step(3)
      unpackWriteWords(dut) shouldBe stalledWords

      dut.io.busWReq.ready.poke(true.B)
      val observed = Vector.newBuilder[BigInt]
      var writes = 0
      guard = 0
      while (writes < 2 && guard < 64) {
        if (dut.io.busWReq.valid.peek().litToBoolean) {
          observed ++= unpackWriteWords(dut)
          writes += 1
        }
        dut.clock.step()
        guard += 1
      }
      writes shouldBe 2
      observed.result() shouldBe expected.slice(8, 16) ++ expected.slice(0, 8)
    }
  }
}
