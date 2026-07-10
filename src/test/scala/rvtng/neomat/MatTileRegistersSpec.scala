/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: tile-register load request sequencing, mask application, FP4 wide-K layout, and BF16 storage expansion.
 * Notes: Tail/mask cases are regression-sensitive; fold duplicates into layout scenarios.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatTileRegistersSpec extends AnyFlatSpec with ChiselSim {
  private val params = MatParams(
    addrWidth = 8,
    MNKWidth = 8,
    sM = 1,
    sN = 1,
    sK = 1,
    cM = 16,
    cN = 1,
    cK = 1,
    busChannel = 8,
    channelWidth = 1
  )
  private val row32Params = MatParams(
    addrWidth = 8,
    MNKWidth = 8,
    sM = 1,
    sN = 1,
    sK = 1,
    cM = 1,
    cN = 1,
    cK = 32,
    busChannel = 1,
    channelWidth = 32
  )

  private def pokeRespMeta(
    resp: MatInnerTileChannelReadResp,
    dataType: UInt,
    wideK: Boolean,
    padMask: BigInt,
    last: Boolean
  ): Unit = {
    resp.dataType.poke(dataType)
    resp.wideK.poke(wideK.B)
    resp.zeroPad.hiValid.poke(true.B)
    resp.zeroPad.wiValidMask.poke(padMask.U)
    resp.last.poke(last.B)
  }

  behavior of "MatTileRegisters"

  it should "apply wiValidMask to the upper transaction lanes as well" in {
    simulate(new MatTileRegisters(params, log2CountXTile = 1, dataWidth = 16)) { dut =>
      dut.io.re.poke(false.B)
      dut.io.regId.poke(0.U)
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.busReq.ready.poke(true.B)
      dut.io.busResp.foreach { resp =>
        resp.valid.poke(false.B)
        resp.regId.poke(0.U)
        resp.position.poke(0.U)
        pokeRespMeta(resp, NeoMatDataType.bf16, wideK = false, padMask = 0xffff, last = false)
        resp.data.foreach(_.poke(0.U))
      }

      dut.io.cmdIn.bits.regId.poke(0.U)
      dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.bf16)
      dut.io.cmdIn.bits.wideK.poke(false.B)
      dut.io.cmdIn.bits.addr.poke(0.U)
      dut.io.cmdIn.bits.stride.poke(1.U)
      dut.io.cmdIn.bits.swizzle.poke(0.U)
      dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
      dut.io.cmdIn.bits.zeroPad.wiValidMask.poke("h00ff".U)

      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      for (c <- 0 until params.busChannel) {
        dut.io.busResp(c).valid.poke(true.B)
        dut.io.busResp(c).regId.poke(0.U)
        dut.io.busResp(c).position.poke(0.U)
        pokeRespMeta(dut.io.busResp(c), NeoMatDataType.bf16, wideK = false, padMask = 0x00ff, last = false)
        dut.io.busResp(c).data(0).poke((c + 1).U)
      }
      dut.clock.step()

      for (c <- 0 until params.busChannel) {
        dut.io.busResp(c).valid.poke(true.B)
        dut.io.busResp(c).regId.poke(0.U)
        dut.io.busResp(c).position.poke(1.U)
        pokeRespMeta(dut.io.busResp(c), NeoMatDataType.bf16, wideK = false, padMask = 0x00ff, last = true)
        dut.io.busResp(c).data(0).poke((c + 17).U)
      }
      dut.clock.step()

      dut.io.busResp.foreach(_.valid.poke(false.B))

      dut.io.re.poke(true.B)
      dut.io.regId.poke(0.U)
      dut.clock.step()

      for (idx <- 0 until 8) {
        dut.io.data(idx).expect((idx + 1).U)
      }
      for (idx <- 8 until 16) {
        dut.io.data(idx).expect(0.U)
      }
    }
  }

  it should "issue two continuous K groups for FP4 wide-K loads" in {
    simulate(new MatTileRegisters(params, log2CountXTile = 1, dataWidth = 16)) { dut =>
      dut.io.re.poke(false.B)
      dut.io.regId.poke(0.U)
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.busReq.ready.poke(true.B)
      dut.io.busResp.foreach { resp =>
        resp.valid.poke(false.B)
        resp.regId.poke(0.U)
        resp.position.poke(0.U)
        pokeRespMeta(resp, NeoMatDataType.fp4, wideK = true, padMask = 0xffff, last = false)
        resp.data.foreach(_.poke(0.U))
      }

      dut.io.cmdIn.bits.regId.poke(0.U)
      dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.fp4)
      dut.io.cmdIn.bits.wideK.poke(true.B)
      dut.io.cmdIn.bits.addr.poke(10.U)
      dut.io.cmdIn.bits.stride.poke(4.U)
      dut.io.cmdIn.bits.swizzle.poke(0.U)
      dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
      dut.io.cmdIn.bits.zeroPad.wiValidMask.poke("hffff".U)

      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      val expectedAddrs = Seq(10, 11, 42, 43)
      for (pos <- expectedAddrs.indices) {
        dut.io.busReq.valid.expect(true.B)
        dut.io.busReq.bits.position.expect(pos.U)
        dut.io.busReq.bits.addr.expect(expectedAddrs(pos).U)
        dut.io.busReq.bits.last.expect((pos == expectedAddrs.length - 1).B)
        dut.clock.step()
      }

      for (pos <- expectedAddrs.indices) {
        val base = if (pos % 2 == 0) (pos / 2) * 16 else 100 + pos * 16
        for (c <- 0 until params.busChannel) {
          dut.io.busResp(c).valid.poke(true.B)
          dut.io.busResp(c).regId.poke(0.U)
          dut.io.busResp(c).position.poke(pos.U)
          pokeRespMeta(dut.io.busResp(c), NeoMatDataType.fp4, wideK = true,
            padMask = 0xffff, last = pos == expectedAddrs.length - 1)
          dut.io.busResp(c).data(0).poke((base + c + 1).U)
        }
        dut.clock.step()
      }
      dut.io.busResp.foreach(_.valid.poke(false.B))
      dut.io.ack.expect(false.B)
      dut.clock.step()
      dut.io.ack.expect(true.B)

      dut.io.re.poke(true.B)
      dut.io.regId.poke(0.U)
      dut.clock.step()

      for (idx <- 0 until 8) {
        dut.io.data(idx).expect((idx + 1).U)
      }
      for (idx <- 8 until 16) {
        dut.io.data(idx).expect((idx + 9).U)
      }
      for (lane <- 0 until 8) {
        dut.io.wideData(lane * 2).expect((lane + 1).U)
        dut.io.wideData(lane * 2 + 1).expect((117 + lane).U)
      }
      for (lane <- 8 until 16) {
        dut.io.wideData(lane * 2).expect((lane + 9).U)
        dut.io.wideData(lane * 2 + 1).expect((141 + lane).U)
      }
    }
  }

  it should "preserve group0 then group1 order in a 32-byte FP4 row" in {
    simulate(new MatTileRegisters(row32Params, log2CountXTile = 1, dataWidth = 32)) { dut =>
      dut.io.re.poke(false.B)
      dut.io.regId.poke(0.U)
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.busReq.ready.poke(true.B)
      dut.io.busResp.foreach { resp =>
        resp.valid.poke(false.B)
        resp.regId.poke(0.U)
        resp.position.poke(0.U)
        pokeRespMeta(resp, NeoMatDataType.fp4, wideK = true, padMask = 1, last = false)
        resp.data.foreach(_.poke(0.U))
      }

      dut.io.cmdIn.bits.regId.poke(0.U)
      dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.fp4)
      dut.io.cmdIn.bits.wideK.poke(true.B)
      dut.io.cmdIn.bits.addr.poke(16.U)
      dut.io.cmdIn.bits.stride.poke(1.U)
      dut.io.cmdIn.bits.swizzle.poke(0.U)
      dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
      dut.io.cmdIn.bits.zeroPad.wiValidMask.poke(1.U)

      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      dut.io.busReq.valid.expect(true.B)
      dut.io.busReq.bits.position.expect(0.U)
      dut.io.busReq.bits.addr.expect(16.U)
      dut.io.busReq.bits.last.expect(false.B)
      dut.clock.step()

      dut.io.busReq.valid.expect(true.B)
      dut.io.busReq.bits.position.expect(1.U)
      dut.io.busReq.bits.addr.expect(48.U)
      dut.io.busReq.bits.last.expect(true.B)
      dut.clock.step()

      for (k <- 0 until 32) {
        dut.io.busResp(0).valid.poke(true.B)
        dut.io.busResp(0).regId.poke(0.U)
        dut.io.busResp(0).position.poke(0.U)
        pokeRespMeta(dut.io.busResp(0), NeoMatDataType.fp4, wideK = true, padMask = 1, last = false)
        dut.io.busResp(0).data(k).poke(k.U)
      }
      dut.clock.step()

      for (k <- 0 until 32) {
        dut.io.busResp(0).valid.poke(true.B)
        dut.io.busResp(0).regId.poke(0.U)
        dut.io.busResp(0).position.poke(1.U)
        pokeRespMeta(dut.io.busResp(0), NeoMatDataType.fp4, wideK = true, padMask = 1, last = true)
        dut.io.busResp(0).data(k).poke((64 + k).U)
      }
      dut.clock.step()
      dut.io.busResp(0).valid.poke(false.B)

      dut.io.ack.expect(false.B)
      dut.clock.step()
      dut.io.ack.expect(true.B)

      dut.io.re.poke(true.B)
      dut.io.regId.poke(0.U)
      dut.clock.step()

      for (k <- 0 until 32) {
        dut.io.data(k).expect(k.U)
        dut.io.wideData(k).expect(k.U)
        dut.io.wideData(32 + k).expect((64 + k).U)
      }
    }
  }

  it should "store BF16 rows as internal TF32 words before calc reads" in {
    simulate(new MatTileRegisters(row32Params, log2CountXTile = 1, dataWidth = 32)) { dut =>
      dut.io.re.poke(false.B)
      dut.io.regId.poke(0.U)
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.busReq.ready.poke(true.B)
      dut.io.busResp.foreach { resp =>
        resp.valid.poke(false.B)
        resp.regId.poke(0.U)
        resp.position.poke(0.U)
        pokeRespMeta(resp, NeoMatDataType.bf16, wideK = false, padMask = 1, last = false)
        resp.data.foreach(_.poke(0.U))
      }

      dut.io.cmdIn.bits.regId.poke(0.U)
      dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.bf16)
      dut.io.cmdIn.bits.wideK.poke(false.B)
      dut.io.cmdIn.bits.addr.poke(16.U)
      dut.io.cmdIn.bits.stride.poke(1.U)
      dut.io.cmdIn.bits.swizzle.poke(0.U)
      dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
      dut.io.cmdIn.bits.zeroPad.wiValidMask.poke(1.U)

      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      dut.io.busReq.valid.expect(true.B)
      dut.io.busReq.bits.position.expect(0.U)
      dut.io.busReq.bits.addr.expect(16.U)
      dut.io.busReq.bits.last.expect(true.B)
      dut.clock.step()

      dut.io.busResp(0).valid.poke(true.B)
      dut.io.busResp(0).regId.poke(0.U)
      dut.io.busResp(0).position.poke(0.U)
      pokeRespMeta(dut.io.busResp(0), NeoMatDataType.bf16, wideK = false, padMask = 1, last = true)
      for (i <- 0 until 16) {
        dut.io.busResp(0).data(i * 2).poke(0x80.U)
        dut.io.busResp(0).data(i * 2 + 1).poke(0x3f.U)
      }
      dut.clock.step()
      dut.io.busResp(0).valid.poke(false.B)

      dut.io.ack.expect(false.B)
      dut.clock.step()
      dut.io.ack.expect(true.B)

      dut.io.re.poke(true.B)
      dut.io.regId.poke(0.U)
      dut.clock.step()

      dut.io.data(0).expect(0.U)
      dut.io.data(1).expect(4.U)
      dut.io.data(2).expect(0.U)
      dut.io.data(3).expect(0.U)
      dut.io.wideData(0).expect(0.U)
      dut.io.wideData(1).expect(4.U)
      dut.io.wideData(32).expect(0.U)
      dut.io.wideData(33).expect(4.U)
    }
  }
}
