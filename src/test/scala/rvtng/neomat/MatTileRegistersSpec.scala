/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: tile-register load sequencing, masks, FP4 wide-K layout, and BF16 storage expansion.
 * Notes: Tail/mask cases are regression-sensitive; fold duplicates into layout scenarios.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatTileRegistersSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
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
    NeomatSramTestUtils.resetSramProtoDefinitions()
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

  it should "clear stale invalid lanes when a physical slot is reused by a masked load" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTileRegisters(params, log2CountXTile = 1, dataWidth = 16)) { dut =>
      dut.io.re.poke(false.B)
      dut.io.regId.poke(0.U)
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.busReq.ready.poke(true.B)
      dut.io.busResp.foreach { resp =>
        resp.valid.poke(false.B)
        resp.regId.poke(0.U)
        resp.position.poke(0.U)
        pokeRespMeta(resp, NeoMatDataType.fp8E4M3, wideK = false,
          padMask = 0xffff, last = false)
        resp.data.foreach(_.poke(0.U))
      }

      def issue(mask: BigInt, addr: BigInt): Unit = {
        dut.io.cmdIn.bits.regId.poke(0.U)
        dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.fp8E4M3)
        dut.io.cmdIn.bits.wideK.poke(false.B)
        dut.io.cmdIn.bits.addr.poke(addr.U)
        dut.io.cmdIn.bits.stride.poke(1.U)
        dut.io.cmdIn.bits.swizzle.poke(0.U)
        dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
        dut.io.cmdIn.bits.zeroPad.wiValidMask.poke(mask.U)
        dut.io.cmdIn.bits.scale.enable.poke(false.B)
        dut.io.cmdIn.bits.scale.addr.poke(0.U)
        dut.io.cmdIn.bits.scale.stride.poke(0.U)
        dut.io.cmdIn.bits.scale.zeroPad.hiValid.poke(true.B)
        dut.io.cmdIn.bits.scale.zeroPad.wiValidMask.poke(mask.U)
        dut.io.cmdIn.valid.poke(true.B)
        var guard = 0
        while (!dut.io.cmdIn.ready.peek().litToBoolean && guard < 100) {
          dut.clock.step()
          guard += 1
        }
        assert(guard < 100, "tile command did not become ready")
        dut.clock.step()
        dut.io.cmdIn.valid.poke(false.B)
      }

      def respondTwoChunks(mask: BigInt, valueBase: Int): Unit = {
        for (chunk <- 0 until 2) {
          var guard = 0
          while (!dut.io.busReq.valid.peek().litToBoolean && guard < 100) {
            dut.clock.step()
            guard += 1
          }
          assert(guard < 100, s"tile chunk $chunk request did not appear")
          dut.io.busReq.bits.position.expect(chunk.U)
          val localMask = (mask >> (chunk * params.busChannel)) & 0xff
          dut.io.busReq.bits.portMask.expect(localMask.U)
          val last = dut.io.busReq.bits.last.peek().litToBoolean

          for (port <- 0 until params.busChannel) {
            val active = localMask.testBit(port)
            val resp = dut.io.busResp(port)
            resp.valid.poke(active.B)
            resp.regId.poke(0.U)
            resp.position.poke(chunk.U)
            pokeRespMeta(resp, NeoMatDataType.fp8E4M3, wideK = false,
              padMask = mask, last = last)
            // Invalid response channels carry poison even though valid is low.
            resp.data(0).poke((if (active) valueBase + chunk * 8 + port else 0xee).U)
          }
          dut.clock.step()
          dut.io.busResp.foreach(_.valid.poke(false.B))
        }

        var guard = 0
        while (!dut.io.ack.peek().litToBoolean && guard < 100) {
          dut.clock.step()
          guard += 1
        }
        assert(guard < 100, "tile load did not acknowledge")
      }

      issue(mask = 0xffff, addr = 0x10)
      respondTwoChunks(mask = 0xffff, valueBase = 1)

      // Reuse the same physical slot with lanes 6..10 valid. Every other lane
      // held non-zero data from the previous owner and must become zero.
      val partialMask = BigInt(0x07c0)
      issue(mask = partialMask, addr = 0x40)
      respondTwoChunks(mask = partialMask, valueBase = 0x40)

      dut.io.re.poke(true.B)
      dut.io.regId.poke(0.U)
      dut.clock.step()
      dut.io.re.poke(false.B)
      for (lane <- 0 until params.cM) {
        val expected = if (partialMask.testBit(lane)) 0x40 + lane else 0
        dut.io.data(lane).expect(expected.U)
      }
    }
  }

  it should "issue two continuous K groups for FP4 wide-K loads" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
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

      dut.io.cmdIn.bits.regId.poke(1.U)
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
          dut.io.busResp(c).regId.poke(1.U)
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
      dut.io.ackRegId.expect(1.U)

      dut.io.re.poke(true.B)
      dut.io.regId.poke(1.U)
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
    NeomatSramTestUtils.resetSramProtoDefinitions()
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
      dut.io.ackRegId.expect(0.U)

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
    NeomatSramTestUtils.resetSramProtoDefinitions()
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
      dut.io.ackRegId.expect(0.U)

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

  it should "read one four-row spatial group per physical cycle without widening the data path" in {
    val skewParams = MatParams(
      addrWidth = 8,
      MNKWidth = 8,
      sM = 1,
      sN = 1,
      sK = 1,
      cM = 16,
      cN = 8,
      cK = 1,
      busChannel = 8,
      channelWidth = 1
    )
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTileRegisters(
      skewParams,
      log2CountXTile = 1,
      dataWidth = 16,
      enableLaneMask = false,
      blockRows = 4
    )) { dut =>
      dut.io.re.poke(false.B)
      dut.io.regId.poke(0.U)
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.busReq.ready.poke(true.B)
      dut.io.busResp.foreach { resp =>
        resp.valid.poke(false.B)
        resp.regId.poke(0.U)
        resp.position.poke(0.U)
        pokeRespMeta(resp, NeoMatDataType.fp8E4M3,
          wideK = false, padMask = 0xffff, last = false)
        resp.data(0).poke(0.U)
      }

      def loadSlot(slot: Int, base: Int): Unit = {
        dut.io.cmdIn.bits.regId.poke(slot.U)
        dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.fp8E4M3)
        dut.io.cmdIn.bits.wideK.poke(false.B)
        dut.io.cmdIn.bits.addr.poke(0.U)
        dut.io.cmdIn.bits.stride.poke(1.U)
        dut.io.cmdIn.bits.swizzle.poke(0.U)
        dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
        dut.io.cmdIn.bits.zeroPad.wiValidMask.poke("hffff".U)
        dut.io.cmdIn.bits.scale.enable.poke(false.B)
        dut.io.cmdIn.bits.scale.addr.poke(0.U)
        dut.io.cmdIn.bits.scale.stride.poke(0.U)
        dut.io.cmdIn.bits.scale.zeroPad.hiValid.poke(true.B)
        dut.io.cmdIn.bits.scale.zeroPad.wiValidMask.poke("hffff".U)
        dut.io.cmdIn.valid.poke(true.B)
        while (!dut.io.cmdIn.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cmdIn.valid.poke(false.B)

        for (position <- 0 until 2) {
          dut.io.busReq.valid.expect(true.B)
          dut.io.busReq.bits.position.expect(position.U)
          for (port <- 0 until skewParams.busChannel) {
            val resp = dut.io.busResp(port)
            resp.valid.poke(true.B)
            resp.regId.poke(slot.U)
            resp.position.poke(position.U)
            pokeRespMeta(resp, NeoMatDataType.fp8E4M3,
              wideK = false, padMask = 0xffff, last = position == 1)
            resp.data(0).poke((base + position * skewParams.busChannel + port).U)
          }
          dut.clock.step()
        }
        dut.io.busResp.foreach(_.valid.poke(false.B))
        var guard = 0
        while (!dut.io.ack.peek().litToBoolean && guard < 20) {
          dut.clock.step()
          guard += 1
        }
        assert(guard < 20, s"slot $slot load did not acknowledge")
        dut.clock.step()
      }

      loadSlot(slot = 0, base = 1)
      loadSlot(slot = 1, base = 101)

      def expectRows(range: Range, base: Int): Unit = {
        range.foreach(row => dut.io.data(row).expect((base + row).U))
      }

      dut.io.re.poke(true.B)
      dut.io.regId.poke(0.U)
      dut.clock.step()

      dut.io.regId.poke(1.U)
      dut.clock.step()
      expectRows(0 until 4, 101)
      expectRows(4 until 8, 1)

      dut.io.re.poke(false.B)
      dut.clock.step()
      expectRows(4 until 8, 101)
      expectRows(8 until 12, 1)

      dut.clock.step()
      expectRows(8 until 12, 101)
      expectRows(12 until 16, 1)

      dut.clock.step()
      expectRows(12 until 16, 101)
    }
  }
}
