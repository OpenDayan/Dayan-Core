/*
 * NeoMat Chisel test metadata
 * Tier: General with waveform capsule
 * Covers: MatTileRegisters blockRows read-control skew for systolic DPArrayTop input timing.
 * Notes: Run with -DemitVcd=1 to inspect per-row delayed io.re/io.regId behavior in trace.vcd.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.Cli.EmitVcd
import org.scalatest.flatspec.AnyFlatSpec

class MatTileRegistersSpec_Systolic extends AnyFlatSpec with rvtng.IsolatedChiselSim with EmitVcd {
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

  behavior of "MatTileRegistersSpec_Systolic"

  private def pokeIdle(dut: MatTileRegisters): Unit = {
    dut.io.re.poke(false.B)
    dut.io.regId.poke(0.U)
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.busReq.ready.poke(true.B)
    dut.io.cmdIn.bits.regId.poke(0.U)
    dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.fp4)
    dut.io.cmdIn.bits.wideK.poke(true.B)
    dut.io.cmdIn.bits.addr.poke(0.U)
    dut.io.cmdIn.bits.stride.poke(1.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
    dut.io.cmdIn.bits.zeroPad.wiValidMask.poke(0xffff.U)
    dut.io.cmdIn.bits.scale.enable.poke(false.B)
    dut.io.cmdIn.bits.scale.addr.poke(0.U)
    dut.io.cmdIn.bits.scale.stride.poke(0.U)
    dut.io.cmdIn.bits.scale.zeroPad.hiValid.poke(true.B)
    dut.io.cmdIn.bits.scale.zeroPad.wiValidMask.poke(0xffff.U)
    dut.io.busResp.foreach { resp =>
      resp.valid.poke(false.B)
      resp.regId.poke(0.U)
      resp.position.poke(0.U)
      resp.dataType.poke(NeoMatDataType.fp4)
      resp.wideK.poke(true.B)
      resp.zeroPad.hiValid.poke(true.B)
      resp.zeroPad.wiValidMask.poke(0xffff.U)
      resp.last.poke(false.B)
      resp.data.foreach(_.poke(0.U))
    }
  }

  private def writeWideTile(
    dut: MatTileRegisters,
    regId: Int,
    lowBase: Int,
    highBase: Int,
    logicalRows: Int = params.cM
  ): Unit = {
    val transactionCount = (logicalRows + params.busChannel - 1) / params.busChannel
    val positionCount = transactionCount * 2
    for (pos <- 0 until positionCount) {
      for (channel <- 0 until params.busChannel) {
        val row = (pos / 2) * params.busChannel + channel
        val value = if ((pos & 1) == 0) lowBase + row else highBase + row
        val resp = dut.io.busResp(channel)
        resp.valid.poke(true.B)
        resp.regId.poke(regId.U)
        resp.position.poke(pos.U)
        resp.dataType.poke(NeoMatDataType.fp4)
        resp.wideK.poke(true.B)
        resp.zeroPad.hiValid.poke(true.B)
        resp.zeroPad.wiValidMask.poke(0xffff.U)
        resp.last.poke((pos == positionCount - 1).B)
        resp.data(0).poke(value.U)
      }
      dut.clock.step()
    }
    dut.io.busResp.foreach(_.valid.poke(false.B))
    dut.clock.step()
  }

  private def expectedLow(regId: Int, row: Int): Int =
    (if (regId == 0) 0x10 else 0x40) + row

  private def expectedHigh(regId: Int, row: Int): Int =
    (if (regId == 0) 0x80 else 0xc0) + row

  private def expectRow(dut: MatTileRegisters, row: Int, regId: Int): Unit = {
    dut.io.data(row).expect(expectedLow(regId, row).U)
    dut.io.wideData(row * 2).expect(expectedLow(regId, row).U)
    dut.io.wideData(row * 2 + 1).expect(expectedHigh(regId, row).U)
  }

  it should "blockRows4 skew read control and emit waveform" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTileRegisters(
      params,
      log2CountXTile = 1,
      dataWidth = params.cM * params.cK,
      enableLaneMask = true,
      blockRows = 4
    )) { dut =>
      pokeIdle(dut)
      dut.clock.step(2)

      writeWideTile(dut, regId = 0, lowBase = 0x10, highBase = 0x80)
      writeWideTile(dut, regId = 1, lowBase = 0x40, highBase = 0xc0)
      dut.clock.step(2)

      val readSeq = Seq(0, 1, 0, 1, 0, 1)
      for (cycle <- readSeq.indices) {
        dut.io.re.poke(true.B)
        dut.io.regId.poke(readSeq(cycle).U)
        dut.clock.step()

        if (cycle >= 3) {
          for (row <- 0 until params.cM) {
            val segment = row / 4
            expectRow(dut, row, readSeq(cycle - segment))
          }
        }
      }

      dut.io.re.poke(false.B)
      dut.clock.step(4)
    }
  }

  it should "preserve legacy same-cycle reads when blockRows is zero" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTileRegisters(
      params,
      log2CountXTile = 1,
      dataWidth = params.cM * params.cK,
      enableLaneMask = true,
      blockRows = 0
    )) { dut =>
      pokeIdle(dut)
      dut.clock.step(2)

      writeWideTile(dut, regId = 0, lowBase = 0x10, highBase = 0x80)
      writeWideTile(dut, regId = 1, lowBase = 0x40, highBase = 0xc0)

      for (regId <- Seq(0, 1, 0, 1)) {
        dut.io.re.poke(true.B)
        dut.io.regId.poke(regId.U)
        dut.clock.step()
        for (row <- 0 until params.cM) {
          expectRow(dut, row, regId)
        }
      }
    }
  }

  it should "skew an eight-row B tile by zero and one cycles" in {
    val logicalRows = 8
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTileRegisters(
      params,
      log2CountXTile = 1,
      dataWidth = logicalRows * params.cK,
      enableLaneMask = false,
      blockRows = 4
    )) { dut =>
      pokeIdle(dut)
      dut.clock.step(2)

      writeWideTile(dut, regId = 0, lowBase = 0x10, highBase = 0x80,
        logicalRows = logicalRows)
      writeWideTile(dut, regId = 1, lowBase = 0x40, highBase = 0xc0,
        logicalRows = logicalRows)

      val readSeq = Seq(0, 1, 0, 1)
      for (cycle <- readSeq.indices) {
        dut.io.re.poke(true.B)
        dut.io.regId.poke(readSeq(cycle).U)
        dut.clock.step()

        for (row <- 0 until 4) {
          expectRow(dut, row, readSeq(cycle))
        }
        if (cycle >= 1) {
          for (row <- 4 until logicalRows) {
            expectRow(dut, row, readSeq(cycle - 1))
          }
        }
      }
    }
  }

  it should "advance read bubbles in physical time without mixing wide-data history" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTileRegisters(
      params,
      log2CountXTile = 1,
      dataWidth = params.cM * params.cK,
      enableLaneMask = true,
      blockRows = 4
    )) { dut =>
      pokeIdle(dut)
      dut.clock.step(2)

      writeWideTile(dut, regId = 0, lowBase = 0x10, highBase = 0x80)
      writeWideTile(dut, regId = 1, lowBase = 0x40, highBase = 0xc0)

      val requests = Seq(Some(0), None, Some(1), Some(0), None, Some(1), Some(0), None)
      val heldRegId = Array.fill[Option[Int]](4)(None)
      for (cycle <- requests.indices) {
        dut.io.re.poke(requests(cycle).nonEmpty.B)
        // Poison regId on a bubble so a mistakenly compressed or ungated delay
        // chain cannot accidentally look like the preceding valid request.
        dut.io.regId.poke(requests(cycle).getOrElse(1).U)
        dut.clock.step()

        for (segment <- 0 until 4) {
          val sourceCycle = cycle - segment
          if (sourceCycle >= 0) {
            requests(sourceCycle).foreach { regId => heldRegId(segment) = Some(regId) }
          }
          heldRegId(segment).foreach { regId =>
            for (row <- segment * 4 until (segment + 1) * 4) {
              expectRow(dut, row, regId)
            }
          }
        }
      }
    }
  }

  it should "reject early same-slot refill and allow it after the skew chain drains" in {
    val thrown = intercept[Exception] {
      NeomatSramTestUtils.resetSramProtoDefinitions()
      simulate(new MatTileRegisters(
        params,
        log2CountXTile = 1,
        dataWidth = params.cM * params.cK,
        enableLaneMask = true,
        blockRows = 4
      )) { dut =>
        pokeIdle(dut)
        dut.clock.step(2)

        dut.io.re.poke(true.B)
        dut.io.regId.poke(0.U)
        dut.clock.step()
        dut.io.re.poke(false.B)

        // Delay tap 1 still owns slot 0 in this cycle.
        dut.io.cmdIn.bits.regId.poke(0.U)
        dut.io.cmdIn.valid.poke(true.B)
        dut.io.cmdIn.ready.expect(true.B)
        dut.clock.step()
      }
    }
    assert(thrown.getMessage != null)

    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTileRegisters(
      params,
      log2CountXTile = 1,
      dataWidth = params.cM * params.cK,
      enableLaneMask = true,
      blockRows = 4
    )) { dut =>
      pokeIdle(dut)
      dut.clock.step(2)

      dut.io.re.poke(true.B)
      dut.io.regId.poke(0.U)
      dut.clock.step()
      dut.io.re.poke(false.B)
      dut.clock.step(3)

      // maxReadDelay is three: after three physical bubbles no delayed SRAM
      // bank can still be sampling the old slot owner.
      dut.io.cmdIn.bits.regId.poke(0.U)
      dut.io.cmdIn.valid.poke(true.B)
      dut.io.cmdIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)
    }
  }
}
