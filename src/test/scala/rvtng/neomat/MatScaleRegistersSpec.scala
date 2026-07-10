/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: static scale prefetch windows, slot layout, padding identity scales, flush races, and tail-lane handling.
 * Notes: Prefer folding new scale bugs into parameterized window scenarios instead of appending one-off scripts.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatScaleRegistersSpec extends AnyFlatSpec with ChiselSim {
  private val params = MatParams(
    addrWidth = 12,
    MNKWidth = 8,
    sM = 2,
    sN = 2,
    sK = 2,
    cM = 4,
    cN = 2,
    cK = 4,
    busChannel = 2,
    channelWidth = 8
  )

  private def e8m0Exp(raw: Int): Int = raw - 127

  private def initIO(dut: MatScaleRegisters): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdIn.bits.regId.poke(0.U)
    dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.mxfp8E4M3)
    dut.io.cmdIn.bits.wideK.poke(false.B)
    dut.io.cmdIn.bits.addr.poke(0.U)
    dut.io.cmdIn.bits.stride.poke(0.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
    dut.io.cmdIn.bits.zeroPad.wiValidMask.poke(((BigInt(1) << params.cM) - 1).U)
    dut.io.cmdIn.bits.scale.enable.poke(false.B)
    dut.io.cmdIn.bits.scale.addr.poke(0.U)
    dut.io.cmdIn.bits.scale.stride.poke(0.U)
    dut.io.cmdIn.bits.scale.zeroPad.hiValid.poke(true.B)
    dut.io.cmdIn.bits.scale.zeroPad.wiValidMask.poke(((BigInt(1) << params.cM) - 1).U)
    dut.io.cmdIn.bits.scale.windowStart.poke(false.B)
    dut.io.cmdIn.bits.scale.windowLast.poke(false.B)
    dut.io.cmdIn.bits.scale.windowBaseAddr.poke(0.U)
    dut.io.cmdIn.bits.scale.rowStride.poke(0.U)
    dut.io.cmdIn.bits.scale.activeRows.poke(0.U)
    dut.io.cmdIn.bits.scale.activeKGroups.poke(0.U)
    dut.io.cmdIn.bits.scale.windowCmdCount.poke(0.U)
    dut.io.cmdIn.bits.scale.rowValidMask.poke(0.U)
    dut.io.busReq.ready.poke(false.B)
    dut.io.busResp.foreach { resp =>
      resp.valid.poke(false.B)
      resp.regId.poke(0.U)
      resp.position.poke(0.U)
      resp.dataType.poke(NeoMatDataType.mxfp8E4M3)
      resp.wideK.poke(false.B)
      resp.zeroPad.hiValid.poke(true.B)
      resp.zeroPad.wiValidMask.poke(((BigInt(1) << params.cM) - 1).U)
      resp.last.poke(false.B)
      resp.data.foreach(_.poke(0.U))
    }
    dut.io.re.poke(false.B)
    dut.io.regId.poke(0.U)
    dut.io.flush.poke(false.B)
    dut.io.release.poke(false.B)
  }

  private def issueScaleCmd(
    dut: MatScaleRegisters,
    slot: Int,
    windowStart: Boolean,
    windowLast: Boolean,
    baseAddr: Int,
    rowStride: Int,
    activeRows: Int,
    activeKGroups: Int,
    rowMask: BigInt,
    scaleEnable: Boolean = true
  ): Unit = {
    dut.io.cmdIn.bits.regId.poke(slot.U)
    dut.io.cmdIn.bits.scale.enable.poke(scaleEnable.B)
    dut.io.cmdIn.bits.scale.windowStart.poke(windowStart.B)
    dut.io.cmdIn.bits.scale.windowLast.poke(windowLast.B)
    dut.io.cmdIn.bits.scale.windowBaseAddr.poke(baseAddr.U)
    dut.io.cmdIn.bits.scale.rowStride.poke(rowStride.U)
    dut.io.cmdIn.bits.scale.activeRows.poke(activeRows.U)
    dut.io.cmdIn.bits.scale.activeKGroups.poke(activeKGroups.U)
    dut.io.cmdIn.bits.scale.windowCmdCount.poke((activeKGroups * activeRows).U)
    dut.io.cmdIn.bits.scale.rowValidMask.poke(rowMask.U)
    dut.io.cmdIn.valid.poke(true.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdIn.bits.scale.enable.poke(false.B)
    dut.io.cmdIn.bits.scale.windowStart.poke(false.B)
    dut.io.cmdIn.bits.scale.windowLast.poke(false.B)
  }

  private def issueWindowCmds(
    dut: MatScaleRegisters,
    slots: Int,
    baseAddr: Int,
    rowStride: Int,
    activeRows: Int,
    activeKGroups: Int,
    rowMask: BigInt
  ): Unit = {
    for (slot <- 0 until slots) {
      issueScaleCmd(
        dut,
        slot = slot,
        windowStart = slot == 0,
        windowLast = slot == slots - 1,
        baseAddr = baseAddr,
        rowStride = rowStride,
        activeRows = activeRows,
        activeKGroups = activeKGroups,
        rowMask = rowMask
      )
    }
  }

  private def serveAWindowRequests(dut: MatScaleRegisters, expectedRequests: Int): Unit = {
    dut.io.busReq.ready.poke(true.B)
    for (_ <- 0 until expectedRequests) {
      var waitCycles = 0
      while (!dut.io.busReq.valid.peek().litToBoolean) {
        dut.clock.step()
        waitCycles += 1
        assert(waitCycles < 40, "timed out waiting for A scale prefetch request")
      }
      val pos = dut.io.busReq.bits.position.peek().litValue.toInt
      val rowBase = pos >> 1
      val kBeat = pos & 1
      dut.clock.step()
      dut.io.busReq.ready.poke(false.B)

      for (c <- 0 until params.busChannel) {
        val row = rowBase + c
        dut.io.busResp(c).valid.poke((row < params.sM * params.cM).B)
        dut.io.busResp(c).position.poke(pos.U)
        dut.io.busResp(c).last.poke(false.B)
        for (i <- 0 until params.channelWidth) {
          val raw = if (i < params.sK && kBeat == 0) 0x80 + row * 4 + i else 0x7f
          dut.io.busResp(c).data(i).poke(raw.U)
        }
      }
      dut.clock.step()
      dut.io.busResp.foreach(_.valid.poke(false.B))
      dut.io.busReq.ready.poke(true.B)
    }
    dut.io.busReq.ready.poke(false.B)
  }

  private def serveBWindowRequests(dut: MatScaleRegisters, expectedRequests: Int): Unit = {
    dut.io.busReq.ready.poke(true.B)
    for (_ <- 0 until expectedRequests) {
      var waitCycles = 0
      while (!dut.io.busReq.valid.peek().litToBoolean) {
        dut.clock.step()
        waitCycles += 1
        assert(waitCycles < 40, "timed out waiting for B scale prefetch request")
      }
      val pos = dut.io.busReq.bits.position.peek().litValue.toInt
      val rowBase = pos >> 1
      dut.clock.step()
      dut.io.busReq.ready.poke(false.B)

      for (c <- 0 until params.busChannel) {
        val row = rowBase + c
        dut.io.busResp(c).valid.poke((row < params.sN * params.cN).B)
        dut.io.busResp(c).position.poke(pos.U)
        dut.io.busResp(c).last.poke(false.B)
        for (i <- 0 until params.channelWidth) {
          val raw = if (i < params.sK) 0x90 + row * 4 + i else 0x7f
          dut.io.busResp(c).data(i).poke(raw.U)
        }
      }
      dut.clock.step()
      dut.io.busResp.foreach(_.valid.poke(false.B))
      dut.io.busReq.ready.poke(true.B)
    }
    dut.io.busReq.ready.poke(false.B)
  }

  private def waitForAcks(dut: MatScaleRegisters, count: Int): Unit = {
    var seen = 0
    var cycles = 0
    while (seen < count && cycles < 80) {
      if (dut.io.localAck.peek().litToBoolean) {
        seen += 1
      }
      dut.clock.step()
      cycles += 1
    }
    assert(seen == count, s"expected $count scale acks, got $seen")
  }

  private def releaseWindow(dut: MatScaleRegisters, count: Int): Unit = {
    for (_ <- 0 until count) {
      dut.io.release.poke(true.B)
      dut.clock.step()
    }
    dut.io.release.poke(false.B)
  }

  private def readSlot(dut: MatScaleRegisters, slot: Int): Unit = {
    dut.io.regId.poke(slot.U)
    dut.io.re.poke(true.B)
    dut.clock.step()
    dut.io.re.poke(false.B)
  }

  behavior of "MatScaleRegisters static prefetch"

  it should "prefetch a full A scale window and ack each accepted load" in {
    val rows = params.sM * params.cM
    val slots = params.sM * params.sK
    val rowMask = (BigInt(1) << rows) - 1

    simulate(new MatScaleRegisters(params, params.log2CountATile, params.cM, isA = true)) { dut =>
      initIO(dut)
      issueWindowCmds(dut, slots, baseAddr = 0x100, rowStride = params.channelWidth,
        activeRows = rows, activeKGroups = params.sK, rowMask = rowMask)

      serveAWindowRequests(dut, expectedRequests = rows / params.busChannel)
      waitForAcks(dut, slots)

      readSlot(dut, slot = 0)
      dut.io.data(0).expect(e8m0Exp(0x80).S(9.W))
      dut.io.data(3).expect(e8m0Exp(0x8c).S(9.W))

      readSlot(dut, slot = 1)
      dut.io.data(0).expect(e8m0Exp(0x90).S(9.W))
      dut.io.data(3).expect(e8m0Exp(0x9c).S(9.W))

      readSlot(dut, slot = 2)
      dut.io.data(0).expect(e8m0Exp(0x81).S(9.W))
      dut.io.data(3).expect(e8m0Exp(0x8d).S(9.W))
    }
  }

  it should "prefetch a full B scale window with B slot layout" in {
    val rows = params.sN * params.cN
    val slots = params.sN * params.sK
    val rowMask = (BigInt(1) << rows) - 1

    simulate(new MatScaleRegisters(params, params.log2CountBTile, params.cN, isA = false)) { dut =>
      initIO(dut)
      issueWindowCmds(dut, slots, baseAddr = 0x180, rowStride = params.channelWidth,
        activeRows = rows, activeKGroups = params.sK, rowMask = rowMask)

      serveBWindowRequests(dut, expectedRequests = rows / params.busChannel)
      waitForAcks(dut, slots)

      readSlot(dut, slot = 0)
      dut.io.data(0).expect(e8m0Exp(0x90).S(9.W))
      dut.io.data(1).expect(e8m0Exp(0x94).S(9.W))

      readSlot(dut, slot = 1)
      dut.io.data(0).expect(e8m0Exp(0x91).S(9.W))
      dut.io.data(1).expect(e8m0Exp(0x95).S(9.W))

      readSlot(dut, slot = 2)
      dut.io.data(0).expect(e8m0Exp(0x98).S(9.W))
      dut.io.data(1).expect(e8m0Exp(0x9c).S(9.W))
    }
  }

  it should "return identity scale for A padding-invalid rows" in {
    val rows = params.sM * params.cM
    val slots = params.sM * params.sK
    val rowMask = BigInt("11110011", 2)

    simulate(new MatScaleRegisters(params, params.log2CountATile, params.cM, isA = true)) { dut =>
      initIO(dut)
      issueWindowCmds(dut, slots, baseAddr = 0x200, rowStride = params.channelWidth,
        activeRows = rows, activeKGroups = params.sK, rowMask = rowMask)

      serveAWindowRequests(dut, expectedRequests = 3)
      waitForAcks(dut, slots)

      readSlot(dut, slot = 0)
      dut.io.data(0).expect(e8m0Exp(0x80).S(9.W))
      dut.io.data(1).expect(e8m0Exp(0x84).S(9.W))
      dut.io.data(2).expect(0.S(9.W))
      dut.io.data(3).expect(0.S(9.W))
    }
  }

  it should "delay A-window ack until every expected lane response is written" in {
    val rows = params.sM * params.cM
    val slots = params.sM * params.sK
    val rowMask = (BigInt(1) << rows) - 1

    def pokeScaleResp(dut: MatScaleRegisters, channel: Int, pos: Int, row: Int): Unit = {
      dut.io.busResp(channel).valid.poke(true.B)
      dut.io.busResp(channel).position.poke(pos.U)
      dut.io.busResp(channel).last.poke(false.B)
      for (i <- 0 until params.channelWidth) {
        val raw = if (i < params.sK) 0x80 + row * 4 + i else 0x7f
        dut.io.busResp(channel).data(i).poke(raw.U)
      }
    }

    simulate(new MatScaleRegisters(params, params.log2CountATile, params.cM, isA = true)) { dut =>
      initIO(dut)
      issueWindowCmds(dut, slots, baseAddr = 0x100, rowStride = params.channelWidth,
        activeRows = rows, activeKGroups = params.sK, rowMask = rowMask)

      dut.io.busReq.ready.poke(true.B)
      for (req <- 0 until rows / params.busChannel) {
        var waitCycles = 0
        while (!dut.io.busReq.valid.peek().litToBoolean) {
          dut.clock.step()
          waitCycles += 1
          assert(waitCycles < 40, "timed out waiting for A scale prefetch request")
        }
        val pos = dut.io.busReq.bits.position.peek().litValue.toInt
        val rowBase = pos >> 1
        dut.clock.step()
        dut.io.busReq.ready.poke(false.B)

        if (req == rows / params.busChannel - 1) {
          pokeScaleResp(dut, channel = 0, pos = pos, row = rowBase)
          dut.clock.step()
          dut.io.busResp.foreach(_.valid.poke(false.B))
          for (_ <- 0 until 4) {
            dut.io.localAck.expect(false.B)
            dut.clock.step()
          }
          pokeScaleResp(dut, channel = 1, pos = pos, row = rowBase + 1)
        } else {
          for (c <- 0 until params.busChannel) {
            pokeScaleResp(dut, channel = c, pos = pos, row = rowBase + c)
          }
        }

        dut.clock.step()
        dut.io.busResp.foreach(_.valid.poke(false.B))
        dut.io.busReq.ready.poke(true.B)
      }
      dut.io.busReq.ready.poke(false.B)

      waitForAcks(dut, slots)

      readSlot(dut, slot = 3)
      dut.io.data(3).expect(e8m0Exp(0x80 + 7 * 4 + 1).S(9.W))
    }
  }

  // Regression: stale responses after flush must not pollute the next scale window.
  it should "drop flushed responses and keep the next window clean" in {
    val rows = params.sM * params.cM
    val slots = params.sM * params.sK
    val rowMask = (BigInt(1) << rows) - 1

    simulate(new MatScaleRegisters(params, params.log2CountATile, params.cM, isA = true)) { dut =>
      initIO(dut)
      issueWindowCmds(dut, slots, baseAddr = 0x300, rowStride = params.channelWidth,
        activeRows = rows, activeKGroups = params.sK, rowMask = rowMask)

      dut.io.busReq.ready.poke(true.B)
      while (!dut.io.busReq.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      val stalePos = dut.io.busReq.bits.position.peek().litValue.toInt
      dut.clock.step()
      dut.io.flush.poke(true.B)
      dut.clock.step()
      dut.io.flush.poke(false.B)

      dut.io.busResp(0).valid.poke(true.B)
      dut.io.busResp(0).position.poke(stalePos.U)
      dut.io.busResp(0).data.foreach(_.poke(0xff.U))
      dut.clock.step()
      dut.io.busResp(0).valid.poke(false.B)
      dut.io.busReq.ready.poke(false.B)

      issueWindowCmds(dut, slots, baseAddr = 0x380, rowStride = params.channelWidth,
        activeRows = rows, activeKGroups = params.sK, rowMask = rowMask)
      serveAWindowRequests(dut, expectedRequests = rows / params.busChannel)
      waitForAcks(dut, slots)

      readSlot(dut, slot = 0)
      dut.io.data(0).expect(e8m0Exp(0x80).S(9.W))
    }
  }

  // Regression: a flush racing the last in-flight response must leave the window machinery live.
  it should "not wait forever when flush races the last in-flight response" in {
    val rows = params.sM * params.cM
    val slots = params.sM * params.sK
    val rowMask = (BigInt(1) << rows) - 1

    simulate(new MatScaleRegisters(params, params.log2CountATile, params.cM, isA = true)) { dut =>
      initIO(dut)
      issueWindowCmds(dut, slots, baseAddr = 0x3c0, rowStride = params.channelWidth,
        activeRows = rows, activeKGroups = params.sK, rowMask = rowMask)

      dut.io.busReq.ready.poke(true.B)
      while (!dut.io.busReq.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      val stalePos = dut.io.busReq.bits.position.peek().litValue.toInt
      dut.clock.step()
      dut.io.busReq.ready.poke(false.B)

      for (c <- 0 until params.busChannel) {
        dut.io.busResp(c).valid.poke(true.B)
        dut.io.busResp(c).position.poke(stalePos.U)
        dut.io.busResp(c).data.foreach(_.poke(0xee.U))
      }
      dut.io.flush.poke(true.B)
      dut.clock.step()
      dut.io.flush.poke(false.B)
      dut.io.busResp.foreach(_.valid.poke(false.B))

      issueWindowCmds(dut, slots, baseAddr = 0x440, rowStride = params.channelWidth,
        activeRows = rows, activeKGroups = params.sK, rowMask = rowMask)
      serveAWindowRequests(dut, expectedRequests = rows / params.busChannel)
      waitForAcks(dut, slots)

      readSlot(dut, slot = 0)
      dut.io.data(0).expect(e8m0Exp(0x80).S(9.W))
    }
  }

  // Regression: accepted-lane accounting must reset between back-to-back scale windows.
  it should "retire back-to-back windows without carrying accepted counts across windows" in {
    val rows = params.sM * params.cM
    val slots = params.sM * params.sK
    val rowMask = (BigInt(1) << rows) - 1

    simulate(new MatScaleRegisters(params, params.log2CountATile, params.cM, isA = true)) { dut =>
      initIO(dut)
      issueWindowCmds(dut, slots, baseAddr = 0x400, rowStride = params.channelWidth,
        activeRows = rows, activeKGroups = params.sK, rowMask = rowMask)
      serveAWindowRequests(dut, expectedRequests = rows / params.busChannel)
      waitForAcks(dut, slots)
      releaseWindow(dut, slots)
      dut.clock.step(2)

      issueWindowCmds(dut, slots, baseAddr = 0x480, rowStride = params.channelWidth,
        activeRows = rows, activeKGroups = params.sK, rowMask = rowMask)
      serveAWindowRequests(dut, expectedRequests = rows / params.busChannel)
      waitForAcks(dut, slots)
      releaseWindow(dut, slots)
      dut.clock.step(2)

      dut.io.cmdIn.bits.scale.enable.poke(true.B)
      dut.io.cmdIn.bits.scale.windowStart.poke(true.B)
      dut.io.cmdIn.bits.scale.windowLast.poke(false.B)
      dut.io.cmdIn.bits.scale.windowBaseAddr.poke(0x500.U)
      dut.io.cmdIn.bits.scale.rowStride.poke(params.channelWidth.U)
      dut.io.cmdIn.bits.scale.activeRows.poke(rows.U)
      dut.io.cmdIn.bits.scale.activeKGroups.poke(params.sK.U)
      dut.io.cmdIn.bits.scale.rowValidMask.poke(rowMask.U)
      dut.io.cmdIn.valid.poke(true.B)

      var cycles = 0
      while (!dut.io.cmdIn.ready.peek().litToBoolean && cycles < 20) {
        dut.clock.step()
        cycles += 1
      }
      assert(dut.io.cmdIn.ready.peek().litToBoolean,
        "a third scale window should be accepted after two normal retirements")
    }
  }

  // Regression: default-parameter A scale tails are stored in the last slot instead of being dropped.
  it should "preserve default A-window tail lanes in the last scale slot" in {
    val p = MatParams()
    val rows = p.sM * p.cM
    val slots = p.sM * p.sK
    val rowMask = (BigInt(1) << rows) - 1

    def rawFor(row: Int, k: Int): Int = 0x80 + ((row * 17 + k) & 0x7f)

    simulate(new MatScaleRegisters(p, p.log2CountATile, p.cM, isA = true)) { dut =>
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.cmdIn.bits.regId.poke(0.U)
      dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.mxfp8E4M3)
      dut.io.cmdIn.bits.wideK.poke(false.B)
      dut.io.cmdIn.bits.addr.poke(0.U)
      dut.io.cmdIn.bits.stride.poke(0.U)
      dut.io.cmdIn.bits.swizzle.poke(0.U)
      dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
      dut.io.cmdIn.bits.zeroPad.wiValidMask.poke(((BigInt(1) << p.cM) - 1).U)
      dut.io.cmdIn.bits.scale.enable.poke(false.B)
      dut.io.cmdIn.bits.scale.addr.poke(0.U)
      dut.io.cmdIn.bits.scale.stride.poke(0.U)
      dut.io.cmdIn.bits.scale.zeroPad.hiValid.poke(true.B)
      dut.io.cmdIn.bits.scale.zeroPad.wiValidMask.poke(((BigInt(1) << p.cM) - 1).U)
      dut.io.cmdIn.bits.scale.windowStart.poke(false.B)
      dut.io.cmdIn.bits.scale.windowLast.poke(false.B)
      dut.io.cmdIn.bits.scale.windowBaseAddr.poke(0.U)
      dut.io.cmdIn.bits.scale.rowStride.poke(0.U)
      dut.io.cmdIn.bits.scale.activeRows.poke(0.U)
      dut.io.cmdIn.bits.scale.activeKGroups.poke(0.U)
      dut.io.cmdIn.bits.scale.windowCmdCount.poke(0.U)
      dut.io.cmdIn.bits.scale.rowValidMask.poke(0.U)
      dut.io.busReq.ready.poke(false.B)
      dut.io.busResp.foreach { resp =>
        resp.valid.poke(false.B)
        resp.regId.poke(0.U)
        resp.position.poke(0.U)
        resp.dataType.poke(NeoMatDataType.mxfp8E4M3)
        resp.wideK.poke(false.B)
        resp.zeroPad.hiValid.poke(true.B)
        resp.zeroPad.wiValidMask.poke(((BigInt(1) << p.cM) - 1).U)
        resp.last.poke(false.B)
        resp.data.foreach(_.poke(0.U))
      }
      dut.io.re.poke(false.B)
      dut.io.regId.poke(0.U)
      dut.io.flush.poke(false.B)
      dut.io.release.poke(false.B)

      for (slot <- 0 until slots) {
        dut.io.cmdIn.bits.regId.poke(slot.U)
        dut.io.cmdIn.bits.scale.enable.poke(true.B)
        dut.io.cmdIn.bits.scale.windowStart.poke((slot == 0).B)
        dut.io.cmdIn.bits.scale.windowLast.poke((slot == slots - 1).B)
        dut.io.cmdIn.bits.scale.windowBaseAddr.poke(0x1000.U)
        dut.io.cmdIn.bits.scale.rowStride.poke(p.channelWidth.U)
        dut.io.cmdIn.bits.scale.activeRows.poke(rows.U)
        dut.io.cmdIn.bits.scale.activeKGroups.poke(p.sK.U)
        dut.io.cmdIn.bits.scale.windowCmdCount.poke(slots.U)
        dut.io.cmdIn.bits.scale.rowValidMask.poke(rowMask.U)
        dut.io.cmdIn.valid.poke(true.B)
        while (!dut.io.cmdIn.ready.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.clock.step()
      }
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.cmdIn.bits.scale.enable.poke(false.B)
      dut.io.cmdIn.bits.scale.windowStart.poke(false.B)
      dut.io.cmdIn.bits.scale.windowLast.poke(false.B)

      dut.io.busReq.ready.poke(true.B)
      for (_ <- 0 until rows / p.busChannel) {
        var waitCycles = 0
        while (!dut.io.busReq.valid.peek().litToBoolean) {
          dut.clock.step()
          waitCycles += 1
          assert(waitCycles < 80, "timed out waiting for default A scale prefetch request")
        }
        val pos = dut.io.busReq.bits.position.peek().litValue.toInt
        val rowBase = pos >> 1
        dut.clock.step()
        dut.io.busReq.ready.poke(false.B)

        for (c <- 0 until p.busChannel) {
          val row = rowBase + c
          dut.io.busResp(c).valid.poke((row < rows).B)
          dut.io.busResp(c).position.poke(pos.U)
          dut.io.busResp(c).last.poke((rowBase + p.busChannel >= rows).B)
          for (k <- 0 until p.channelWidth) {
            val raw = if (k < p.sK) rawFor(row, k) else 0x7f
            dut.io.busResp(c).data(k).poke(raw.U)
          }
        }
        dut.clock.step()
        dut.io.busResp.foreach { resp =>
          resp.valid.poke(false.B)
          resp.last.poke(false.B)
        }
        dut.io.busReq.ready.poke(true.B)
      }
      dut.io.busReq.ready.poke(false.B)

      waitForAcks(dut, slots)

      dut.io.regId.poke(31.U)
      dut.io.re.poke(true.B)
      dut.clock.step()
      dut.io.re.poke(false.B)
      dut.io.data(14).expect(e8m0Exp(rawFor(30, 15)).S(9.W))
      dut.io.data(15).expect(e8m0Exp(rawFor(31, 15)).S(9.W))
    }
  }

  it should "overwrite default A-window tail slots across consecutive K tiles" in {
    val p = MatParams()
    val rows = p.sM * p.cM
    val slots = p.sM * p.sK
    val rowMask = (BigInt(1) << rows) - 1

    def rawFor(window: Int, row: Int, k: Int): Int =
      0x80 + ((window * 41 + row * 17 + k) & 0x7f)

    def initDefault(dut: MatScaleRegisters): Unit = {
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.cmdIn.bits.regId.poke(0.U)
      dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.mxfp8E4M3)
      dut.io.cmdIn.bits.wideK.poke(false.B)
      dut.io.cmdIn.bits.addr.poke(0.U)
      dut.io.cmdIn.bits.stride.poke(0.U)
      dut.io.cmdIn.bits.swizzle.poke(0.U)
      dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
      dut.io.cmdIn.bits.zeroPad.wiValidMask.poke(((BigInt(1) << p.cM) - 1).U)
      dut.io.cmdIn.bits.scale.enable.poke(false.B)
      dut.io.cmdIn.bits.scale.addr.poke(0.U)
      dut.io.cmdIn.bits.scale.stride.poke(0.U)
      dut.io.cmdIn.bits.scale.zeroPad.hiValid.poke(true.B)
      dut.io.cmdIn.bits.scale.zeroPad.wiValidMask.poke(((BigInt(1) << p.cM) - 1).U)
      dut.io.cmdIn.bits.scale.windowStart.poke(false.B)
      dut.io.cmdIn.bits.scale.windowLast.poke(false.B)
      dut.io.cmdIn.bits.scale.windowBaseAddr.poke(0.U)
      dut.io.cmdIn.bits.scale.rowStride.poke(0.U)
      dut.io.cmdIn.bits.scale.activeRows.poke(0.U)
      dut.io.cmdIn.bits.scale.activeKGroups.poke(0.U)
      dut.io.cmdIn.bits.scale.windowCmdCount.poke(0.U)
      dut.io.cmdIn.bits.scale.rowValidMask.poke(0.U)
      dut.io.busReq.ready.poke(false.B)
      dut.io.busResp.foreach { resp =>
        resp.valid.poke(false.B)
        resp.regId.poke(0.U)
        resp.position.poke(0.U)
        resp.dataType.poke(NeoMatDataType.mxfp8E4M3)
        resp.wideK.poke(false.B)
        resp.zeroPad.hiValid.poke(true.B)
        resp.zeroPad.wiValidMask.poke(((BigInt(1) << p.cM) - 1).U)
        resp.last.poke(false.B)
        resp.data.foreach(_.poke(0.U))
      }
      dut.io.re.poke(false.B)
      dut.io.regId.poke(0.U)
      dut.io.flush.poke(false.B)
      dut.io.release.poke(false.B)
    }

    def issueDefaultWindow(dut: MatScaleRegisters, baseAddr: Int): Unit = {
      for (slot <- 0 until slots) {
        dut.io.cmdIn.bits.regId.poke(slot.U)
        dut.io.cmdIn.bits.scale.enable.poke(true.B)
        dut.io.cmdIn.bits.scale.windowStart.poke((slot == 0).B)
        dut.io.cmdIn.bits.scale.windowLast.poke((slot == slots - 1).B)
        dut.io.cmdIn.bits.scale.windowBaseAddr.poke(baseAddr.U)
        dut.io.cmdIn.bits.scale.rowStride.poke(p.channelWidth.U)
        dut.io.cmdIn.bits.scale.activeRows.poke(rows.U)
        dut.io.cmdIn.bits.scale.activeKGroups.poke(p.sK.U)
        dut.io.cmdIn.bits.scale.windowCmdCount.poke(slots.U)
        dut.io.cmdIn.bits.scale.rowValidMask.poke(rowMask.U)
        dut.io.cmdIn.valid.poke(true.B)
        while (!dut.io.cmdIn.ready.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.clock.step()
      }
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.cmdIn.bits.scale.enable.poke(false.B)
      dut.io.cmdIn.bits.scale.windowStart.poke(false.B)
      dut.io.cmdIn.bits.scale.windowLast.poke(false.B)
    }

    def serveDefaultAWindow(dut: MatScaleRegisters, window: Int): Unit = {
      dut.io.busReq.ready.poke(true.B)
      for (_ <- 0 until rows / p.busChannel) {
        var waitCycles = 0
        while (!dut.io.busReq.valid.peek().litToBoolean) {
          dut.clock.step()
          waitCycles += 1
          assert(waitCycles < 80, "timed out waiting for default A scale prefetch request")
        }
        val pos = dut.io.busReq.bits.position.peek().litValue.toInt
        val rowBase = pos >> 1
        dut.clock.step()
        dut.io.busReq.ready.poke(false.B)

        for (c <- 0 until p.busChannel) {
          val row = rowBase + c
          dut.io.busResp(c).valid.poke((row < rows).B)
          dut.io.busResp(c).position.poke(pos.U)
          dut.io.busResp(c).last.poke((rowBase + p.busChannel >= rows).B)
          for (k <- 0 until p.channelWidth) {
            val raw = if (k < p.sK) rawFor(window, row, k) else 0x7f
            dut.io.busResp(c).data(k).poke(raw.U)
          }
        }
        dut.clock.step()
        dut.io.busResp.foreach { resp =>
          resp.valid.poke(false.B)
          resp.last.poke(false.B)
        }
        dut.io.busReq.ready.poke(true.B)
      }
      dut.io.busReq.ready.poke(false.B)
    }

    simulate(new MatScaleRegisters(p, p.log2CountATile, p.cM, isA = true)) { dut =>
      initDefault(dut)

      for (window <- 0 until 3) {
        issueDefaultWindow(dut, baseAddr = 0x1000 + window * 0x400)
        serveDefaultAWindow(dut, window)
        waitForAcks(dut, slots)

        dut.io.regId.poke(31.U)
        dut.io.re.poke(true.B)
        dut.clock.step()
        dut.io.re.poke(false.B)
        dut.io.data(14).expect(e8m0Exp(rawFor(window, 30, 15)).S(9.W))
        dut.io.data(15).expect(e8m0Exp(rawFor(window, 31, 15)).S(9.W))

        releaseWindow(dut, slots)
        dut.clock.step(2)
      }
    }
  }

  it should "preserve default A-window tail lanes with non-aligned scale row stride" in {
    val p = MatParams()
    val rows = p.sM * p.cM
    val slots = p.sM * p.sK
    val rowStride = 48
    val rowMask = (BigInt(1) << rows) - 1

    def rawFor(row: Int, k: Int): Int =
      0x80 + ((row * 17 + k) & 0x7f)

    simulate(new MatScaleRegisters(p, p.log2CountATile, p.cM, isA = true)) { dut =>
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.cmdIn.bits.regId.poke(0.U)
      dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.mxfp8E4M3)
      dut.io.cmdIn.bits.wideK.poke(false.B)
      dut.io.cmdIn.bits.addr.poke(0.U)
      dut.io.cmdIn.bits.stride.poke(0.U)
      dut.io.cmdIn.bits.swizzle.poke(0.U)
      dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
      dut.io.cmdIn.bits.zeroPad.wiValidMask.poke(((BigInt(1) << p.cM) - 1).U)
      dut.io.cmdIn.bits.scale.enable.poke(false.B)
      dut.io.cmdIn.bits.scale.addr.poke(0.U)
      dut.io.cmdIn.bits.scale.stride.poke(0.U)
      dut.io.cmdIn.bits.scale.zeroPad.hiValid.poke(true.B)
      dut.io.cmdIn.bits.scale.zeroPad.wiValidMask.poke(((BigInt(1) << p.cM) - 1).U)
      dut.io.cmdIn.bits.scale.windowStart.poke(false.B)
      dut.io.cmdIn.bits.scale.windowLast.poke(false.B)
      dut.io.cmdIn.bits.scale.windowBaseAddr.poke(0.U)
      dut.io.cmdIn.bits.scale.rowStride.poke(0.U)
      dut.io.cmdIn.bits.scale.activeRows.poke(0.U)
      dut.io.cmdIn.bits.scale.activeKGroups.poke(0.U)
      dut.io.cmdIn.bits.scale.windowCmdCount.poke(0.U)
      dut.io.cmdIn.bits.scale.rowValidMask.poke(0.U)
      dut.io.busReq.ready.poke(false.B)
      dut.io.busResp.foreach { resp =>
        resp.valid.poke(false.B)
        resp.regId.poke(0.U)
        resp.position.poke(0.U)
        resp.dataType.poke(NeoMatDataType.mxfp8E4M3)
        resp.wideK.poke(false.B)
        resp.zeroPad.hiValid.poke(true.B)
        resp.zeroPad.wiValidMask.poke(((BigInt(1) << p.cM) - 1).U)
        resp.last.poke(false.B)
        resp.data.foreach(_.poke(0.U))
      }
      dut.io.re.poke(false.B)
      dut.io.regId.poke(0.U)
      dut.io.flush.poke(false.B)
      dut.io.release.poke(false.B)

      for (slot <- 0 until slots) {
        dut.io.cmdIn.bits.regId.poke(slot.U)
        dut.io.cmdIn.bits.scale.enable.poke(true.B)
        dut.io.cmdIn.bits.scale.windowStart.poke((slot == 0).B)
        dut.io.cmdIn.bits.scale.windowLast.poke((slot == slots - 1).B)
        dut.io.cmdIn.bits.scale.windowBaseAddr.poke(0x1000.U)
        dut.io.cmdIn.bits.scale.rowStride.poke(rowStride.U)
        dut.io.cmdIn.bits.scale.activeRows.poke(rows.U)
        dut.io.cmdIn.bits.scale.activeKGroups.poke(p.sK.U)
        dut.io.cmdIn.bits.scale.windowCmdCount.poke(slots.U)
        dut.io.cmdIn.bits.scale.rowValidMask.poke(rowMask.U)
        dut.io.cmdIn.valid.poke(true.B)
        while (!dut.io.cmdIn.ready.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.clock.step()
      }
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.cmdIn.bits.scale.enable.poke(false.B)
      dut.io.cmdIn.bits.scale.windowStart.poke(false.B)
      dut.io.cmdIn.bits.scale.windowLast.poke(false.B)

      dut.io.busReq.ready.poke(true.B)
      for (_ <- 0 until rows) {
        var waitCycles = 0
        while (!dut.io.busReq.valid.peek().litToBoolean) {
          dut.clock.step()
          waitCycles += 1
          assert(waitCycles < 80, "timed out waiting for non-aligned A scale prefetch request")
        }
        val pos = dut.io.busReq.bits.position.peek().litValue.toInt
        val row = pos >> 1
        val kBeat = pos & 1
        val addr = dut.io.busReq.bits.addr.peek().litValue.toInt
        val rowOffset = (0x1000 + row * rowStride) & (p.channelWidth - 1)
        assert(kBeat == 0, s"row $row should fit in one beat")
        assert(addr == ((0x1000 + row * rowStride) & ~(p.channelWidth - 1)))
        dut.clock.step()
        dut.io.busReq.ready.poke(false.B)

        dut.io.busResp(0).valid.poke(true.B)
        dut.io.busResp(0).position.poke(pos.U)
        dut.io.busResp(0).last.poke((row == rows - 1).B)
        for (i <- 0 until p.channelWidth) {
          val k = i - rowOffset
          val raw = if (k >= 0 && k < p.sK) rawFor(row, k) else 0x7f
          dut.io.busResp(0).data(i).poke(raw.U)
        }
        dut.clock.step()
        dut.io.busResp(0).valid.poke(false.B)
        dut.io.busResp(0).last.poke(false.B)
        dut.io.busReq.ready.poke(true.B)
      }
      dut.io.busReq.ready.poke(false.B)

      waitForAcks(dut, slots)

      dut.io.regId.poke(31.U)
      dut.io.re.poke(true.B)
      dut.clock.step()
      dut.io.re.poke(false.B)
      dut.io.data(14).expect(e8m0Exp(rawFor(30, 15)).S(9.W))
      dut.io.data(15).expect(e8m0Exp(rawFor(31, 15)).S(9.W))
    }
  }
}
