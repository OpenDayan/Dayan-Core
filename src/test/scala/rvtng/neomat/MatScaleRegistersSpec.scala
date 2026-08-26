/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: packed-scale owner lifecycle, fixed-word transport, and read mapping.
 */
package rvtng.neomat

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

class MatScaleRegistersSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    addrWidth = 21,
    sM = 2,
    sN = 2,
    sK = 16,
    cM = 16,
    cN = 8,
    cK = 32,
    busChannel = 8,
    channelWidth = 32
  )

  private case class Request(owner: BigInt, position: BigInt, addr: BigInt)

  private def init(dut: MatScaleRegisters): Unit = {
    dut.reset.poke(true.B)
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.busReq.ready.poke(false.B)
    dut.io.busResp.valid.poke(false.B)
    dut.io.busResp.bits.ownerId.poke(0.U)
    dut.io.busResp.bits.position.poke(0.U)
    dut.io.busResp.bits.data.foreach(_.poke(0.U))
    dut.io.re.poke(false.B)
    dut.io.readSlot.poke(0.U)
    dut.io.readIsMxfp4D1.poke(false.B)
    dut.io.querySlot.poke(0.U)
    dut.io.release.valid.poke(false.B)
    dut.io.release.bits.poke(0.U)
    dut.clock.step(2)
    dut.reset.poke(false.B)
  }

  private def pokeBind(
    dut: MatScaleRegisters,
    slot: Int,
    owner: Int,
    group: Int,
    last: Boolean,
    addr: BigInt = 0x1000
  ): Unit = {
    dut.io.cmdIn.bits.slotId.poke(slot.U)
    dut.io.cmdIn.bits.ownerId.poke(owner.U)
    dut.io.cmdIn.bits.groupSel.poke(group.U)
    dut.io.cmdIn.bits.ownerLast.poke(last.B)
    dut.io.cmdIn.bits.ownerAddr.poke(addr.U)
    dut.io.cmdIn.bits.uramRange.lo.poke(0.U)
    dut.io.cmdIn.bits.uramRange.hi.poke(0xff.U)
  }

  private def bind(
    dut: MatScaleRegisters,
    slot: Int,
    owner: Int,
    group: Int,
    last: Boolean,
    addr: BigInt = 0x1000
  ): Unit = {
    pokeBind(dut, slot, owner, group, last, addr)
    dut.io.cmdIn.valid.poke(true.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  private def drainRequests(dut: MatScaleRegisters, count: Int): Seq[Request] = {
    val requests = collection.mutable.ArrayBuffer.empty[Request]
    dut.io.busReq.ready.poke(true.B)
    var guard = 0
    while (requests.size < count && guard < 100) {
      if (dut.io.busReq.valid.peek().litToBoolean) {
        requests += Request(
          dut.io.busReq.bits.ownerId.peek().litValue,
          dut.io.busReq.bits.position.peek().litValue,
          dut.io.busReq.bits.addr.peek().litValue
        )
      }
      dut.clock.step()
      guard += 1
    }
    dut.io.busReq.ready.poke(false.B)
    assert(requests.size == count)
    requests.toSeq
  }

  private def respond(
    dut: MatScaleRegisters,
    owner: Int,
    position: Int,
    bytes: Seq[Int]
  ): Unit = {
    require(bytes.size == 32)
    dut.io.busResp.bits.ownerId.poke(owner.U)
    dut.io.busResp.bits.position.poke(position.U)
    dut.io.busResp.bits.data.zip(bytes).foreach { case (signal, value) =>
      signal.poke((value & 0xff).U)
    }
    dut.io.busResp.valid.poke(true.B)
    dut.io.busResp.ready.expect(true.B)
    dut.clock.step()
    dut.io.busResp.valid.poke(false.B)
  }

  private def release(dut: MatScaleRegisters, slot: Int): Unit = {
    dut.io.release.bits.poke(slot.U)
    dut.io.release.valid.poke(true.B)
    dut.clock.step()
    dut.io.release.valid.poke(false.B)
  }

  private def readSlot(
    dut: MatScaleRegisters,
    slot: Int,
    isMxfp4: Boolean
  ): Seq[Seq[BigInt]] = {
    dut.io.readSlot.poke(slot.U)
    dut.io.readIsMxfp4D1.poke(isMxfp4.B)
    dut.io.re.poke(true.B)
    dut.clock.step()
    dut.io.re.poke(false.B)
    dut.io.data.map(_.map(_.peek().litValue).toSeq).toSeq
  }

  private def packedWord(firstLane: Int): Seq[Int] =
    (0 until 8).flatMap { laneInWord =>
      (0 until 4).map { group => 127 + firstLane + laneInWord + group }
    }

  behavior of "MatScaleRegisters"

  it should "load two A words and map all MXFP4 lane/group bytes" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(params, params.log2CountATile, params.cM)) { dut =>
      init(dut)
      bind(dut, slot = 3, owner = 5, group = 0, last = true, addr = 0x1200)
      dut.io.querySlot.poke(3.U)
      dut.io.queryReady.expect(false.B)

      assert(drainRequests(dut, 2) == Seq(
        Request(5, 0, 0x1200), Request(5, 1, 0x1220)))
      respond(dut, owner = 5, position = 0, packedWord(0))
      dut.io.queryReady.expect(false.B)
      respond(dut, owner = 5, position = 1, packedWord(8))
      dut.io.queryReady.expect(true.B)

      val data = readSlot(dut, slot = 3, isMxfp4 = true)
      for (lane <- 0 until 16; group <- 0 until 4) {
        assert(data(lane)(group) == lane + group)
      }
    }
  }

  it should "load one B word and select MXFP8 groups from one owner" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(params, params.log2CountBTile, params.cN)) { dut =>
      init(dut)
      bind(dut, slot = 0, owner = 2, group = 0, last = false, addr = 0x2000)
      bind(dut, slot = 1, owner = 2, group = 1, last = false)
      bind(dut, slot = 2, owner = 2, group = 2, last = false)
      bind(dut, slot = 3, owner = 2, group = 3, last = true)
      assert(drainRequests(dut, 1) == Seq(Request(2, 0, 0x2000)))
      respond(dut, owner = 2, position = 0, packedWord(0))

      for (slot <- 0 until 4) {
        dut.io.querySlot.poke(slot.U)
        dut.io.queryReady.expect(true.B)
        val data = readSlot(dut, slot, isMxfp4 = false)
        for (lane <- 0 until 8) {
          assert(data(lane)(0) == lane + slot)
          assert(data(lane).drop(1).forall(_ == 0))
        }
      }
    }
  }

  it should "close MXFP8 owners on the current command for 1/2/3-group tails" in {
    (1 to 3).foreach { references =>
      NeomatSramTestUtils.resetSramProtoDefinitions()
      simulate(new MatScaleRegisters(params, params.log2CountBTile, params.cN)) { dut =>
        init(dut)
        for (group <- 0 until references) {
          bind(dut, slot = group, owner = 4, group = group,
            last = group == references - 1, addr = 0x2400)
        }
        pokeBind(dut, slot = references, owner = 4, group = references,
          last = false)
        dut.io.cmdIn.valid.poke(true.B)
        dut.io.cmdIn.ready.expect(false.B)
      }
    }
  }

  it should "keep an open owner live at refcount zero and accept continuation" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(params, params.log2CountBTile, params.cN)) { dut =>
      init(dut)
      bind(dut, slot = 0, owner = 6, group = 0, last = false, addr = 0x2800)
      drainRequests(dut, 1)
      respond(dut, owner = 6, position = 0, packedWord(0))
      release(dut, slot = 0)

      pokeBind(dut, slot = 1, owner = 6, group = 1, last = true)
      dut.io.cmdIn.valid.poke(true.B)
      dut.io.cmdIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.querySlot.poke(1.U)
      dut.io.queryReady.expect(true.B)
      release(dut, slot = 1)

      pokeBind(dut, slot = 2, owner = 6, group = 0, last = true, addr = 0x2a00)
      dut.io.cmdIn.valid.poke(true.B)
      dut.io.cmdIn.ready.expect(true.B)
    }
  }

  it should "reuse a closed owner and slot on same-cycle final release/new first" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(params, params.log2CountBTile, params.cN)) { dut =>
      init(dut)
      bind(dut, slot = 7, owner = 9, group = 0, last = true, addr = 0x3000)
      drainRequests(dut, 1)
      respond(dut, owner = 9, position = 0, packedWord(0))

      pokeBind(dut, slot = 7, owner = 9, group = 0, last = true, addr = 0x3200)
      dut.io.release.bits.poke(7.U)
      dut.io.release.valid.poke(true.B)
      dut.io.cmdIn.valid.poke(true.B)
      dut.io.cmdIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      dut.io.cmdIn.valid.poke(false.B)
      assert(drainRequests(dut, 1) == Seq(Request(9, 0, 0x3200)))
    }
  }

  it should "preserve close/ref updates when continuation and final response coincide" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(params, params.log2CountBTile, params.cN)) { dut =>
      init(dut)
      bind(dut, slot = 0, owner = 10, group = 0, last = false, addr = 0x3400)
      drainRequests(dut, 1)

      pokeBind(dut, slot = 1, owner = 10, group = 1, last = true)
      dut.io.cmdIn.valid.poke(true.B)
      dut.io.busResp.bits.ownerId.poke(10.U)
      dut.io.busResp.bits.position.poke(0.U)
      dut.io.busResp.bits.data.zip(packedWord(0)).foreach { case (signal, value) =>
        signal.poke(value.U)
      }
      dut.io.busResp.valid.poke(true.B)
      dut.io.cmdIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.busResp.valid.poke(false.B)
      dut.io.querySlot.poke(1.U)
      dut.io.queryReady.expect(true.B)

      pokeBind(dut, slot = 2, owner = 10, group = 2, last = false)
      dut.io.cmdIn.valid.poke(true.B)
      dut.io.cmdIn.ready.expect(false.B)
    }
  }

  it should "roll an A issue descriptor on position1 without an idle request cycle" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(params, params.log2CountATile, params.cM)) { dut =>
      init(dut)
      bind(dut, slot = 0, owner = 0, group = 0, last = true, addr = 0x4000)
      dut.io.busReq.ready.poke(true.B)
      dut.io.busReq.valid.expect(true.B)
      dut.io.busReq.bits.position.expect(0.U)
      dut.clock.step()

      pokeBind(dut, slot = 1, owner = 1, group = 0, last = true, addr = 0x5000)
      dut.io.cmdIn.valid.poke(true.B)
      dut.io.busReq.bits.position.expect(1.U)
      dut.io.cmdIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.busReq.valid.expect(true.B)
      dut.io.busReq.bits.ownerId.expect(1.U)
      dut.io.busReq.bits.position.expect(0.U)
      dut.io.busReq.bits.addr.expect(0x5000.U)
    }
  }

  it should "roll a B issue descriptor on its only request" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(params, params.log2CountBTile, params.cN)) { dut =>
      init(dut)
      bind(dut, slot = 0, owner = 0, group = 0, last = true, addr = 0x6000)
      dut.io.busReq.ready.poke(true.B)
      pokeBind(dut, slot = 1, owner = 1, group = 0, last = true, addr = 0x7000)
      dut.io.cmdIn.valid.poke(true.B)
      dut.io.busReq.valid.expect(true.B)
      dut.io.cmdIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.busReq.valid.expect(true.B)
      dut.io.busReq.bits.ownerId.expect(1.U)
      dut.io.busReq.bits.addr.expect(0x7000.U)
    }
  }

  it should "remap a repeated logical A owner while its closed MXFP8 generation remains live" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(
      params, params.log2CountATile, params.cM)) { dut =>
      init(dut)

      for (group <- 0 until 4) {
        bind(dut, slot = group, owner = 0, group = group,
          last = group == 3, addr = 0x8000)
        if (group == 0) {
          assert(drainRequests(dut, 2) == Seq(
            Request(0, 0, 0x8000), Request(0, 1, 0x8020)))
        }
      }

      bind(dut, slot = 16, owner = 0, group = 0,
        last = false, addr = 0x9000)
      assert(drainRequests(dut, 2) == Seq(
        Request(1, 0, 0x9000), Request(1, 1, 0x9020)))
    }
  }

  it should "remap a repeated logical A owner while its MXFP4 generation remains live" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(
      params, params.log2CountATile, params.cM)) { dut =>
      init(dut)

      bind(dut, slot = 0, owner = 0, group = 0,
        last = true, addr = 0xa000)
      assert(drainRequests(dut, 2) == Seq(
        Request(0, 0, 0xa000), Request(0, 1, 0xa020)))

      bind(dut, slot = 16, owner = 0, group = 0,
        last = true, addr = 0xb000)
      assert(drainRequests(dut, 2) == Seq(
        Request(1, 0, 0xb000), Request(1, 1, 0xb020)))
    }
  }

  it should "keep remapped MXFP8 generations isolated when both remain readable" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(
      params, params.log2CountATile, params.cM)) { dut =>
      init(dut)

      for (group <- 0 until 4) {
        bind(dut, slot = group, owner = 0, group = group,
          last = group == 3, addr = 0x8000)
      }
      assert(drainRequests(dut, 2) == Seq(
        Request(0, 0, 0x8000), Request(0, 1, 0x8020)))
      respond(dut, owner = 0, position = 0, packedWord(0))
      respond(dut, owner = 0, position = 1, packedWord(8))

      // The logical owner is still referenced by slots 0..3, so the next
      // generation must use a different physical entry.
      bind(dut, slot = 16, owner = 0, group = 0,
        last = false, addr = 0x9000)
      assert(drainRequests(dut, 2) == Seq(
        Request(1, 0, 0x9000), Request(1, 1, 0x9020)))
      respond(dut, owner = 1, position = 0, packedWord(40))
      respond(dut, owner = 1, position = 1, packedWord(48))

      dut.io.querySlot.poke(0.U)
      dut.io.queryReady.expect(true.B)
      val oldData = readSlot(dut, slot = 0, isMxfp4 = false)
      for (lane <- 0 until 16) {
        assert(oldData(lane)(0) == lane)
        assert(oldData(lane)(3) == 0)
      }

      dut.io.querySlot.poke(3.U)
      dut.io.queryReady.expect(true.B)
      val oldGroup3Data = readSlot(dut, slot = 3, isMxfp4 = false)
      for (lane <- 0 until 16) {
        assert(oldGroup3Data(lane)(0) == lane + 3)
      }

      dut.io.querySlot.poke(16.U)
      dut.io.queryReady.expect(true.B)
      val newData = readSlot(dut, slot = 16, isMxfp4 = false)
      for (lane <- 0 until 16) {
        assert(newData(lane)(0) == lane + 40)
      }
    }
  }

  it should "reuse a released remapped owner without exposing stale bytes" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(
      params, params.log2CountATile, params.cM)) { dut =>
      init(dut)

      bind(dut, slot = 0, owner = 0, group = 0,
        last = true, addr = 0xa000)
      assert(drainRequests(dut, 2) == Seq(
        Request(0, 0, 0xa000), Request(0, 1, 0xa020)))
      respond(dut, owner = 0, position = 0, packedWord(0))
      respond(dut, owner = 0, position = 1, packedWord(8))
      release(dut, slot = 0)

      bind(dut, slot = 1, owner = 0, group = 0,
        last = true, addr = 0xb000)
      assert(drainRequests(dut, 2) == Seq(
        Request(0, 0, 0xb000), Request(0, 1, 0xb020)))
      respond(dut, owner = 0, position = 0, packedWord(20))
      respond(dut, owner = 0, position = 1, packedWord(28))

      dut.io.querySlot.poke(1.U)
      dut.io.queryReady.expect(true.B)
      val data = readSlot(dut, slot = 1, isMxfp4 = true)
      for (lane <- 0 until 16; group <- 0 until 4) {
        assert(data(lane)(group) == lane + 20 + group)
      }
    }
  }

  it should "isolate repeated logical B owners in separate physical entries" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(
      params, params.log2CountBTile, params.cN)) { dut =>
      init(dut)

      bind(dut, slot = 0, owner = 0, group = 0,
        last = true, addr = 0xc000)
      assert(drainRequests(dut, 1) == Seq(Request(0, 0, 0xc000)))
      respond(dut, owner = 0, position = 0, packedWord(0))

      bind(dut, slot = 1, owner = 0, group = 0,
        last = true, addr = 0xd000)
      assert(drainRequests(dut, 1) == Seq(Request(1, 0, 0xd000)))
      respond(dut, owner = 1, position = 0, packedWord(30))

      dut.io.querySlot.poke(0.U)
      dut.io.queryReady.expect(true.B)
      val oldData = readSlot(dut, slot = 0, isMxfp4 = false)
      dut.io.querySlot.poke(1.U)
      dut.io.queryReady.expect(true.B)
      val newData = readSlot(dut, slot = 1, isMxfp4 = false)
      for (lane <- 0 until 8) {
        assert(oldData(lane)(0) == lane)
        assert(newData(lane)(0) == lane + 30)
      }
    }
  }
}
