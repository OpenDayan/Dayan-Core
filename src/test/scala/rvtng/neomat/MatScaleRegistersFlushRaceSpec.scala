/*
 * NeoMat Chisel test metadata
 * Tier: Regression
 * Covers: scale-slot generation ownership when a flushed command's responses arrive after regId reuse.
 * Notes: Keep this as a narrow stale-response guard; general slot behavior belongs in MatScaleRegistersSpec.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

class MatScaleRegistersFlushRaceSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    addrWidth = 12,
    MNKWidth = 8,
    sM = 1,
    sN = 1,
    sK = 1,
    cM = 4,
    cN = 1,
    cK = 1,
    busChannel = 2,
    channelWidth = 8
  )
  private val lanes = params.cM
  private val fullMask = (BigInt(1) << params.cM) - 1

  private final case class IssuedReq(
    regId: Int,
    position: BigInt,
    portMask: BigInt,
    last: Boolean
  )

  private def initIO(dut: MatScaleRegisters): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdIn.bits.regId.poke(0.U)
    dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.mxfp8E4M3)
    dut.io.cmdIn.bits.wideK.poke(false.B)
    dut.io.cmdIn.bits.addr.poke(0.U)
    dut.io.cmdIn.bits.stride.poke(0.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
    dut.io.cmdIn.bits.zeroPad.wiValidMask.poke(fullMask.U)
    dut.io.cmdIn.bits.scale.enable.poke(false.B)
    dut.io.cmdIn.bits.scale.addr.poke(0.U)
    dut.io.cmdIn.bits.scale.stride.poke(0.U)
    dut.io.cmdIn.bits.scale.zeroPad.hiValid.poke(true.B)
    dut.io.cmdIn.bits.scale.zeroPad.wiValidMask.poke(fullMask.U)
    dut.io.busReq.ready.poke(true.B)
    dut.io.busResp.foreach { resp =>
      resp.valid.poke(false.B)
      resp.regId.poke(0.U)
      resp.position.poke(0.U)
      resp.dataType.poke(NeoMatDataType.mxfp8E4M3)
      resp.wideK.poke(false.B)
      resp.zeroPad.hiValid.poke(true.B)
      resp.zeroPad.wiValidMask.poke(fullMask.U)
      resp.last.poke(false.B)
      resp.data.foreach(_.poke(0.U))
    }
    dut.io.re.poke(false.B)
    dut.io.readSlot.poke(0.U)
    dut.io.flush.poke(false.B)
    dut.io.release.valid.poke(false.B)
    dut.io.release.bits.poke(0.U)
  }

  private def issueSlot(dut: MatScaleRegisters, scaleAddr: Int): Unit = {
    var guard = 0
    while (!dut.io.cmdIn.ready.peek().litToBoolean && guard < 100) {
      dut.clock.step()
      guard += 1
    }
    assert(guard < 100)
    dut.io.cmdIn.bits.regId.poke(0.U)
    dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.mxfp8E4M3)
    dut.io.cmdIn.bits.wideK.poke(false.B)
    dut.io.cmdIn.bits.scale.enable.poke(true.B)
    dut.io.cmdIn.bits.scale.addr.poke(scaleAddr.U)
    dut.io.cmdIn.bits.scale.stride.poke(1.U)
    dut.io.cmdIn.bits.scale.zeroPad.hiValid.poke(true.B)
    dut.io.cmdIn.bits.scale.zeroPad.wiValidMask.poke(fullMask.U)
    dut.io.cmdIn.valid.poke(true.B)
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.ack.expect(false.B)
  }

  private def collectRequests(dut: MatScaleRegisters): Seq[IssuedReq] = {
    val requests = ArrayBuffer.empty[IssuedReq]
    var sawLast = false
    var guard = 0
    while (!sawLast && guard < 200) {
      if (dut.io.busReq.valid.peek().litToBoolean) {
        val req = IssuedReq(
          regId = dut.io.busReq.bits.regId.peek().litValue.toInt,
          position = dut.io.busReq.bits.position.peek().litValue,
          portMask = dut.io.busReq.bits.portMask.peek().litValue,
          last = dut.io.busReq.bits.last.peek().litToBoolean
        )
        requests += req
        sawLast = req.last
      }
      dut.clock.step()
      guard += 1
    }
    assert(guard < 200 && requests.length == 2 && sawLast)
    requests.toSeq
  }

  private def driveResponse(
    dut: MatScaleRegisters,
    req: IssuedReq,
    raw0: Int,
    raw1: Int,
    stale: Boolean
  ): Unit = {
    val raws = Seq(raw0, raw1)
    var rawIdx = 0
    for (port <- 0 until params.busChannel) {
      val active = ((req.portMask >> port) & 1) != 0
      val resp = dut.io.busResp(port)
      resp.valid.poke(active.B)
      resp.regId.poke(req.regId.U)
      resp.position.poke(req.position.U)
      resp.dataType.poke(NeoMatDataType.mxfp8E4M3)
      resp.wideK.poke(false.B)
      resp.zeroPad.hiValid.poke(true.B)
      resp.zeroPad.wiValidMask.poke(fullMask.U)
      resp.last.poke(req.last.B)
      resp.data.foreach(_.poke(0.U))
      if (active) {
        resp.data(0).poke(raws(rawIdx).U)
        rawIdx += 1
      }
    }
    dut.io.staleResponseDrop.expect(stale.B)
    dut.clock.step()
    dut.io.busResp.foreach(_.valid.poke(false.B))
  }

  private def clearAck(dut: MatScaleRegisters): Unit = {
    dut.clock.step()
    dut.io.ack.expect(false.B)
  }

  behavior of "MatScaleRegisters generation ownership"

  it should "drop an old-token response after the same regId has a new owner" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatScaleRegisters(params, log2CountXTile = 1, lanes = lanes)) { dut =>
      initIO(dut)

      issueSlot(dut, scaleAddr = 0x13)
      val oldReqs = collectRequests(dut)

      // Explicit cancellation invalidates the old owner. The same physical
      // regId is immediately allocated to a new command with a new token.
      dut.io.flush.poke(true.B)
      dut.clock.step()
      dut.io.flush.poke(false.B)

      issueSlot(dut, scaleAddr = 0x23)
      val newReqs = collectRequests(dut)
      assert(newReqs.head.position != oldReqs.head.position)

      // Complete the new owner first.
      driveResponse(dut, newReqs(0), raw0 = 0x80, raw1 = 0x81, stale = false)
      dut.io.ack.expect(false.B)
      clearAck(dut)
      driveResponse(dut, newReqs(1), raw0 = 0x82, raw1 = 0x83, stale = false)
      dut.io.ack.expect(true.B)
      dut.io.ackRegId.expect(0.U)
      clearAck(dut)

      // The canceled owner's responses arrive after the new slot is ready.
      // Neither response may ack the new generation or overwrite its SRAM.
      oldReqs.foreach { req =>
        driveResponse(dut, req, raw0 = 0xf0, raw1 = 0xf1, stale = true)
        dut.io.ack.expect(false.B)
        clearAck(dut)
      }

      dut.io.readSlot.poke(0.U)
      dut.io.re.poke(true.B)
      dut.clock.step()
      dut.io.re.poke(false.B)
      dut.io.readReady.expect(true.B)
      dut.io.data(0)(0).expect((0x80 - 127).S(9.W))
      dut.io.data(1)(0).expect((0x81 - 127).S(9.W))
      dut.io.data(2)(0).expect((0x82 - 127).S(9.W))
      dut.io.data(3)(0).expect((0x83 - 127).S(9.W))
      for (lane <- 0 until lanes; group <- 1 until MatScaleRegisters.Mxfp4GroupsPerCalc) {
        dut.io.data(lane)(group).expect(0.S(9.W))
      }
    }
  }
}
