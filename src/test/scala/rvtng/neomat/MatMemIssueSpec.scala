/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: Mat memory issue routing, payload ordering, byte-mode reads, masks, and write-channel ordering.
 * Notes: This file owns memory-interface contracts, not producer-specific address sequencing.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import rvtng.neouram.URAMParms
import rvtng.utils.RVTIntPlacer
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MatMemIssueSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim with Matchers {
  private val loadParams = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    busChannel = 4,
    channelWidth = 8,
    uramParms = URAMParms(uramWord = 8)
  )

  private val storeParams = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    busChannel = 4,
    channelWidth = 8,
    busWriteChannel = 4,
    uramParms = URAMParms(uramWord = 8)
  )

  private val scaleParams = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    busChannel = 8,
    channelWidth = 32,
    uramParms = URAMParms(uramWord = 32)
  )

  private val fullZeroPadMask = (BigInt(1) << loadParams.cM) - 1

  private def pokeDefaultReadMeta(req: MatInnerTileReadReq): Unit = {
    req.addr1.poke(0.U)
    req.pairedAddr.poke(false.B)
    req.dataType.poke(NeoMatDataType.bf16)
    req.wideK.poke(false.B)
    req.zeroPad.hiValid.poke(true.B)
    req.zeroPad.wiValidMask.poke(fullZeroPadMask.U)
    req.uramRange.lo.poke(0.U)
    req.uramRange.hi.poke(48.U)
  }

  behavior of "MatMemLoadTaskIssue"

  it should "preserve port-to-channel payload ordering on URAM read responses" in {
    simulate(new MatMemLoadTaskIssue(loadParams, srcCount = 1, regIdWidth = 2, posWidth = 2)) { dut =>
      dut.io.busRReq(0).valid.poke(false.B)
      dut.io.busRResp(0).ready.poke(true.B)
      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(0.U)
      dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

      dut.io.busRReq(0).bits.regId.poke(1.U)
      dut.io.busRReq(0).bits.position.poke(2.U)
      dut.io.busRReq(0).bits.addr.poke("h100".U)
      dut.io.busRReq(0).bits.stride.poke("h20".U)
      dut.io.busRReq(0).bits.swizzle.poke(0.U)
      dut.io.busRReq(0).bits.portMask.poke(((BigInt(1) << loadParams.busChannel) - 1).U)
      dut.io.busRReq(0).bits.byteMode.poke(false.B)
      pokeDefaultReadMeta(dut.io.busRReq(0).bits)
      dut.io.busRReq(0).bits.last.poke(true.B)
      dut.io.busRReq(0).valid.poke(true.B)

      while (!dut.io.uramIf.a.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      val capturedId = dut.io.uramIf.a.bits.id.peek().litValue
      dut.clock.step()
      dut.io.busRReq(0).valid.poke(false.B)

      val portWords = Seq.tabulate(loadParams.busChannel) { port =>
        BigInt((0 until loadParams.channelWidth).map(byteIdx => ((port + 1) * 16 + byteIdx) & 0xff).reverse
          .map(v => f"$v%02x").mkString, 16)
      }
      dut.io.uramIf.d.bits.id.poke(capturedId.U)
      dut.io.uramIf.d.bits.data.get.zip(portWords).foreach { case (sink, word) => sink.poke(word.U) }
      dut.io.uramIf.d.valid.poke(true.B)

      dut.io.busRResp(0).valid.expect(true.B)
      dut.io.busRResp(0).bits.portMask
        .expect(((BigInt(1) << loadParams.busChannel) - 1).U)
      dut.io.busRResp(0).bits.regId.expect(1.U)
      dut.io.busRResp(0).bits.position.expect(2.U)
      dut.io.busRResp(0).bits.dataType.expect(NeoMatDataType.bf16)
      dut.io.busRResp(0).bits.wideK.expect(false.B)
      dut.io.busRResp(0).bits.zeroPad.hiValid.expect(true.B)
      dut.io.busRResp(0).bits.zeroPad.wiValidMask.expect(fullZeroPadMask.U)
      dut.io.busRResp(0).bits.last.expect(true.B)
      for (chan <- 0 until loadParams.busChannel) {
        val expectedBytes = (0 until loadParams.channelWidth).map(byteIdx => ((chan + 1) * 16 + byteIdx) & 0xff)
        dut.io.busRResp(0).bits.data(chan).zip(expectedBytes).foreach { case (got, exp) =>
          got.expect(exp.U)
        }
      }
    }
  }

  it should "route shared read responses back to the originating source" in {
    simulate(new MatMemLoadTaskIssue(loadParams, srcCount = 2, regIdWidth = 3, posWidth = 2)) { dut =>
      dut.io.busRReq.foreach { req =>
        req.valid.poke(false.B)
        req.bits.regId.poke(0.U)
        req.bits.position.poke(0.U)
        req.bits.addr.poke(0.U)
        req.bits.stride.poke(0.U)
        req.bits.swizzle.poke(0.U)
        req.bits.portMask.poke(((BigInt(1) << loadParams.busChannel) - 1).U)
        req.bits.byteMode.poke(false.B)
        pokeDefaultReadMeta(req.bits)
        req.bits.last.poke(false.B)
      }
      dut.io.busRResp.foreach(_.ready.poke(true.B))
      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(0.U)
      dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

      def issueRead(src: Int, regId: Int, position: Int, addr: Int, stride: Int): BigInt = {
        val req = dut.io.busRReq(src)
        req.bits.regId.poke(regId.U)
        req.bits.position.poke(position.U)
        req.bits.addr.poke(addr.U)
        req.bits.stride.poke(stride.U)
        req.bits.swizzle.poke(0.U)
        req.bits.portMask.poke(((BigInt(1) << loadParams.busChannel) - 1).U)
        req.bits.byteMode.poke(false.B)
        pokeDefaultReadMeta(req.bits)
        req.bits.last.poke(true.B)
        req.valid.poke(true.B)
        while (!dut.io.uramIf.a.valid.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.io.uramIf.a.bits.port(0).bits.address.expect(addr.U)
        val capturedId = dut.io.uramIf.a.bits.id.peek().litValue
        dut.clock.step()
        req.valid.poke(false.B)
        capturedId
      }

      val id0 = issueRead(src = 0, regId = 2, position = 1, addr = 0x100, stride = 0x20)
      val id1 = issueRead(src = 1, regId = 5, position = 3, addr = 0x300, stride = 0x40)

      def pokeResponse(capturedId: BigInt, base: Int): Unit = {
        val words = Seq.tabulate(loadParams.busChannel) { port =>
          BigInt((0 until loadParams.channelWidth).map(byteIdx => (base + port * 16 + byteIdx) & 0xff).reverse
            .map(v => f"$v%02x").mkString, 16)
        }
        dut.io.uramIf.d.bits.id.poke(capturedId.U)
        dut.io.uramIf.d.bits.data.get.zip(words).foreach { case (sink, word) => sink.poke(word.U) }
        dut.io.uramIf.d.valid.poke(true.B)
      }

      pokeResponse(id1, base = 0x40)
      dut.io.busRResp(0).valid.expect(false.B)
      dut.io.busRResp(1).valid.expect(true.B)
      dut.io.busRResp(1).bits.regId.expect(5.U)
      dut.io.busRResp(1).bits.position.expect(3.U)
      dut.clock.step()

      pokeResponse(id0, base = 0x80)
      dut.io.busRResp(0).valid.expect(true.B)
      dut.io.busRResp(0).bits.regId.expect(2.U)
      dut.io.busRResp(0).bits.position.expect(1.U)
      dut.io.busRResp(1).valid.expect(false.B)
    }
  }

  it should "align byte-mode read ports and return selected bytes in data zero" in {
    simulate(new MatMemLoadTaskIssue(loadParams, srcCount = 1, regIdWidth = 2, posWidth = 2)) { dut =>
      dut.io.busRReq(0).valid.poke(false.B)
      dut.io.busRResp(0).ready.poke(true.B)
      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(0.U)
      dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

      dut.io.busRReq(0).bits.regId.poke(3.U)
      dut.io.busRReq(0).bits.position.poke(1.U)
      dut.io.busRReq(0).bits.addr.poke("h105".U)
      dut.io.busRReq(0).bits.stride.poke(3.U)
      dut.io.busRReq(0).bits.swizzle.poke(0.U)
      dut.io.busRReq(0).bits.portMask.poke(((BigInt(1) << loadParams.busChannel) - 1).U)
      dut.io.busRReq(0).bits.byteMode.poke(true.B)
      pokeDefaultReadMeta(dut.io.busRReq(0).bits)
      dut.io.busRReq(0).bits.last.poke(true.B)
      dut.io.busRReq(0).valid.poke(true.B)

      while (!dut.io.uramIf.a.valid.peek().litToBoolean) {
        dut.clock.step()
      }

      val capturedId = dut.io.uramIf.a.bits.id.peek().litValue
      val expectedRawAddrs = Seq(0x105, 0x108, 0x10b, 0x10e)
      for (port <- 0 until loadParams.busChannel) {
        dut.io.uramIf.a.bits.port(port).bits.address.expect((expectedRawAddrs(port) & ~(loadParams.channelWidth - 1)).U)
        val byteOffset = expectedRawAddrs(port) & (loadParams.channelWidth - 1)
        dut.io.uramIf.a.bits.port(port).bits.byteEnable.expect((BigInt(1) << byteOffset).U)
      }
      dut.clock.step()
      dut.io.busRReq(0).valid.poke(false.B)

      val portWords = Seq.tabulate(loadParams.busChannel) { port =>
        BigInt((0 until loadParams.channelWidth).map(byteIdx => ((port + 1) * 16 + byteIdx) & 0xff).reverse
          .map(v => f"$v%02x").mkString, 16)
      }
      dut.io.uramIf.d.bits.id.poke(capturedId.U)
      dut.io.uramIf.d.bits.data.get.zip(portWords).foreach { case (sink, word) => sink.poke(word.U) }
      dut.io.uramIf.d.valid.poke(true.B)

      dut.io.busRResp(0).valid.expect(true.B)
      dut.io.busRResp(0).bits.portMask
        .expect(((BigInt(1) << loadParams.busChannel) - 1).U)
      dut.io.busRResp(0).bits.regId.expect(3.U)
      dut.io.busRResp(0).bits.position.expect(1.U)
      for (chan <- 0 until loadParams.busChannel) {
        val byteOffset = expectedRawAddrs(chan) & (loadParams.channelWidth - 1)
        dut.io.busRResp(0).bits.data(chan)(0)
          .expect((((chan + 1) * 16 + byteOffset) & 0xff).U)
        for (byteIdx <- 1 until loadParams.channelWidth) {
          dut.io.busRResp(0).bits.data(chan)(byteIdx).expect(0.U)
        }
      }
    }
  }

  it should "honor port masks and only mark active read response channels valid" in {
    simulate(new MatMemLoadTaskIssue(loadParams, srcCount = 1, regIdWidth = 2, posWidth = 2)) { dut =>
      dut.io.busRReq(0).valid.poke(false.B)
      dut.io.busRResp(0).ready.poke(true.B)
      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(0.U)
      dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

      dut.io.busRReq(0).bits.regId.poke(1.U)
      dut.io.busRReq(0).bits.position.poke(0.U)
      dut.io.busRReq(0).bits.addr.poke("h100".U)
      dut.io.busRReq(0).bits.stride.poke(loadParams.channelWidth.U)
      dut.io.busRReq(0).bits.swizzle.poke(0.U)
      dut.io.busRReq(0).bits.portMask.poke("b0011".U)
      dut.io.busRReq(0).bits.byteMode.poke(false.B)
      pokeDefaultReadMeta(dut.io.busRReq(0).bits)
      dut.io.busRReq(0).bits.last.poke(true.B)
      dut.io.busRReq(0).valid.poke(true.B)

      while (!dut.io.uramIf.a.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.io.uramIf.a.bits.port(0).valid.expect(true.B)
      dut.io.uramIf.a.bits.port(1).valid.expect(true.B)
      dut.io.uramIf.a.bits.port(2).valid.expect(false.B)
      dut.io.uramIf.a.bits.port(3).valid.expect(false.B)
      val capturedId = dut.io.uramIf.a.bits.id.peek().litValue
      dut.clock.step()
      dut.io.busRReq(0).valid.poke(false.B)

      val words = Seq.tabulate(loadParams.busChannel) { port =>
        BigInt((0 until loadParams.channelWidth).map(byteIdx => (0x20 + port * 16 + byteIdx) & 0xff).reverse
          .map(v => f"$v%02x").mkString, 16)
      }
      dut.io.uramIf.d.bits.id.poke(capturedId.U)
      dut.io.uramIf.d.bits.data.get.zip(words).foreach { case (sink, word) => sink.poke(word.U) }
      dut.io.uramIf.d.valid.poke(true.B)

      dut.io.busRResp(0).valid.expect(true.B)
      dut.io.busRResp(0).bits.portMask.expect("b0011".U)
    }
  }

  it should "map paired addresses onto two independent four-port streams" in {
    val pairParams = loadParams.copy(busChannel = 8, channelWidth = 32)
    simulate(new MatMemLoadTaskIssue(
      pairParams, srcCount = 1, regIdWidth = 2, posWidth = 3)) { dut =>
      dut.io.busRReq(0).valid.poke(false.B)
      dut.io.busRResp(0).ready.poke(true.B)
      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(0.U)
      dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

      val req = dut.io.busRReq(0)
      req.bits.regId.poke(0.U)
      req.bits.position.poke(5.U)
      req.bits.addr.poke("h1000".U)
      req.bits.addr1.poke("h2000".U)
      req.bits.pairedAddr.poke(true.B)
      req.bits.stride.poke("h40".U)
      req.bits.swizzle.poke(0.U)
      req.bits.portMask.poke("hff".U)
      req.bits.byteMode.poke(false.B)
      req.bits.dataType.poke(NeoMatDataType.bf16)
      req.bits.wideK.poke(false.B)
      req.bits.zeroPad.hiValid.poke(true.B)
      req.bits.zeroPad.wiValidMask.poke(fullZeroPadMask.U)
      req.bits.uramRange.lo.poke(0.U)
      req.bits.uramRange.hi.poke(48.U)
      req.bits.last.poke(false.B)
      req.valid.poke(true.B)

      while (!dut.io.uramIf.a.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      val expected = Seq.tabulate(4)(i => 0x1000 + i * 0x40) ++
        Seq.tabulate(4)(i => 0x2000 + i * 0x40)
      dut.io.uramIf.a.bits.port.zip(expected).foreach { case (port, addr) =>
        port.valid.expect(true.B)
        port.bits.address.expect(addr.U)
      }
    }
  }

  it should "backpressure one atomic response without consuming the URAM transaction" in {
    simulate(new MatMemLoadTaskIssue(
      loadParams, srcCount = 1, regIdWidth = 2, posWidth = 2)) { dut =>
      dut.io.busRReq(0).valid.poke(false.B)
      dut.io.busRResp(0).ready.poke(false.B)
      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.uramIf.d.valid.poke(true.B)
      dut.io.uramIf.d.bits.id.poke(0.U)
      dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

      dut.io.busRResp(0).valid.expect(true.B)
      dut.io.uramIf.d.ready.expect(false.B)
      dut.clock.step(2)
      dut.io.busRResp(0).valid.expect(true.B)

      dut.io.busRResp(0).ready.poke(true.B)
      dut.io.uramIf.d.ready.expect(true.B)
    }
  }

  behavior of "MatScaleLoadTaskIssue"

  it should "issue one aligned 32-byte word and preserve response backpressure" in {
    simulate(new MatScaleLoadTaskIssue(scaleParams, regIdWidth = 3, posWidth = 2)) { dut =>
      dut.io.busRReq.valid.poke(false.B)
      dut.io.busRResp.ready.poke(false.B)
      dut.io.uramIf.a.ready.poke(false.B)
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(0.U)
      dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

      val req = dut.io.busRReq
      req.bits.poke(0.U.asTypeOf(req.bits))
      req.bits.ownerId.poke(5.U)
      req.bits.position.poke(2.U)
      req.bits.addr.poke("h1240".U)
      req.bits.uramRange.lo.poke(0.U)
      req.bits.uramRange.hi.poke(48.U)
      req.valid.poke(true.B)

      dut.io.uramIf.a.valid.expect(true.B)
      dut.io.busRReq.ready.expect(false.B)
      dut.clock.step(2)
      dut.io.uramIf.a.bits.port(0).bits.address.expect("h1240".U)

      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.busRReq.ready.expect(true.B)
      dut.io.uramIf.a.bits.port(0).valid.expect(true.B)
      dut.io.uramIf.a.bits.port(0).bits.address.expect("h1240".U)
      dut.io.uramIf.a.bits.port(0).bits.byteEnable
        .expect(((BigInt(1) << scaleParams.channelWidth) - 1).U)
      val capturedId = dut.io.uramIf.a.bits.id.peek().litValue
      dut.clock.step()
      req.valid.poke(false.B)

      val bytes = (0 until scaleParams.channelWidth).map(i => (0x40 + i) & 0xff)
      val word = BigInt(bytes.reverse.map(v => f"$v%02x").mkString, 16)
      dut.io.uramIf.d.bits.id.poke(capturedId.U)
      dut.io.uramIf.d.bits.data.get(0).poke(word.U)
      dut.io.uramIf.d.valid.poke(true.B)

      dut.io.busRResp.valid.expect(true.B)
      dut.io.uramIf.d.ready.expect(false.B)
      dut.io.busRResp.bits.ownerId.expect(5.U)
      dut.io.busRResp.bits.position.expect(2.U)
      dut.io.busRResp.bits.data.zip(bytes).foreach { case (got, expected) =>
        got.expect(expected.U)
      }

      dut.clock.step(2)
      dut.io.busRResp.valid.expect(true.B)
      dut.io.uramIf.d.ready.expect(false.B)
      dut.io.busRResp.ready.poke(true.B)
      dut.io.uramIf.d.ready.expect(true.B)
    }
  }

  it should "omit the constant B position from the transport sideband" in {
    simulate(new MatScaleLoadTaskIssue(
      scaleParams, regIdWidth = 3, posWidth = 2, trackPosition = false)) { dut =>
      assert(dut.io.uramIf.a.bits.id.getWidth == 3)
      dut.io.busRReq.valid.poke(false.B)
      dut.io.busRResp.ready.poke(true.B)
      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(0.U)
      dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

      dut.io.busRReq.bits.poke(0.U.asTypeOf(dut.io.busRReq.bits))
      dut.io.busRReq.bits.ownerId.poke(5.U)
      dut.io.busRReq.bits.position.poke(2.U)
      dut.io.busRReq.bits.addr.poke("h1280".U)
      dut.io.busRReq.bits.uramRange.hi.poke(48.U)
      dut.io.busRReq.valid.poke(true.B)
      val capturedId = dut.io.uramIf.a.bits.id.peek().litValue
      dut.clock.step()

      dut.io.busRReq.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(capturedId.U)
      dut.io.uramIf.d.valid.poke(true.B)
      dut.io.busRResp.bits.ownerId.expect(5.U)
      dut.io.busRResp.bits.position.expect(0.U)
    }
  }

  behavior of "MatCReadTaskIssue"

  it should "return one atomic four-port response and preserve backpressure" in {
    val readParams = loadParams.copy(busChannel = 8, channelWidth = 32)
    simulate(new MatCReadTaskIssue(readParams, posWidth = 3)) { dut =>
      dut.io.busRReq.valid.poke(false.B)
      dut.io.busRResp.ready.poke(false.B)
      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(0.U)
      dut.io.uramIf.d.bits.data.get.foreach(_.poke(0.U))

      val req = dut.io.busRReq
      req.bits.poke(0.U.asTypeOf(req.bits))
      req.bits.uramRange.hi.poke(48.U)
      req.bits.position.poke(5.U)
      req.bits.addr.poke("h1000".U)
      req.bits.stride.poke("h40".U)
      req.valid.poke(true.B)

      dut.io.uramIf.a.valid.expect(true.B)
      val expectedAddresses = Seq.tabulate(4)(i => 0x1000 + i * 0x40)
      dut.io.uramIf.a.bits.port.zip(expectedAddresses).foreach { case (port, address) =>
        port.valid.expect(true.B)
        port.bits.address.expect(address.U)
        port.bits.byteEnable.expect(((BigInt(1) << readParams.channelWidth) - 1).U)
      }
      val capturedId = dut.io.uramIf.a.bits.id.peek().litValue
      dut.clock.step()
      req.valid.poke(false.B)

      val portElements = Seq.tabulate(4) { port =>
        Seq.tabulate(readParams.cN)(n => 0x1000 + port * 0x100 + n)
      }
      val portWords = portElements.map { elements =>
        elements.zipWithIndex.foldLeft(BigInt(0)) { case (word, (element, index)) =>
          word | (BigInt(element) << (index * 32))
        }
      }
      dut.io.uramIf.d.bits.id.poke(capturedId.U)
      dut.io.uramIf.d.bits.data.get.zip(portWords).foreach {
        case (sink, word) => sink.poke(word.U)
      }
      dut.io.uramIf.d.valid.poke(true.B)

      dut.io.busRResp.valid.expect(true.B)
      dut.io.busRResp.bits.position.expect(5.U)
      dut.io.uramIf.d.ready.expect(false.B)
      for (row <- 0 until 4; n <- 0 until readParams.cN) {
        dut.io.busRResp.bits.data(row)(n).expect(portElements(row)(n).U)
      }

      dut.clock.step(2)
      dut.io.busRResp.bits.position.expect(5.U)
      dut.io.busRResp.ready.poke(true.B)
      dut.io.uramIf.d.ready.expect(true.B)
      dut.clock.step()
      dut.io.uramIf.d.valid.poke(false.B)
    }
  }

  behavior of "MatMemStoreTaskIssue"

  it should "preserve channel payload ordering on URAM write requests" in {
    simulate(new MatMemStoreTaskIssue(storeParams)) { dut =>
      dut.io.busWReq.valid.poke(false.B)
      dut.io.uramIf.a.ready.poke(false.B)
      dut.io.uramIf.d.valid.poke(false.B)
      dut.io.uramIf.d.bits.id.poke(0.U)

      val payloads = Seq.tabulate(storeParams.busWriteChannel) { ch =>
        (0 until storeParams.channelWidth).map(i => (0x20 + ch * 0x20 + i) & 0xff)
      }

      for (ch <- 0 until storeParams.busWriteChannel) {
        dut.io.busWReq.bits.addr(ch).poke((0x2000 + ch * 0x40).U)
        dut.io.busWReq.bits.data(ch).zip(payloads(ch)).foreach {
          case (byte, value) => byte.poke(value.U)
        }
      }
      dut.io.busWReq.bits.swizzle.poke(0.U)
      dut.io.busWReq.bits.uramRange.lo.poke(0.U)
      dut.io.busWReq.bits.uramRange.hi.poke(48.U)
      dut.io.busWReq.bits.last.poke(true.B)

      dut.io.busWReq.valid.poke(true.B)
      dut.io.uramIf.a.valid.expect(true.B)
      dut.io.busWReq.ready.expect(false.B)

      dut.io.uramIf.a.ready.poke(true.B)
      dut.io.busWReq.ready.expect(true.B)
      dut.io.uramIf.a.bits.id.expect(1.U)
      dut.io.uramIf.a.bits.port.zipWithIndex.foreach { case (port, ch) =>
        port.valid.expect(true.B)
        port.bits.address.expect((0x2000 + ch * 0x40).U)
        val expectedWord = BigInt(payloads(ch).reverse.map(v => f"$v%02x").mkString, 16)
        port.bits.data.get.expect(expectedWord.U)
      }

      dut.io.uramIf.d.valid.poke(true.B)
      dut.io.uramIf.d.bits.id.poke(1.U)
      dut.io.busWResp.valid.expect(true.B)
      dut.io.busWResp.last.expect(true.B)
    }
  }
}
