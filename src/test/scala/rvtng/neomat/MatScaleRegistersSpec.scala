package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatScaleRegistersSpec extends AnyFlatSpec with ChiselSim {
  private val params = MatParams(
    addrWidth = 12,
    MNKWidth = 8,
    sM = 1,
    sN = 1,
    sK = 1,
    cM = 5,
    cN = 3,
    cK = 1,
    busChannel = 2,
    channelWidth = 1
  )
  private val lanes = params.cM
  private val log2CountXTile = 2
  private val fullMask = (BigInt(1) << params.cM) - 1

  private def e8m0Exp(raw: Int): Int = raw - 127

  private def initIO(dut: MatScaleRegisters): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdIn.bits.regId.poke(0.U)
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
    dut.io.busReq.ready.poke(false.B)
    dut.io.busResp.foreach { resp =>
      resp.valid.poke(false.B)
      resp.regId.poke(0.U)
      resp.position.poke(0.U)
      resp.data.foreach(_.poke(0.U))
    }
    dut.io.re.poke(false.B)
    dut.io.regId.poke(0.U)
    dut.io.flush.poke(false.B)
  }

  private def pokeCmd(
    dut: MatScaleRegisters,
    regId: Int,
    scaleEnable: Boolean,
    scaleAddr: Int = 0,
    scaleStride: Int = 0,
    hiValid: Boolean = true,
    wiMask: BigInt = fullMask
  ): Unit = {
    dut.io.cmdIn.bits.regId.poke(regId.U)
    dut.io.cmdIn.bits.addr.poke(0.U)
    dut.io.cmdIn.bits.stride.poke(0.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
    dut.io.cmdIn.bits.zeroPad.wiValidMask.poke(fullMask.U)
    dut.io.cmdIn.bits.scale.enable.poke(scaleEnable.B)
    dut.io.cmdIn.bits.scale.addr.poke(scaleAddr.U)
    dut.io.cmdIn.bits.scale.stride.poke(scaleStride.U)
    dut.io.cmdIn.bits.scale.zeroPad.hiValid.poke(hiValid.B)
    dut.io.cmdIn.bits.scale.zeroPad.wiValidMask.poke(wiMask.U)
  }

  private def issueCmd(
    dut: MatScaleRegisters,
    regId: Int,
    scaleEnable: Boolean,
    scaleAddr: Int = 0,
    scaleStride: Int = 0,
    hiValid: Boolean = true,
    wiMask: BigInt = fullMask
  ): Unit = {
    pokeCmd(dut, regId, scaleEnable, scaleAddr, scaleStride, hiValid, wiMask)
    dut.io.cmdIn.valid.poke(true.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  private def pokeScaleResponses(dut: MatScaleRegisters, regId: Int, bytes: Seq[Int]): Unit = {
    for (pos <- 0 until ((lanes + params.busChannel - 1) / params.busChannel)) {
      for (c <- 0 until params.busChannel) {
        val lane = pos * params.busChannel + c
        dut.io.busResp(c).valid.poke((lane < bytes.length).B)
        dut.io.busResp(c).regId.poke(regId.U)
        dut.io.busResp(c).position.poke(pos.U)
        dut.io.busResp(c).data(0).poke((if (lane < bytes.length) bytes(lane) else 0).U)
      }
      dut.clock.step()
      dut.io.busResp.foreach(_.valid.poke(false.B))
    }
  }

  private def readReg(dut: MatScaleRegisters, regId: Int): Unit = {
    dut.io.regId.poke(regId.U)
    dut.io.re.poke(true.B)
    dut.clock.step()
    dut.io.re.poke(false.B)
  }

  behavior of "MatScaleRegisters"

  it should "accept disabled scale commands without issuing bus requests" in {
    simulate(new MatScaleRegisters(params, log2CountXTile, lanes)) { dut =>
      initIO(dut)
      dut.io.busReq.ready.poke(true.B)

      for (regId <- 0 until 3) {
        pokeCmd(dut, regId, scaleEnable = false)
        dut.io.cmdIn.valid.poke(true.B)
        dut.io.cmdIn.ready.expect(true.B)
        dut.io.busReq.valid.expect(false.B)
        dut.clock.step()
        dut.io.busReq.valid.expect(false.B)
      }

      dut.io.cmdIn.valid.poke(false.B)
      dut.io.cmdIn.ready.expect(true.B)
    }
  }

  it should "issue scale read requests with expected address stride and last" in {
    simulate(new MatScaleRegisters(params, log2CountXTile, lanes)) { dut =>
      initIO(dut)
      dut.io.busReq.ready.poke(true.B)

      issueCmd(dut, regId = 2, scaleEnable = true, scaleAddr = 0x40, scaleStride = 3)

      val expectedAddrs = Seq(0x40, 0x46, 0x4c)
      for (pos <- expectedAddrs.indices) {
        while (!dut.io.busReq.valid.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.io.busReq.bits.regId.expect(2.U)
        dut.io.busReq.bits.position.expect(pos.U)
        dut.io.busReq.bits.addr.expect(expectedAddrs(pos).U)
        dut.io.busReq.bits.stride.expect(3.U)
        dut.io.busReq.bits.swizzle.expect(0.U)
        dut.io.busReq.bits.byteMode.expect(true.B)
        dut.io.busReq.bits.last.expect((pos == expectedAddrs.length - 1).B)
        dut.clock.step()
      }

      dut.io.busReq.valid.expect(false.B)
    }
  }

  it should "read back E8M0 scale bytes as unbiased exponents" in {
    simulate(new MatScaleRegisters(params, log2CountXTile, lanes)) { dut =>
      initIO(dut)
      dut.io.busReq.ready.poke(true.B)

      issueCmd(dut, regId = 1, scaleEnable = true, scaleAddr = 0x10, scaleStride = 1)
      while (dut.io.busReq.valid.peek().litToBoolean) {
        dut.clock.step()
      }

      pokeScaleResponses(dut, regId = 1, bytes = Seq(0x80, 0x7e, 0x00, 0xff, 0x81))
      readReg(dut, regId = 1)

      dut.io.data(0).expect(1.S(9.W))
      dut.io.data(1).expect((-1).S(9.W))
      dut.io.data(2).expect((-127).S(9.W))
      dut.io.data(3).expect(128.S(9.W))
      dut.io.data(4).expect(2.S(9.W))
    }
  }

  it should "write zero for scale lanes masked by padding" in {
    simulate(new MatScaleRegisters(params, log2CountXTile, lanes)) { dut =>
      initIO(dut)
      dut.io.busReq.ready.poke(true.B)

      issueCmd(dut, regId = 0, scaleEnable = true, scaleAddr = 0x20, scaleStride = 1, wiMask = BigInt("10101", 2))
      while (dut.io.busReq.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      pokeScaleResponses(dut, regId = 0, bytes = Seq(0x80, 0x81, 0x82, 0x83, 0x84))
      readReg(dut, regId = 0)
      dut.io.data(0).expect(1.S(9.W))
      dut.io.data(1).expect(0.S(9.W))
      dut.io.data(2).expect(3.S(9.W))
      dut.io.data(3).expect(0.S(9.W))
      dut.io.data(4).expect(5.S(9.W))

      issueCmd(dut, regId = 3, scaleEnable = true, scaleAddr = 0x30, scaleStride = 1, hiValid = false)
      while (dut.io.busReq.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      pokeScaleResponses(dut, regId = 3, bytes = Seq(1, 2, 3, 4, 5))
      readReg(dut, regId = 3)
      dut.io.data.foreach(_.expect(0.S(9.W)))
    }
  }

  it should "merge contiguous scale lanes into aligned beat reads" in {
    val mergeParams = MatParams(
      addrWidth = 12,
      MNKWidth = 8,
      sM = 1,
      sN = 1,
      sK = 1,
      cM = 5,
      cN = 1,
      cK = 1,
      busChannel = 2,
      channelWidth = 8
    )
    simulate(new MatScaleRegisters(mergeParams, log2CountXTile = 2, lanes = 4)) { dut =>
      initIO(dut)
      dut.io.busReq.ready.poke(true.B)

      issueCmd(dut, regId = 1, scaleEnable = true, scaleAddr = 0x16, scaleStride = 1)
      while (!dut.io.busReq.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.io.busReq.bits.addr.expect(0x10.U)
      dut.io.busReq.bits.stride.expect(8.U)
      dut.io.busReq.bits.byteMode.expect(false.B)
      dut.io.busReq.bits.portMask.expect("b11".U)
      dut.io.busReq.bits.last.expect(true.B)
      dut.clock.step()

      dut.io.busResp(0).valid.poke(true.B)
      dut.io.busResp(0).regId.poke(1.U)
      dut.io.busResp(0).position.poke(0.U)
      dut.io.busResp(1).valid.poke(true.B)
      dut.io.busResp(1).regId.poke(1.U)
      dut.io.busResp(1).position.poke(0.U)
      for (i <- 0 until mergeParams.channelWidth) {
        dut.io.busResp(0).data(i).poke((0x10 + i).U)
        dut.io.busResp(1).data(i).poke((0x20 + i).U)
      }
      dut.clock.step()
      dut.io.busResp.foreach(_.valid.poke(false.B))

      dut.io.regId.poke(1.U)
      dut.io.re.poke(true.B)
      dut.clock.step()
      dut.io.re.poke(false.B)
      dut.io.data(0).expect(e8m0Exp(0x16).S(9.W))
      dut.io.data(1).expect(e8m0Exp(0x17).S(9.W))
      dut.io.data(2).expect(e8m0Exp(0x20).S(9.W))
      dut.io.data(3).expect(e8m0Exp(0x21).S(9.W))
    }
  }

  it should "cache aligned scale beats and reuse them across K groups" in {
    val cacheParams = MatParams(
      addrWidth = 12,
      MNKWidth = 8,
      sM = 1,
      sN = 1,
      sK = 1,
      cM = 5,
      cN = 1,
      cK = 1,
      busChannel = 2,
      channelWidth = 8
    )
    simulate(new MatScaleRegisters(cacheParams, log2CountXTile = 2, lanes = 4)) { dut =>
      initIO(dut)
      dut.io.busReq.ready.poke(true.B)

      issueCmd(dut, regId = 0, scaleEnable = true, scaleAddr = 0x03, scaleStride = 8)
      dut.io.busReq.bits.byteMode.expect(false.B)
      dut.io.busReq.bits.portMask.expect("b11".U)
      dut.clock.step()
      dut.io.busReq.bits.portMask.expect("b11".U)
      dut.io.busReq.bits.last.expect(true.B)
      dut.clock.step()

      for (pos <- 0 until 2) {
        for (c <- 0 until cacheParams.busChannel) {
          dut.io.busResp(c).valid.poke(true.B)
          dut.io.busResp(c).regId.poke(0.U)
          dut.io.busResp(c).position.poke(pos.U)
          for (i <- 0 until cacheParams.channelWidth) {
            dut.io.busResp(c).data(i).poke((pos * 0x40 + c * 0x20 + i).U)
          }
        }
        dut.clock.step()
        dut.io.busResp.foreach(_.valid.poke(false.B))
      }

      dut.io.regId.poke(0.U)
      dut.io.re.poke(true.B)
      dut.clock.step()
      dut.io.re.poke(false.B)
      dut.io.data(0).expect(e8m0Exp(0x03).S(9.W))
      dut.io.data(1).expect(e8m0Exp(0x23).S(9.W))
      dut.io.data(2).expect(e8m0Exp(0x43).S(9.W))
      dut.io.data(3).expect(e8m0Exp(0x63).S(9.W))

      issueCmd(dut, regId = 1, scaleEnable = true, scaleAddr = 0x04, scaleStride = 8)
      dut.io.localAck.expect(true.B)
      dut.io.busReq.valid.expect(false.B)
      dut.clock.step()
      dut.io.localAck.expect(false.B)

      dut.io.regId.poke(1.U)
      dut.io.re.poke(true.B)
      dut.clock.step()
      dut.io.re.poke(false.B)
      dut.io.data(0).expect(e8m0Exp(0x04).S(9.W))
      dut.io.data(1).expect(e8m0Exp(0x24).S(9.W))
      dut.io.data(2).expect(e8m0Exp(0x44).S(9.W))
      dut.io.data(3).expect(e8m0Exp(0x64).S(9.W))

      dut.io.flush.poke(true.B)
      dut.clock.step()
      dut.io.flush.poke(false.B)
      issueCmd(dut, regId = 2, scaleEnable = true, scaleAddr = 0x05, scaleStride = 8)
      dut.io.busReq.bits.portMask.expect("b11".U)
    }
  }

  it should "merge strided scale lanes that fit in aligned beat reads" in {
    val stridedParams = MatParams(
      addrWidth = 12,
      MNKWidth = 8,
      sM = 2,
      sN = 1,
      sK = 1,
      cM = 16,
      cN = 8,
      cK = 1,
      busChannel = 8,
      channelWidth = 32
    )
    val stridedLanes = 16
    val stridedFullMask = (BigInt(1) << stridedLanes) - 1

    simulate(new MatScaleRegisters(stridedParams, log2CountXTile = 2, lanes = stridedLanes)) { dut =>
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.cmdIn.bits.regId.poke(1.U)
      dut.io.cmdIn.bits.addr.poke(0.U)
      dut.io.cmdIn.bits.stride.poke(0.U)
      dut.io.cmdIn.bits.swizzle.poke(0.U)
      dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
      dut.io.cmdIn.bits.zeroPad.wiValidMask.poke(stridedFullMask.U)
      dut.io.cmdIn.bits.scale.enable.poke(true.B)
      dut.io.cmdIn.bits.scale.addr.poke(0x101.U)
      dut.io.cmdIn.bits.scale.stride.poke(2.U)
      dut.io.cmdIn.bits.scale.zeroPad.hiValid.poke(true.B)
      dut.io.cmdIn.bits.scale.zeroPad.wiValidMask.poke(stridedFullMask.U)
      dut.io.busReq.ready.poke(true.B)
      dut.io.busResp.foreach { resp =>
        resp.valid.poke(false.B)
        resp.regId.poke(0.U)
        resp.position.poke(0.U)
        resp.data.foreach(_.poke(0.U))
      }
      dut.io.re.poke(false.B)
      dut.io.regId.poke(0.U)
      dut.io.flush.poke(false.B)

      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      while (!dut.io.busReq.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.io.busReq.bits.addr.expect(0x100.U)
      dut.io.busReq.bits.stride.expect(32.U)
      dut.io.busReq.bits.byteMode.expect(false.B)
      dut.io.busReq.bits.portMask.expect("b00000001".U)
      dut.io.busReq.bits.last.expect(true.B)
      dut.clock.step()
      dut.io.busReq.valid.expect(false.B)

      dut.io.busResp(0).valid.poke(true.B)
      dut.io.busResp(0).regId.poke(1.U)
      dut.io.busResp(0).position.poke(0.U)
      for (i <- 0 until stridedParams.channelWidth) {
        dut.io.busResp(0).data(i).poke(i.U)
      }
      dut.clock.step()
      dut.io.busResp(0).valid.poke(false.B)

      dut.io.regId.poke(1.U)
      dut.io.re.poke(true.B)
      dut.clock.step()
      dut.io.re.poke(false.B)
      for (lane <- 0 until stridedLanes) {
        dut.io.data(lane).expect(e8m0Exp(1 + 2 * lane).S(9.W))
      }
    }
  }
}
