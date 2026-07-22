/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: BF16 conv A producer plus tile-register placement for one-hot activation data.
 * Notes: Keep only representative slot/layout cases; broader numeric coverage belongs in cosim.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class ConvATileLoadProbe(params: MatParams) extends Module {
  val producer = Module(new ConvAProducerTaskGen(params))
  val tile = Module(new MatTileRegisters(params, params.log2CountATile, params.cM * params.cK))

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvAProducerTaskGenCmd(params)))
    val busReq = Decoupled(new MatTileReadReq(params, params.log2CountATile, 1))
    val busResp = Input(Vec(params.busChannel,
      new MatInnerTileChannelReadResp(params, params.log2CountATile, 1)))
    val tileRe = Input(Bool())
    val tileRegId = Input(UInt(params.log2CountATile.W))
    val tileBytes = Output(Vec(params.cM, Vec(params.cK, UInt(8.W))))
  })

  producer.io.cmdIn <> io.cmdIn
  producer.io.ackIn := false.B
  producer.io.ackOut.ready := true.B
  producer.io.releaseIn := false.B

  tile.io.cmdIn <> producer.io.cmdOut
  tile.io.busReq <> io.busReq
  tile.io.busResp := io.busResp
  tile.io.re := io.tileRe
  tile.io.regId := io.tileRegId

  io.tileBytes := tile.io.data.asTypeOf(Vec(params.cM, Vec(params.cK, UInt(8.W))))
}

class ConvATileLoadSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 2,
    sK = 16,
    cM = 8,
    cN = 8,
    cK = 32
  )

  private val bf16One = BigInt("3f80", 16)
  private val packedBf16ZeroBytes = Seq(0x00, 0x00, 0x00, 0x01)
  private val packedBf16OneBytes = Seq(0x00, 0x04, 0x00, 0x00)
  private val fullZeroPadMask = (BigInt(1) << params.cM) - 1

  private def pokeRespMeta(resp: MatInnerTileChannelReadResp, last: Boolean): Unit = {
    resp.dataType.poke(NeoMatDataType.bf16)
    resp.wideK.poke(false.B)
    resp.zeroPad.hiValid.poke(true.B)
    resp.zeroPad.wiValidMask.poke(fullZeroPadMask.U)
    resp.last.poke(last.B)
  }

  private def initIO(dut: ConvATileLoadProbe): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.tileRe.poke(false.B)
    dut.io.tileRegId.poke(0.U)
    dut.io.busReq.ready.poke(true.B)
    dut.io.busResp.foreach { resp =>
      resp.valid.poke(false.B)
      resp.regId.poke(0.U)
      resp.position.poke(0.U)
      pokeRespMeta(resp, last = false)
      resp.data.foreach(_.poke(0.U))
    }
  }

  private def pokeFullTileCmd(dut: ConvATileLoadProbe): Unit = {
    dut.io.cmdIn.bits.dataType.poke(2.U)
    dut.io.cmdIn.bits.bf16.poke(true.B)
    dut.io.cmdIn.bits.addr.poke(0.U)
    dut.io.cmdIn.bits.scaleEnable.poke(false.B)
    dut.io.cmdIn.bits.scaleBaseAddr.poke(0.U)
    dut.io.cmdIn.bits.scaleWiStride.poke(0.U)
    dut.io.cmdIn.bits.scaleHiStride.poke(0.U)
    dut.io.cmdIn.bits.hiStride.poke(1024.U)
    dut.io.cmdIn.bits.wiStride.poke(32.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.taskHi.poke(1.U)
    dut.io.cmdIn.bits.taskWi.poke(16.U)
    dut.io.cmdIn.bits.taskCi.poke(32.U)
    dut.io.cmdIn.bits.taskHk.poke(1.U)
    dut.io.cmdIn.bits.taskWk.poke(1.U)
    dut.io.cmdIn.bits.taskHo.poke(1.U)
    dut.io.cmdIn.bits.taskWo.poke(16.U)
    dut.io.cmdIn.bits.strideH.poke(1.U)
    dut.io.cmdIn.bits.strideW.poke(1.U)
    dut.io.cmdIn.bits.dilationH.poke(1.U)
    dut.io.cmdIn.bits.dilationW.poke(1.U)
    dut.io.cmdIn.bits.padU.poke(0.U)
    dut.io.cmdIn.bits.padL.poke(0.U)
  }

  private def driveOneHotRow(dut: ConvATileLoadProbe, regId: Int, channel: Int, elemK: Int): Unit = {
    // One URAM transaction returns all active ports as one composite response.
    // Keep the non-selected rows valid and filled with BF16 zero rather than
    // relying on untouched SRAM initialization for those rows.
    dut.io.busResp.zipWithIndex.foreach { case (resp, respChannel) =>
      resp.valid.poke(true.B)
      resp.regId.poke(regId.U)
      resp.position.poke(0.U)
      pokeRespMeta(resp, last = true)
      resp.data.zipWithIndex.foreach { case (byte, idx) =>
        val value =
          if (respChannel == channel && idx == elemK * 2) (bf16One & 0xff).U
          else if (respChannel == channel && idx == elemK * 2 + 1) ((bf16One >> 8) & 0xff).U
          else 0.U
        byte.poke(value)
      }
    }
  }

  behavior of "ConvAProducerTaskGen + MatTileRegisters"

  it should "place a BF16 onehot activation on the expected local w/k slot of the first A tile" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new ConvATileLoadProbe(params)) { dut =>
      initIO(dut)
      pokeFullTileCmd(dut)

      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      while (!dut.io.busReq.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.io.busReq.valid.expect(true.B)
      dut.io.busReq.bits.addr.expect(0.U)
      dut.io.busReq.bits.stride.expect(32.U)
      dut.io.busReq.bits.regId.expect(0.U)
      dut.io.busReq.bits.position.expect(0.U)

      driveOneHotRow(dut, regId = 0, channel = 3, elemK = 5)
      dut.clock.step()

      dut.io.busResp.foreach(_.valid.poke(false.B))
      dut.io.tileRe.poke(true.B)
      dut.io.tileRegId.poke(0.U)
      dut.clock.step()

      for (w <- 0 until params.cM; k <- 0 until params.cK) {
        val wordIdx = k / 4
        val wordByte = k % 4
        val expected =
          if (w == 3 && wordIdx == 5) packedBf16OneBytes(wordByte)
          else packedBf16ZeroBytes(wordByte)
        val observed = dut.io.tileBytes(w)(k).peek().litValue
        assert(observed == expected,
          s"A tile0 packed byte w=$w k=$k observed=0x${observed.toString(16)} expected=0x${Integer.toHexString(expected)}")
      }
    }
  }

  it should "place a BF16 onehot activation on the expected local w/k slot of the second A tile" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new ConvATileLoadProbe(params)) { dut =>
      initIO(dut)
      pokeFullTileCmd(dut)

      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      while (!dut.io.busReq.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.io.busReq.bits.addr.expect(0.U)
      dut.io.busReq.bits.regId.expect(0.U)
      driveOneHotRow(dut, regId = 0, channel = 0, elemK = 0)
      dut.clock.step()
      dut.io.busResp.foreach(_.valid.poke(false.B))

      while (!dut.io.busReq.valid.peek().litToBoolean || dut.io.busReq.bits.regId.peek().litValue != 1) {
        dut.clock.step()
      }
      dut.io.busReq.valid.expect(true.B)
      dut.io.busReq.bits.addr.expect(256.U)
      dut.io.busReq.bits.stride.expect(32.U)
      dut.io.busReq.bits.regId.expect(1.U)
      dut.io.busReq.bits.position.expect(0.U)

      driveOneHotRow(dut, regId = 1, channel = 3, elemK = 5)
      dut.clock.step()

      dut.io.busResp.foreach(_.valid.poke(false.B))
      dut.io.tileRe.poke(true.B)
      dut.io.tileRegId.poke(1.U)
      dut.clock.step()

      for (w <- 0 until params.cM; k <- 0 until params.cK) {
        val wordIdx = k / 4
        val wordByte = k % 4
        val expected =
          if (w == 3 && wordIdx == 5) packedBf16OneBytes(wordByte)
          else packedBf16ZeroBytes(wordByte)
        val observed = dut.io.tileBytes(w)(k).peek().litValue
        assert(observed == expected,
          s"A tile1 packed byte w=$w k=$k observed=0x${observed.toString(16)} expected=0x${Integer.toHexString(expected)}")
      }
    }
  }
}
