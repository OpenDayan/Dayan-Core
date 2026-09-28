/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: BF16 conv B producer plus tile-register placement for one-hot kernel data.
 * Notes: Keep representative local-slot checks; do not expand into full convolution correctness tests.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class ConvBTileLoadProbe(params: MatTaskParams) extends Module {
  private val operand = MatOperandParams(params.cN, params.countBTile, 8, params.channelWidth)
  val producer = Module(new MatBProducerTaskGen(params))
  val tile = Module(new MatTileRegisters(params, operand))

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new MatBProducerTaskGenCmd(params)))
    val busReq = Decoupled(new MatTileReadReq(params, operand))
    val busResp = Flipped(Decoupled(
      new MatTileReadResp(params, operand)))
    val tileRe = Input(Bool())
    val tileRegId = Input(UInt(params.log2CountBTile.W))
    val tileBytes = Output(Vec(params.cN, Vec(params.cK, UInt(8.W))))
  })

  producer.io.cmdIn <> io.cmdIn
  producer.io.ackIn := false.B
  producer.io.ackOut.ready := true.B
  producer.io.releaseIn := false.B

  tile.io.cmdIn <> producer.io.cmdOut
  tile.io.busReq <> io.busReq
  tile.io.busResp <> io.busResp
  tile.io.re := io.tileRe
  tile.io.regId := io.tileRegId

  io.tileBytes := tile.io.data.asTypeOf(Vec(params.cN, Vec(params.cK, UInt(8.W))))
}

class ConvBTileLoadSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatTaskParams(
    addrWidth = 20,
    tcsr = MatTcsrParams(),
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

  private def pokeRespMeta(resp: MatTileReadResp, last: Boolean): Unit = {
    resp.info.dataType.poke(NeoMatDataType.bf16)
    resp.info.wideK.poke(false.B)
    resp.info.zeroPad.hiValid.poke(true.B)
    resp.info.zeroPad.wiValidMask.poke(fullZeroPadMask.U)
    resp.info.last.poke(last.B)
  }

  private def initIO(dut: ConvBTileLoadProbe): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.tileRe.poke(false.B)
    dut.io.tileRegId.poke(0.U)
    dut.io.busReq.ready.poke(true.B)
    dut.io.busResp.valid.poke(false.B)
    dut.io.busResp.bits.poke(0.U.asTypeOf(dut.io.busResp.bits))
  }

  private def pokeFullTileCmd(dut: ConvBTileLoadProbe): Unit = {
    dut.io.cmdIn.bits.dataType.poke(2.U)
    dut.io.cmdIn.bits.bf16.poke(true.B)
    dut.io.cmdIn.bits.addr.poke("h1000".U)
    dut.io.cmdIn.bits.coStride.poke(64.U)
    dut.io.cmdIn.bits.hkStride.poke(1024.U)
    dut.io.cmdIn.bits.wkStride.poke(1024.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.taskCi.poke(32.U)
    dut.io.cmdIn.bits.taskCo.poke(16.U)
    dut.io.cmdIn.bits.taskHk.poke(1.U)
    dut.io.cmdIn.bits.taskWk.poke(1.U)
    dut.io.cmdIn.bits.taskHo.poke(1.U)
    dut.io.cmdIn.bits.taskWo.poke(16.U)
  }

  private def driveOneHotRow(dut: ConvBTileLoadProbe, regId: Int, channel: Int, elemK: Int): Unit = {
    // A full, unmasked B-tile transaction returns all bus channels together.
    // Drive the complete transaction so every SRAM row checked below has been
    // initialized, with a one-hot BF16 payload only on the selected channel.
    dut.io.busResp.valid.poke(true.B)
    dut.io.busResp.bits.info.portMask.poke(((BigInt(1) << 8) - 1).U)
    dut.io.busResp.bits.info.regId.poke(regId.U)
    dut.io.busResp.bits.info.position.poke(0.U)
    pokeRespMeta(dut.io.busResp.bits, last = true)
    dut.io.busResp.bits.data.zipWithIndex.foreach { case (row, channelIdx) =>
      row.zipWithIndex.foreach { case (byte, idx) =>
        val value =
          if (channelIdx == channel && idx == elemK * 2) (bf16One & 0xff).U
          else if (channelIdx == channel && idx == elemK * 2 + 1) ((bf16One >> 8) & 0xff).U
          else 0.U
        byte.poke(value)
      }
    }
  }

  behavior of "MatBProducerTaskGen + MatTileRegisters"

  it should "place a BF16 onehot weight on the expected local co/k slot of the first B tile" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new ConvBTileLoadProbe(params)) { dut =>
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
      dut.io.busReq.bits.addr.expect("h1000".U)
      dut.io.busReq.bits.stride.expect(64.U)
      dut.io.busReq.bits.info.regId.expect(0.U)
      dut.io.busReq.bits.info.position.expect(0.U)

      driveOneHotRow(dut, regId = 0, channel = 7, elemK = 5)
      dut.clock.step()

      dut.io.busResp.valid.poke(false.B)
      dut.io.tileRe.poke(true.B)
      dut.io.tileRegId.poke(0.U)
      dut.clock.step()

      for (co <- 0 until params.cN; k <- 0 until params.cK) {
        val wordIdx = k / 4
        val wordByte = k % 4
        val expected =
          if (co == 7 && wordIdx == 5) packedBf16OneBytes(wordByte)
          else packedBf16ZeroBytes(wordByte)
        val observed = dut.io.tileBytes(co)(k).peek().litValue
        assert(observed == expected,
          s"B tile0 packed byte co=$co k=$k observed=0x${observed.toString(16)} expected=0x${Integer.toHexString(expected)}")
      }
    }
  }

  it should "place a BF16 onehot weight on the expected local co/k slot of the second B tile" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new ConvBTileLoadProbe(params)) { dut =>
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
      dut.io.busReq.bits.addr.expect("h1000".U)
      dut.io.busReq.bits.info.regId.expect(0.U)
      driveOneHotRow(dut, regId = 0, channel = 0, elemK = 0)
      dut.clock.step()
      dut.io.busResp.valid.poke(false.B)

      while (!dut.io.busReq.valid.peek().litToBoolean || dut.io.busReq.bits.info.regId.peek().litValue != 1) {
        dut.clock.step()
      }
      dut.io.busReq.valid.expect(true.B)
      dut.io.busReq.bits.addr.expect("h1200".U)
      dut.io.busReq.bits.stride.expect(64.U)
      dut.io.busReq.bits.info.regId.expect(1.U)
      dut.io.busReq.bits.info.position.expect(0.U)

      driveOneHotRow(dut, regId = 1, channel = 7, elemK = 5)
      dut.clock.step()

      dut.io.busResp.valid.poke(false.B)
      dut.io.tileRe.poke(true.B)
      dut.io.tileRegId.poke(1.U)
      dut.clock.step()

      for (co <- 0 until params.cN; k <- 0 until params.cK) {
        val wordIdx = k / 4
        val wordByte = k % 4
        val expected =
          if (co == 7 && wordIdx == 5) packedBf16OneBytes(wordByte)
          else packedBf16ZeroBytes(wordByte)
        val observed = dut.io.tileBytes(co)(k).peek().litValue
        assert(observed == expected,
          s"B tile1 packed byte co=$co k=$k observed=0x${observed.toString(16)} expected=0x${Integer.toHexString(expected)}")
      }
    }
  }
}
