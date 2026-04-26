package rvtng.neomat

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

class ConvBTileLoadProbe(params: MatParams) extends Module {
  val producer = Module(new ConvBProducerTaskGen(params))
  val tile = Module(new MatTileRegisters(params, params.log2CountBTile, params.cN * params.cK))

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvBProducerTaskGenCmd(params)))
    val busReq = Decoupled(new MatTileReadReq(params, params.log2CountBTile, 1))
    val busResp = Input(Vec(params.busChannel,
      new MatInnerTileChannelReadResp(params, params.log2CountBTile, 1)))
    val tileRe = Input(Bool())
    val tileRegId = Input(UInt(params.log2CountBTile.W))
    val tileBf16 = Output(Vec(params.cN, Vec(params.cK / 2, UInt(16.W))))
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

  io.tileBf16 := tile.io.data.asTypeOf(Vec(params.cN, Vec(params.cK / 2, UInt(16.W))))
}

class ConvBTileLoadSpec extends AnyFlatSpec with ChiselScalatestTester {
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

  private def initIO(dut: ConvBTileLoadProbe): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.tileRe.poke(false.B)
    dut.io.tileRegId.poke(0.U)
    dut.io.busReq.ready.poke(true.B)
    dut.io.busResp.foreach { resp =>
      resp.valid.poke(false.B)
      resp.regId.poke(0.U)
      resp.position.poke(0.U)
      resp.data.foreach(_.poke(0.U))
    }
  }

  private def pokeFullTileCmd(dut: ConvBTileLoadProbe): Unit = {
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
    dut.io.busResp(channel).valid.poke(true.B)
    dut.io.busResp(channel).regId.poke(regId.U)
    dut.io.busResp(channel).position.poke(0.U)
    dut.io.busResp(channel).data.zipWithIndex.foreach { case (byte, idx) =>
      val value =
        if (idx == elemK * 2) (bf16One & 0xff).U
        else if (idx == elemK * 2 + 1) ((bf16One >> 8) & 0xff).U
        else 0.U
      byte.poke(value)
    }
  }

  behavior of "ConvBProducerTaskGen + MatTileRegisters"

  it should "place a BF16 onehot weight on the expected local co/k slot of the first B tile" in {
    test(new ConvBTileLoadProbe(params))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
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
      dut.io.busReq.bits.regId.expect(0.U)
      dut.io.busReq.bits.position.expect(0.U)

      driveOneHotRow(dut, regId = 0, channel = 7, elemK = 5)
      dut.clock.step()

      dut.io.busResp.foreach(_.valid.poke(false.B))
      dut.io.tileRe.poke(true.B)
      dut.io.tileRegId.poke(0.U)
      dut.clock.step()

      for (co <- 0 until params.cN; ci <- 0 until params.cK / 2) {
        val expected = if (co == 7 && ci == 5) bf16One.U else 0.U
        dut.io.tileBf16(co)(ci).expect(expected)
      }
    }
  }

  it should "place a BF16 onehot weight on the expected local co/k slot of the second B tile" in {
    test(new ConvBTileLoadProbe(params))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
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
      dut.io.busReq.bits.regId.expect(0.U)
      driveOneHotRow(dut, regId = 0, channel = 0, elemK = 0)
      dut.clock.step()
      dut.io.busResp.foreach(_.valid.poke(false.B))

      while (!dut.io.busReq.valid.peek().litToBoolean || dut.io.busReq.bits.regId.peek().litValue != 1) {
        dut.clock.step()
      }
      dut.io.busReq.valid.expect(true.B)
      dut.io.busReq.bits.addr.expect("h1200".U)
      dut.io.busReq.bits.stride.expect(64.U)
      dut.io.busReq.bits.regId.expect(1.U)
      dut.io.busReq.bits.position.expect(0.U)

      driveOneHotRow(dut, regId = 1, channel = 7, elemK = 5)
      dut.clock.step()

      dut.io.busResp.foreach(_.valid.poke(false.B))
      dut.io.tileRe.poke(true.B)
      dut.io.tileRegId.poke(1.U)
      dut.clock.step()

      for (co <- 0 until params.cN; ci <- 0 until params.cK / 2) {
        val expected = if (co == 7 && ci == 5) bf16One.U else 0.U
        dut.io.tileBf16(co)(ci).expect(expected)
      }
    }
  }
}
