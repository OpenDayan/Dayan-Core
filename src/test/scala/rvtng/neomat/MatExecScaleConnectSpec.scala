package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatExecScaleConnectHarness(params: MatParams) extends Module {
  private val inner = Module(new MatExec(params))

  val io = IO(new Bundle {
    val ldA = Flipped(Decoupled(new DPALoadCmd(params, params.log2CountATile)))
    val ldAAck = Output(Bool())
    val ldARelease = Output(Bool())
    val ldB = Flipped(Decoupled(new DPALoadCmd(params, params.log2CountBTile)))
    val ldBAck = Output(Bool())
    val ldBRelease = Output(Bool())
    val calc = Flipped(Decoupled(new DPACalcCmd(params)))
    val result = Decoupled(Vec(params.cM * params.cN, MatInnerSingedFP(params)))
    val busAReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountATile, 1))
    val busBReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountBTile, 1))
    val busAScaleReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountATile, 1))
    val busBScaleReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountBTile, 1))
    val busAResp = Input(Vec(params.busChannel, new MatInnerTileChannelReadResp(params, params.log2CountATile, 1)))
    val busBResp = Input(Vec(params.busChannel, new MatInnerTileChannelReadResp(params, params.log2CountBTile, 1)))
    val busAScaleResp = Input(Vec(params.busChannel, new MatInnerTileChannelReadResp(params, params.log2CountATile, 1)))
    val busBScaleResp = Input(Vec(params.busChannel, new MatInnerTileChannelReadResp(params, params.log2CountBTile, 1)))
    val busAAck = Input(Bool())
    val busBAck = Input(Bool())
    val busAScaleAck = Input(Bool())
    val busBScaleAck = Input(Bool())
    val flushScale = Input(Bool())
  })

  inner.io <> io

  val dpaValid = IO(Output(Bool()))
  val dpaAScale = IO(Output(chiselTypeOf(inner.dpa.a_scale)))
  val dpaBScale = IO(Output(chiselTypeOf(inner.dpa.b_scale)))

  dpaValid := BoringUtils.tapAndRead(inner.dpa.valid)
  dpaAScale := BoringUtils.tapAndRead(inner.dpa.a_scale)
  dpaBScale := BoringUtils.tapAndRead(inner.dpa.b_scale)
}

class MatExecScaleConnectSpec extends AnyFlatSpec with ChiselSim {
  private val params = MatParams(
    addrWidth = 12,
    MNKWidth = 8,
    sM = 2,
    sN = 1,
    sK = 2,
    cM = 2,
    cN = 2,
    cK = 2,
    busChannel = 2,
    channelWidth = 2
  )

  private def pokeLoad(load: DecoupledIO[DPALoadCmd], scaleEnable: Boolean): Unit = {
    load.bits.regId.poke(0.U)
    load.bits.addr.poke(0.U)
    load.bits.stride.poke(1.U)
    load.bits.swizzle.poke(0.U)
    load.bits.zeroPad.hiValid.poke(true.B)
    load.bits.zeroPad.wiValidMask.poke("b11".U)
    load.bits.scale.enable.poke(scaleEnable.B)
    load.bits.scale.addr.poke(0x80.U)
    load.bits.scale.stride.poke(1.U)
    load.bits.scale.zeroPad.hiValid.poke(true.B)
    load.bits.scale.zeroPad.wiValidMask.poke("b11".U)
  }

  private def initResp[T <: MatInnerTileChannelReadResp](resp: Vec[T]): Unit = {
    resp.foreach { r =>
      r.valid.poke(false.B)
      r.regId.poke(0.U)
      r.position.poke(0.U)
      r.data.foreach(_.poke(0.U))
    }
  }

  private def initIO(dut: MatExecScaleConnectHarness): Unit = {
    dut.io.ldA.valid.poke(false.B)
    dut.io.ldB.valid.poke(false.B)
    pokeLoad(dut.io.ldA, scaleEnable = false)
    pokeLoad(dut.io.ldB, scaleEnable = false)
    dut.io.calc.valid.poke(false.B)
    dut.io.calc.bits.dataType.poke(NeoMatDataType.bf16)
    dut.io.calc.bits.bf16.poke(true.B)
    dut.io.calc.bits.regA.poke(0.U)
    dut.io.calc.bits.regB.poke(0.U)
    dut.io.calc.bits.regC.poke(0.U)
    dut.io.calc.bits.releaseA.poke(false.B)
    dut.io.calc.bits.releaseB.poke(false.B)
    dut.io.calc.bits.clear.poke(true.B)
    dut.io.calc.bits.writeback.poke(false.B)

    dut.io.result.ready.poke(true.B)
    dut.io.busAReq.ready.poke(true.B)
    dut.io.busBReq.ready.poke(true.B)
    dut.io.busAScaleReq.ready.poke(true.B)
    dut.io.busBScaleReq.ready.poke(true.B)
    dut.io.busAAck.poke(false.B)
    dut.io.busBAck.poke(false.B)
    dut.io.busAScaleAck.poke(false.B)
    dut.io.busBScaleAck.poke(false.B)
    dut.io.flushScale.poke(false.B)
    initResp(dut.io.busAResp)
    initResp(dut.io.busBResp)
    initResp(dut.io.busAScaleResp)
    initResp(dut.io.busBScaleResp)
    dut.clock.step(4)
  }

  private def issueLoad(load: DecoupledIO[DPALoadCmd], clock: Clock, scaleEnable: Boolean): Unit = {
    pokeLoad(load, scaleEnable)
    load.valid.poke(true.B)
    while (!load.ready.peek().litToBoolean) {
      clock.step()
    }
    clock.step()
    load.valid.poke(false.B)
  }

  private def pokeScaleResponse[T <: MatInnerTileChannelReadResp](resp: Vec[T], bytes: Seq[Int]): Unit = {
    for (c <- 0 until params.busChannel) {
      val channelHasData = bytes.indices.exists(i => i / params.channelWidth == c)
      resp(c).valid.poke(channelHasData.B)
      resp(c).regId.poke(0.U)
      resp(c).position.poke(0.U)
      for (i <- 0 until params.channelWidth) {
        val idx = c * params.channelWidth + i
        resp(c).data(i).poke((if (idx < bytes.length) bytes(idx) else 0).U)
      }
    }
  }

  private def clearScaleResponse[T <: MatInnerTileChannelReadResp](resp: Vec[T]): Unit = {
    resp.foreach(_.valid.poke(false.B))
  }

  private def loadScales(dut: MatExecScaleConnectHarness, aBytes: Seq[Int], bBytes: Seq[Int]): Unit = {
    issueLoad(dut.io.ldA, dut.clock, scaleEnable = true)
    dut.io.busAScaleReq.valid.expect(true.B)
    dut.clock.step()
    pokeScaleResponse(dut.io.busAScaleResp, aBytes)
    dut.clock.step()
    clearScaleResponse(dut.io.busAScaleResp)

    issueLoad(dut.io.ldB, dut.clock, scaleEnable = true)
    dut.io.busBScaleReq.valid.expect(true.B)
    dut.clock.step()
    pokeScaleResponse(dut.io.busBScaleResp, bBytes)
    dut.clock.step()
    clearScaleResponse(dut.io.busBScaleResp)
  }

  private def issueCalc(dut: MatExecScaleConnectHarness, dataType: UInt, bf16: Boolean): Unit = {
    dut.io.calc.bits.dataType.poke(dataType)
    dut.io.calc.bits.bf16.poke(bf16.B)
    dut.io.calc.bits.regA.poke(0.U)
    dut.io.calc.bits.regB.poke(0.U)
    dut.io.calc.bits.regC.poke(0.U)
    dut.io.calc.bits.releaseA.poke(false.B)
    dut.io.calc.bits.releaseB.poke(false.B)
    dut.io.calc.bits.clear.poke(true.B)
    dut.io.calc.bits.writeback.poke(false.B)
    dut.io.calc.valid.poke(true.B)
    while (!dut.io.calc.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.calc.valid.poke(false.B)
  }

  private def expectZeroScales(dut: MatExecScaleConnectHarness): Unit = {
    dut.dpaAScale.foreach(_.foreach(_.expect(0.S(9.W))))
    dut.dpaBScale.foreach(_.foreach(_.expect(0.S(9.W))))
  }

  behavior of "MatExec scale connection"

  it should "drive loaded scales into DPA for MXFP8 calc" in {
    simulate(new MatExecScaleConnectHarness(params)) { dut =>
      initIO(dut)
      loadScales(dut, aBytes = Seq(3, 0xff), bBytes = Seq(0x80, 7))

      issueCalc(dut, NeoMatDataType.mxfp8E4M3, bf16 = false)

      dut.dpaValid.expect(true.B)
      dut.dpaAScale(0)(0).expect(3.S(9.W))
      dut.dpaAScale(1)(0).expect((-1).S(9.W))
      dut.dpaBScale(0)(0).expect((-128).S(9.W))
      dut.dpaBScale(1)(0).expect(7.S(9.W))
    }
  }

  it should "keep DPA scales zero for BF16 plain FP8 and unsupported MXFP8 E5M2 calc" in {
    simulate(new MatExecScaleConnectHarness(params)) { dut =>
      initIO(dut)
      loadScales(dut, aBytes = Seq(9, 10), bBytes = Seq(11, 12))

      issueCalc(dut, NeoMatDataType.bf16, bf16 = true)

      dut.dpaValid.expect(true.B)
      expectZeroScales(dut)

      while (!dut.io.calc.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      issueCalc(dut, NeoMatDataType.fp8E4M3, bf16 = false)

      dut.dpaValid.expect(true.B)
      expectZeroScales(dut)

      while (!dut.io.calc.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      issueCalc(dut, NeoMatDataType.mxfp8E5M2, bf16 = false)

      dut.dpaValid.expect(true.B)
      expectZeroScales(dut)
    }
  }
}
