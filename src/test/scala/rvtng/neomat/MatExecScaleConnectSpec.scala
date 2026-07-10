/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: MatExec scale data forwarding into DPArray modes for BF16, FP8, FP4, MXFP, and SINT4 commands.
 * Notes: BoringUtils taps are allowed here because DPArray mode/scale ports are the contract under test.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatExecScaleConnectHarness(params: MatParams) extends Module {
  private val inner = Module(new MatExec(params))
  private val aScalePosWidth = math.max(1, log2Ceil(params.sM * params.cM * 2))
  private val bScalePosWidth = math.max(1, log2Ceil(params.sN * params.cN * 2))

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
    val busAScaleReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountATile, aScalePosWidth))
    val busBScaleReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountBTile, bScalePosWidth))
    val busAResp = Input(Vec(params.busChannel, new MatInnerTileChannelReadResp(params, params.log2CountATile, 1)))
    val busBResp = Input(Vec(params.busChannel, new MatInnerTileChannelReadResp(params, params.log2CountBTile, 1)))
    val busAScaleResp = Input(Vec(params.busChannel, new MatInnerTileChannelReadResp(params, params.log2CountATile, aScalePosWidth)))
    val busBScaleResp = Input(Vec(params.busChannel, new MatInnerTileChannelReadResp(params, params.log2CountBTile, bScalePosWidth)))
    val busAAck = Input(Bool())
    val busBAck = Input(Bool())
    val busAScaleAck = Input(Bool())
    val busBScaleAck = Input(Bool())
    val flushScale = Input(Bool())
    val scaleQuiescent = Output(Bool())
  })

  inner.io <> io

  val dpaValid = IO(Output(Bool()))
  val dpaModeTF32 = IO(Output(Bool()))
  val dpaModeFP14 = IO(Output(Bool()))
  val dpaModeFP4 = IO(Output(Bool()))
  val dpaModeINT4 = IO(Output(Bool()))
  val dpaU4ScaleA0 = IO(Output(SInt(9.W)))
  val dpaU4ScaleB0 = IO(Output(SInt(9.W)))
  val dpaU8ScaleA0 = IO(Output(SInt(9.W)))
  val dpaU8ScaleB0 = IO(Output(SInt(9.W)))
  val dpaU8ScaleA = IO(Output(Vec(params.cM, SInt(9.W))))
  val dpaU8ScaleB = IO(Output(Vec(params.cN, SInt(9.W))))

  dpaValid := BoringUtils.tapAndRead(inner.dpa.io.in_valid)
  dpaModeTF32 := BoringUtils.tapAndRead(inner.dpa.io.in_mode_tf32)
  dpaModeFP14 := BoringUtils.tapAndRead(inner.dpa.io.in_mode_fp14)
  dpaModeFP4 := BoringUtils.tapAndRead(inner.dpa.io.in_mode_fp4)
  dpaModeINT4 := BoringUtils.tapAndRead(inner.dpa.io.in_mode_int4)
  dpaU4ScaleA0 := BoringUtils.tapAndRead(inner.dpa.io.in_u4_scale_a(0)(0))
  dpaU4ScaleB0 := BoringUtils.tapAndRead(inner.dpa.io.in_u4_scale_b(0)(0))
  dpaU8ScaleA0 := BoringUtils.tapAndRead(inner.dpa.io.in_u8_scale_a(0))
  dpaU8ScaleB0 := BoringUtils.tapAndRead(inner.dpa.io.in_u8_scale_b(0))
  for (i <- 0 until params.cM) {
    dpaU8ScaleA(i) := BoringUtils.tapAndRead(inner.dpa.io.in_u8_scale_a(i))
  }
  for (i <- 0 until params.cN) {
    dpaU8ScaleB(i) := BoringUtils.tapAndRead(inner.dpa.io.in_u8_scale_b(i))
  }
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
    cK = 32,
    busChannel = 2,
    channelWidth = 32
  )

  private def pokeLoad(load: DecoupledIO[DPALoadCmd], scaleEnable: Boolean, isA: Boolean): Unit = {
    val activeRows = if (isA) params.sM * params.cM else params.sN * params.cN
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
    load.bits.scale.windowStart.poke(scaleEnable.B)
    load.bits.scale.windowLast.poke(scaleEnable.B)
    load.bits.scale.windowBaseAddr.poke(0x80.U)
    load.bits.scale.rowStride.poke(params.channelWidth.U)
    load.bits.scale.activeRows.poke(activeRows.U)
    load.bits.scale.activeKGroups.poke(1.U)
    load.bits.scale.windowCmdCount.poke(1.U)
    load.bits.scale.rowValidMask.poke(((BigInt(1) << activeRows) - 1).U)
  }

  private def initResp[T <: MatInnerTileChannelReadResp](resp: Vec[T]): Unit = {
    resp.foreach { r =>
      r.valid.poke(false.B)
      r.regId.poke(0.U)
      r.position.poke(0.U)
      r.dataType.poke(NeoMatDataType.bf16)
      r.wideK.poke(false.B)
      r.zeroPad.hiValid.poke(true.B)
      r.zeroPad.wiValidMask.poke("b11".U)
      r.last.poke(false.B)
      r.data.foreach(_.poke(0.U))
    }
  }

  private def initIO(dut: MatExecScaleConnectHarness): Unit = {
    dut.io.ldA.valid.poke(false.B)
    dut.io.ldB.valid.poke(false.B)
    pokeLoad(dut.io.ldA, scaleEnable = false, isA = true)
    pokeLoad(dut.io.ldB, scaleEnable = false, isA = false)
    dut.io.calc.valid.poke(false.B)
    dut.io.calc.bits.dataType.poke(NeoMatDataType.bf16)
    dut.io.calc.bits.bf16.poke(true.B)
    dut.io.calc.bits.regA.poke(0.U)
    dut.io.calc.bits.regB.poke(0.U)
    dut.io.calc.bits.regC.poke(0.U)
    dut.io.calc.bits.scaleASlot.poke(0.U)
    dut.io.calc.bits.scaleBSlot.poke(0.U)
    dut.io.calc.bits.releaseA.poke(false.B)
    dut.io.calc.bits.releaseB.poke(false.B)
    dut.io.calc.bits.clear.poke(true.B)
    dut.io.calc.bits.writeback.poke(false.B)

    dut.io.result.ready.poke(true.B)
    dut.io.busAReq.ready.poke(true.B)
    dut.io.busBReq.ready.poke(true.B)
    dut.io.busAScaleReq.ready.poke(false.B)
    dut.io.busBScaleReq.ready.poke(false.B)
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

  private def issueLoad(load: DecoupledIO[DPALoadCmd], clock: Clock, scaleEnable: Boolean, isA: Boolean): Unit = {
    pokeLoad(load, scaleEnable, isA)
    load.valid.poke(true.B)
    while (!load.ready.peek().litToBoolean) {
      clock.step()
    }
    clock.step()
    load.valid.poke(false.B)
  }

  private def clearScaleResponse[T <: MatInnerTileChannelReadResp](resp: Vec[T]): Unit = {
    resp.foreach(_.valid.poke(false.B))
  }

  private def serveScaleWindow[T <: MatInnerTileChannelReadResp](
    req: DecoupledIO[MatInnerTileReadReq],
    resp: Vec[T],
    rowBytes: Seq[Int],
    clock: Clock
  ): Unit = {
    val expectedRequests = (rowBytes.length + params.busChannel - 1) / params.busChannel
    req.ready.poke(true.B)
    for (_ <- 0 until expectedRequests) {
      var waitCycles = 0
      while (!req.valid.peek().litToBoolean) {
        clock.step()
        waitCycles += 1
        assert(waitCycles < 40, "timed out waiting for MatExec static scale request")
      }
      val pos = req.bits.position.peek().litValue.toInt
      val rowBase = pos >> 1
      clock.step()
      req.ready.poke(false.B)
      for (c <- 0 until params.busChannel) {
        val row = rowBase + c
        resp(c).valid.poke((row < rowBytes.length).B)
        resp(c).position.poke(pos.U)
        resp(c).dataType.poke(NeoMatDataType.bf16)
        resp(c).wideK.poke(false.B)
        resp(c).zeroPad.hiValid.poke(true.B)
        resp(c).zeroPad.wiValidMask.poke("b11".U)
        resp(c).last.poke(false.B)
        for (i <- 0 until params.channelWidth) {
          resp(c).data(i).poke((if (i == 0 && row < rowBytes.length) rowBytes(row) else 0x7f).U)
        }
      }
      clock.step()
      clearScaleResponse(resp)
      req.ready.poke(true.B)
    }
    req.ready.poke(false.B)
    clock.step(3)
  }

  private def loadScales(dut: MatExecScaleConnectHarness, aRows: Seq[Int], bRows: Seq[Int]): Unit = {
    issueLoad(dut.io.ldA, dut.clock, scaleEnable = true, isA = true)
    serveScaleWindow(dut.io.busAScaleReq, dut.io.busAScaleResp, aRows, dut.clock)

    issueLoad(dut.io.ldB, dut.clock, scaleEnable = true, isA = false)
    serveScaleWindow(dut.io.busBScaleReq, dut.io.busBScaleResp, bRows, dut.clock)
  }

  private def issueCalc(
    dut: MatExecScaleConnectHarness,
    dataType: UInt,
    bf16: Boolean,
    scaleASlot: Int = 0,
    scaleBSlot: Int = 0
  ): Unit = {
    dut.io.calc.bits.dataType.poke(dataType)
    dut.io.calc.bits.bf16.poke(bf16.B)
    dut.io.calc.bits.regA.poke(0.U)
    dut.io.calc.bits.regB.poke(0.U)
    dut.io.calc.bits.regC.poke(0.U)
    dut.io.calc.bits.scaleASlot.poke(scaleASlot.U)
    dut.io.calc.bits.scaleBSlot.poke(scaleBSlot.U)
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

  behavior of "MatExec scale connection"

  it should "drive MXFP8 calc through the new FP14 DPArray mode" in {
    simulate(new MatExecScaleConnectHarness(params)) { dut =>
      initIO(dut)
      loadScales(dut, aRows = Seq(0x7f, 0x7f, 0x81, 0x7f), bRows = Seq(0x7e, 0x80))

      issueCalc(dut, NeoMatDataType.mxfp8E4M3, bf16 = false, scaleASlot = 1, scaleBSlot = 0)

      dut.dpaValid.expect(true.B)
      dut.dpaModeTF32.expect(false.B)
      dut.dpaModeFP14.expect(true.B)
      dut.dpaModeFP4.expect(false.B)
      dut.dpaModeINT4.expect(false.B)
      dut.dpaU4ScaleA0.expect(0.S)
      dut.dpaU4ScaleB0.expect(0.S)
      dut.dpaU8ScaleA0.expect(0.S)
      dut.dpaU8ScaleB0.expect(0.S)

      dut.clock.step(4)
      dut.dpaU8ScaleA0.expect(2.S)
      dut.dpaU8ScaleB0.expect((-1).S)
    }
  }

  it should "drive MXFP4 calc through FP4 mode with E8M0 DPUnit scales" in {
    simulate(new MatExecScaleConnectHarness(params)) { dut =>
      initIO(dut)
      loadScales(dut, aRows = Seq(0x81, 0x7f, 0x7f, 0x7f), bRows = Seq(0x7e, 0x80))

      issueCalc(dut, NeoMatDataType.mxfp4, bf16 = false)

      dut.dpaValid.expect(true.B)
      dut.dpaModeTF32.expect(false.B)
      dut.dpaModeFP14.expect(false.B)
      dut.dpaModeFP4.expect(true.B)
      dut.dpaModeINT4.expect(false.B)
      dut.dpaU4ScaleA0.expect(2.S)
      dut.dpaU4ScaleB0.expect((-1).S)
      dut.dpaU8ScaleA0.expect(0.S)
      dut.dpaU8ScaleB0.expect(0.S)
    }
  }

  it should "select the expected DPArray mode for BF16 plain FP8 FP4 and SINT4 calc" in {
    simulate(new MatExecScaleConnectHarness(params)) { dut =>
      initIO(dut)
      loadScales(dut, aRows = Seq(0x7f, 0x80, 0x7f, 0x7f), bRows = Seq(0x7e, 0x81))

      issueCalc(dut, NeoMatDataType.bf16, bf16 = true)

      dut.dpaValid.expect(true.B)
      dut.dpaModeTF32.expect(true.B)
      dut.dpaModeFP14.expect(false.B)
      dut.dpaModeFP4.expect(false.B)
      dut.dpaModeINT4.expect(false.B)

      while (!dut.io.calc.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      issueCalc(dut, NeoMatDataType.fp8E4M3, bf16 = false)

      dut.dpaValid.expect(true.B)
      dut.dpaModeTF32.expect(false.B)
      dut.dpaModeFP14.expect(true.B)
      dut.dpaModeFP4.expect(false.B)
      dut.dpaModeINT4.expect(false.B)
      dut.dpaU4ScaleA0.expect(0.S)
      dut.dpaU4ScaleB0.expect(0.S)
      dut.dpaU8ScaleA0.expect(0.S)
      dut.dpaU8ScaleB0.expect(0.S)

      while (!dut.io.calc.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      issueCalc(dut, NeoMatDataType.fp4, bf16 = false)

      dut.dpaValid.expect(true.B)
      dut.dpaModeTF32.expect(false.B)
      dut.dpaModeFP14.expect(false.B)
      dut.dpaModeFP4.expect(true.B)
      dut.dpaModeINT4.expect(false.B)
      dut.dpaU4ScaleA0.expect(0.S)
      dut.dpaU4ScaleB0.expect(0.S)
      dut.dpaU8ScaleA0.expect(0.S)
      dut.dpaU8ScaleB0.expect(0.S)

      while (!dut.io.calc.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      issueCalc(dut, NeoMatDataType.sint4, bf16 = false)

      dut.dpaValid.expect(true.B)
      dut.dpaModeTF32.expect(false.B)
      dut.dpaModeFP14.expect(false.B)
      dut.dpaModeFP4.expect(false.B)
      dut.dpaModeINT4.expect(true.B)
    }
  }

  // Regression: default A-window tail lanes must be forwarded from slot31 into DPArray scale ports.
  it should "forward default A scale tail lanes from slot31 to DPArray" in {
    val p = MatParams()
    val rows = p.sM * p.cM
    val slots = p.sM * p.sK
    val rowMask = (BigInt(1) << rows) - 1

    def rawFor(row: Int, k: Int): Int = 0x80 + ((row * 17 + k) & 0x7f)
    def exp(raw: Int): Int = raw - 127

    simulate(new MatExecScaleConnectHarness(p)) { dut =>
      dut.io.ldA.valid.poke(false.B)
      dut.io.ldB.valid.poke(false.B)
      dut.io.calc.valid.poke(false.B)
      dut.io.result.ready.poke(true.B)
      dut.io.busAReq.ready.poke(true.B)
      dut.io.busBReq.ready.poke(true.B)
      dut.io.busAScaleReq.ready.poke(false.B)
      dut.io.busBScaleReq.ready.poke(false.B)
      dut.io.busAAck.poke(false.B)
      dut.io.busBAck.poke(false.B)
      dut.io.busAScaleAck.poke(false.B)
      dut.io.busBScaleAck.poke(false.B)
      dut.io.flushScale.poke(false.B)
      dut.io.busAResp.foreach { resp =>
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
      dut.io.busBResp.foreach { resp =>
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
      dut.io.busAScaleResp.foreach { resp =>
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
      dut.io.busBScaleResp.foreach { resp =>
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
      dut.clock.step(4)

      for (slot <- 0 until slots) {
        dut.io.ldA.bits.regId.poke(slot.U)
        dut.io.ldA.bits.dataType.poke(NeoMatDataType.mxfp8E4M3)
        dut.io.ldA.bits.wideK.poke(false.B)
        dut.io.ldA.bits.addr.poke(0.U)
        dut.io.ldA.bits.stride.poke(0.U)
        dut.io.ldA.bits.swizzle.poke(0.U)
        dut.io.ldA.bits.zeroPad.hiValid.poke(true.B)
        dut.io.ldA.bits.zeroPad.wiValidMask.poke(((BigInt(1) << p.cM) - 1).U)
        dut.io.ldA.bits.scale.enable.poke(true.B)
        dut.io.ldA.bits.scale.addr.poke(0.U)
        dut.io.ldA.bits.scale.stride.poke(0.U)
        dut.io.ldA.bits.scale.zeroPad.hiValid.poke(true.B)
        dut.io.ldA.bits.scale.zeroPad.wiValidMask.poke(((BigInt(1) << p.cM) - 1).U)
        dut.io.ldA.bits.scale.windowStart.poke((slot == 0).B)
        dut.io.ldA.bits.scale.windowLast.poke((slot == slots - 1).B)
        dut.io.ldA.bits.scale.windowBaseAddr.poke(0x1000.U)
        dut.io.ldA.bits.scale.rowStride.poke(p.channelWidth.U)
        dut.io.ldA.bits.scale.activeRows.poke(rows.U)
        dut.io.ldA.bits.scale.activeKGroups.poke(p.sK.U)
        dut.io.ldA.bits.scale.windowCmdCount.poke(slots.U)
        dut.io.ldA.bits.scale.rowValidMask.poke(rowMask.U)
        dut.io.ldA.valid.poke(true.B)
        while (!dut.io.ldA.ready.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.clock.step()
      }
      dut.io.ldA.valid.poke(false.B)

      dut.io.busAScaleReq.ready.poke(true.B)
      for (_ <- 0 until rows / p.busChannel) {
        var waitCycles = 0
        while (!dut.io.busAScaleReq.valid.peek().litToBoolean) {
          dut.clock.step()
          waitCycles += 1
          assert(waitCycles < 80, "timed out waiting for default MatExec A scale prefetch request")
        }
        val pos = dut.io.busAScaleReq.bits.position.peek().litValue.toInt
        val rowBase = pos >> 1
        dut.clock.step()
        dut.io.busAScaleReq.ready.poke(false.B)

        for (c <- 0 until p.busChannel) {
          val row = rowBase + c
          dut.io.busAScaleResp(c).valid.poke((row < rows).B)
          dut.io.busAScaleResp(c).position.poke(pos.U)
          dut.io.busAScaleResp(c).last.poke((rowBase + p.busChannel >= rows).B)
          for (k <- 0 until p.channelWidth) {
            val raw = if (k < p.sK) rawFor(row, k) else 0x7f
            dut.io.busAScaleResp(c).data(k).poke(raw.U)
          }
        }
        dut.clock.step()
        dut.io.busAScaleResp.foreach { resp =>
          resp.valid.poke(false.B)
          resp.last.poke(false.B)
        }
        dut.io.busAScaleReq.ready.poke(true.B)
      }
      dut.io.busAScaleReq.ready.poke(false.B)
      dut.clock.step(4)

      dut.io.calc.bits.dataType.poke(NeoMatDataType.mxfp8E4M3)
      dut.io.calc.bits.bf16.poke(false.B)
      dut.io.calc.bits.regA.poke(0.U)
      dut.io.calc.bits.regB.poke(0.U)
      dut.io.calc.bits.regC.poke(0.U)
      dut.io.calc.bits.scaleASlot.poke(31.U)
      dut.io.calc.bits.scaleBSlot.poke(0.U)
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

      dut.dpaValid.expect(true.B)
      dut.clock.step(4)
      dut.dpaU8ScaleA(14).expect(exp(rawFor(30, 15)).S(9.W))
      dut.dpaU8ScaleA(15).expect(exp(rawFor(31, 15)).S(9.W))
    }
  }
}
