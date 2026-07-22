/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: datatype modes, slot-scale selection, MXFP4 group mapping, and MXFP8 Stage-4 scale alignment into DPArray.
 * Notes: BoringUtils taps are allowed because DPArray mode/scale ports are the contract under test.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

class MatExecScaleConnectHarness(params: MatParams) extends Module {
  private val inner = Module(new MatExec(params))
  private val aScalePositionWidth = MatScaleRegisters.positionWidth(params.cM, params.busChannel)
  private val bScalePositionWidth = MatScaleRegisters.positionWidth(params.cN, params.busChannel)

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
    val busAScaleReq = Decoupled(new MatInnerTileReadReq(
      params, params.log2CountATile, aScalePositionWidth))
    val busBScaleReq = Decoupled(new MatInnerTileReadReq(
      params, params.log2CountBTile, bScalePositionWidth))
    val busAResp = Input(Vec(params.busChannel,
      new MatInnerTileChannelReadResp(params, params.log2CountATile, 1)))
    val busBResp = Input(Vec(params.busChannel,
      new MatInnerTileChannelReadResp(params, params.log2CountBTile, 1)))
    val busAScaleResp = Input(Vec(params.busChannel,
      new MatInnerTileChannelReadResp(params, params.log2CountATile, aScalePositionWidth)))
    val busBScaleResp = Input(Vec(params.busChannel,
      new MatInnerTileChannelReadResp(params, params.log2CountBTile, bScalePositionWidth)))
    val busAAck = Input(Bool())
    val busBAck = Input(Bool())
    val busAScaleAck = Input(Bool())
    val busBScaleAck = Input(Bool())
  })

  inner.io <> io

  val dpaValid = IO(Output(Bool()))
  val dpaModeTF32 = IO(Output(Bool()))
  val dpaModeFP14 = IO(Output(Bool()))
  val dpaModeFP4 = IO(Output(Bool()))
  val dpaModeINT4 = IO(Output(Bool()))
  val dpaU4ScaleA = IO(Output(Vec(MatScaleRegisters.Mxfp4GroupsPerCalc, SInt(9.W))))
  val dpaU4ScaleB = IO(Output(Vec(MatScaleRegisters.Mxfp4GroupsPerCalc, SInt(9.W))))
  val dpaU8ScaleA0 = IO(Output(SInt(9.W)))
  val dpaU8ScaleB0 = IO(Output(SInt(9.W)))

  dpaValid := BoringUtils.tapAndRead(inner.dpa.io.in_valid)
  dpaModeTF32 := BoringUtils.tapAndRead(inner.dpa.io.in_mode_tf32)
  dpaModeFP14 := BoringUtils.tapAndRead(inner.dpa.io.in_mode_fp14)
  dpaModeFP4 := BoringUtils.tapAndRead(inner.dpa.io.in_mode_fp4)
  dpaModeINT4 := BoringUtils.tapAndRead(inner.dpa.io.in_mode_int4)
  for (group <- 0 until MatScaleRegisters.Mxfp4GroupsPerCalc) {
    // Pair 0/2/4/6 are the first pair consuming each K32 scale group.
    dpaU4ScaleA(group) := BoringUtils.tapAndRead(inner.dpa.io.in_u4_scale_a(0)(group * 2))
    dpaU4ScaleB(group) := BoringUtils.tapAndRead(inner.dpa.io.in_u4_scale_b(0)(group * 2))
  }
  dpaU8ScaleA0 := BoringUtils.tapAndRead(inner.dpa.io.in_u8_scale_a(0))
  dpaU8ScaleB0 := BoringUtils.tapAndRead(inner.dpa.io.in_u8_scale_b(0))
}

class MatExecScaleConnectSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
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

  private case class ScaleRequest(
    regId: BigInt,
    position: BigInt,
    portMask: BigInt,
    dataType: BigInt,
    wideK: Boolean,
    last: Boolean
  )

  private def pokeLoad(
    load: DecoupledIO[DPALoadCmd],
    regId: Int,
    dataType: UInt,
    wideK: Boolean,
    scaleEnable: Boolean
  ): Unit = {
    load.bits.regId.poke(regId.U)
    load.bits.dataType.poke(dataType)
    load.bits.wideK.poke(wideK.B)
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
    pokeLoad(dut.io.ldA, 0, NeoMatDataType.bf16, wideK = false, scaleEnable = false)
    pokeLoad(dut.io.ldB, 0, NeoMatDataType.bf16, wideK = false, scaleEnable = false)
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
    dut.io.busAScaleReq.ready.poke(false.B)
    dut.io.busBScaleReq.ready.poke(false.B)
    dut.io.busAAck.poke(false.B)
    dut.io.busBAck.poke(false.B)
    dut.io.busAScaleAck.poke(false.B)
    dut.io.busBScaleAck.poke(false.B)
    initResp(dut.io.busAResp)
    initResp(dut.io.busBResp)
    initResp(dut.io.busAScaleResp)
    initResp(dut.io.busBScaleResp)
    dut.clock.step(4)
  }

  private def issueLoad(
    load: DecoupledIO[DPALoadCmd],
    clock: Clock,
    regId: Int,
    dataType: UInt,
    wideK: Boolean
  ): Unit = {
    pokeLoad(load, regId, dataType, wideK, scaleEnable = true)
    load.valid.poke(true.B)
    var guard = 0
    while (!load.ready.peek().litToBoolean && guard < 100) {
      clock.step()
      guard += 1
    }
    assert(guard < 100, s"load regId=$regId did not become ready")
    clock.step()
    load.valid.poke(false.B)
  }

  private def collectScaleRequests(
    req: DecoupledIO[MatInnerTileReadReq],
    clock: Clock
  ): Seq[ScaleRequest] = {
    req.ready.poke(false.B)
    val requests = ArrayBuffer.empty[ScaleRequest]
    var complete = false
    var guard = 0
    while (!complete && guard < 200) {
      while (!req.valid.peek().litToBoolean && guard < 200) {
        clock.step()
        guard += 1
      }
      assert(guard < 200, "timed out waiting for a scale request")
      val captured = ScaleRequest(
        regId = req.bits.regId.peek().litValue,
        position = req.bits.position.peek().litValue,
        portMask = req.bits.portMask.peek().litValue,
        dataType = req.bits.dataType.peek().litValue,
        wideK = req.bits.wideK.peek().litToBoolean,
        last = req.bits.last.peek().litToBoolean
      )
      requests += captured
      complete = captured.last
      req.ready.poke(true.B)
      clock.step()
      req.ready.poke(false.B)
      guard += 1
    }
    assert(complete, "scale request sequence did not produce a last request")
    requests.toSeq
  }

  private def driveScaleResponse[T <: MatInnerTileChannelReadResp](
    resp: Vec[T],
    req: ScaleRequest,
    bytes: Seq[Int],
    clock: Clock
  ): Unit = {
    val activePorts = (0 until params.busChannel).filter(req.portMask.testBit)
    assert(bytes.length == activePorts.length,
      s"need ${activePorts.length} response bytes for portMask 0x${req.portMask.toString(16)}")
    initResp(resp)
    activePorts.zip(bytes).foreach { case (port, byte) =>
      val r = resp(port)
      r.valid.poke(true.B)
      r.regId.poke(req.regId.U)
      r.position.poke(req.position.U)
      r.dataType.poke(req.dataType.U)
      r.wideK.poke(req.wideK.B)
      r.zeroPad.hiValid.poke(true.B)
      r.zeroPad.wiValidMask.poke("b11".U)
      r.last.poke(req.last.B)
      r.data(0).poke(byte.U)
    }
    clock.step()
    initResp(resp)
  }

  private def assertRequestSequence(
    requests: Seq[ScaleRequest],
    regId: Int,
    dataType: UInt,
    wideK: Boolean,
    expectedGroups: Int
  ): Unit = {
    assert(requests.length == expectedGroups)
    assert(requests.forall(_.regId == regId))
    assert(requests.forall(_.portMask == 3))
    assert(requests.forall(_.dataType == dataType.litValue))
    assert(requests.forall(_.wideK == wideK))
    assert(requests.dropRight(1).forall(req => !req.last) && requests.last.last)
    assert(requests.map(_.position).distinct.length == expectedGroups)
  }

  private def loadScaleSlot[T <: MatInnerTileChannelReadResp](
    load: DecoupledIO[DPALoadCmd],
    req: DecoupledIO[MatInnerTileReadReq],
    resp: Vec[T],
    clock: Clock,
    dataType: UInt,
    wideK: Boolean,
    regId: Int,
    groupBytes: Seq[Seq[Int]]
  ): Seq[ScaleRequest] = {
    issueLoad(load, clock, regId, dataType, wideK)
    val requests = collectScaleRequests(req, clock)
    assertRequestSequence(requests, regId, dataType, wideK, groupBytes.length)
    requests.zip(groupBytes).foreach { case (captured, bytes) =>
      driveScaleResponse(resp, captured, bytes, clock)
    }
    clock.step(2)
    requests
  }

  private def issueCalc(
    dut: MatExecScaleConnectHarness,
    dataType: UInt,
    bf16: Boolean,
    regA: Int,
    regB: Int
  ): Unit = {
    dut.io.calc.bits.dataType.poke(dataType)
    dut.io.calc.bits.bf16.poke(bf16.B)
    dut.io.calc.bits.regA.poke(regA.U)
    dut.io.calc.bits.regB.poke(regB.U)
    dut.io.calc.bits.regC.poke(0.U)
    dut.io.calc.bits.releaseA.poke(false.B)
    dut.io.calc.bits.releaseB.poke(false.B)
    dut.io.calc.bits.clear.poke(true.B)
    dut.io.calc.bits.writeback.poke(false.B)
    dut.io.calc.valid.poke(true.B)
    var guard = 0
    while (!dut.io.calc.ready.peek().litToBoolean && guard < 100) {
      dut.clock.step()
      guard += 1
    }
    assert(guard < 100, "calc did not become ready")
    dut.clock.step()
    dut.io.calc.valid.poke(false.B)
  }

  private def expectModes(
    dut: MatExecScaleConnectHarness,
    tf32: Boolean,
    fp14: Boolean,
    fp4: Boolean,
    int4: Boolean
  ): Unit = {
    dut.dpaValid.expect(true.B)
    dut.dpaModeTF32.expect(tf32.B)
    dut.dpaModeFP14.expect(fp14.B)
    dut.dpaModeFP4.expect(fp4.B)
    dut.dpaModeINT4.expect(int4.B)
  }

  behavior of "MatExec scale connection"

  it should "select MXFP8 scale storage by payload regId" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatExecScaleConnectHarness(params)) { dut =>
      initIO(dut)
      loadScaleSlot(
        dut.io.ldA, dut.io.busAScaleReq, dut.io.busAScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp8E4M3,
        wideK = false,
        regId = 0,
        groupBytes = Seq(Seq(0x90, 0x91))
      )
      val selectedA = loadScaleSlot(
        dut.io.ldA, dut.io.busAScaleReq, dut.io.busAScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp8E4M3,
        wideK = false,
        regId = 1,
        groupBytes = Seq(Seq(0x7f, 0x81))
      )
      loadScaleSlot(
        dut.io.ldB, dut.io.busBScaleReq, dut.io.busBScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp8E4M3,
        wideK = false,
        regId = 0,
        groupBytes = Seq(Seq(0x91, 0x92))
      )
      val selectedB = loadScaleSlot(
        dut.io.ldB, dut.io.busBScaleReq, dut.io.busBScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp8E4M3,
        wideK = false,
        regId = 1,
        groupBytes = Seq(Seq(0x7e, 0x80))
      )
      assert(selectedA.length == 1 && selectedB.length == 1)

      issueCalc(dut, NeoMatDataType.mxfp8E4M3, bf16 = false,
        regA = 1, regB = 1)

      expectModes(dut, tf32 = false, fp14 = true, fp4 = false, int4 = false)
      dut.dpaU4ScaleA.foreach(_.expect(0.S))
      dut.dpaU4ScaleB.foreach(_.expect(0.S))
      // MXFP8 scale is presented on the DPArray Stage-4 interface.
      dut.clock.step(4)
      dut.dpaU8ScaleA0.expect(0.S)
      dut.dpaU8ScaleB0.expect((-1).S)
    }
  }

  it should "load all four MXFP4 groups and map them to DP pairs 0 2 4 and 6" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatExecScaleConnectHarness(params)) { dut =>
      initIO(dut)
      val decoyGroupsA = Seq(
        Seq(0x90, 0x94),
        Seq(0x91, 0x95),
        Seq(0x92, 0x96),
        Seq(0x93, 0x97)
      )
      val decoyGroupsB = Seq(
        Seq(0x98, 0x9c),
        Seq(0x99, 0x9d),
        Seq(0x9a, 0x9e),
        Seq(0x9b, 0x9f)
      )
      val selectedGroupsA = Seq(
        Seq(0x80, 0x70),
        Seq(0x81, 0x71),
        Seq(0x82, 0x72),
        Seq(0x83, 0x73)
      )
      val selectedGroupsB = Seq(
        Seq(0x7e, 0x90),
        Seq(0x7d, 0x91),
        Seq(0x7c, 0x92),
        Seq(0x7b, 0x93)
      )

      loadScaleSlot(
        dut.io.ldA, dut.io.busAScaleReq, dut.io.busAScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp4,
        wideK = true,
        regId = 0,
        groupBytes = decoyGroupsA
      )
      val selectedA = loadScaleSlot(
        dut.io.ldA, dut.io.busAScaleReq, dut.io.busAScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp4,
        wideK = true,
        regId = 1,
        groupBytes = selectedGroupsA
      )
      loadScaleSlot(
        dut.io.ldB, dut.io.busBScaleReq, dut.io.busBScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp4,
        wideK = true,
        regId = 0,
        groupBytes = decoyGroupsB
      )
      val selectedB = loadScaleSlot(
        dut.io.ldB, dut.io.busBScaleReq, dut.io.busBScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp4,
        wideK = true,
        regId = 1,
        groupBytes = selectedGroupsB
      )
      assert(selectedA.length == 4 && selectedB.length == 4)

      issueCalc(dut, NeoMatDataType.mxfp4, bf16 = false,
        regA = 1, regB = 1)

      expectModes(dut, tf32 = false, fp14 = false, fp4 = true, int4 = false)
      Seq(1, 2, 3, 4).zipWithIndex.foreach { case (expected, group) =>
        dut.dpaU4ScaleA(group).expect(expected.S)
      }
      Seq(-1, -2, -3, -4).zipWithIndex.foreach { case (expected, group) =>
        dut.dpaU4ScaleB(group).expect(expected.S)
      }
      dut.dpaU8ScaleA0.expect(0.S)
      dut.dpaU8ScaleB0.expect(0.S)
    }
  }

  it should "select the expected DPArray mode for unscaled BF16 FP8 FP4 and SINT4 calc" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatExecScaleConnectHarness(params)) { dut =>
      initIO(dut)

      issueCalc(dut, NeoMatDataType.bf16, bf16 = true,
        regA = 0, regB = 0)
      expectModes(dut, tf32 = true, fp14 = false, fp4 = false, int4 = false)

      issueCalc(dut, NeoMatDataType.fp8E4M3, bf16 = false,
        regA = 0, regB = 0)
      expectModes(dut, tf32 = false, fp14 = true, fp4 = false, int4 = false)
      dut.dpaU4ScaleA.foreach(_.expect(0.S))
      dut.dpaU4ScaleB.foreach(_.expect(0.S))
      dut.dpaU8ScaleA0.expect(0.S)
      dut.dpaU8ScaleB0.expect(0.S)

      issueCalc(dut, NeoMatDataType.fp4, bf16 = false,
        regA = 0, regB = 0)
      expectModes(dut, tf32 = false, fp14 = false, fp4 = true, int4 = false)
      dut.dpaU4ScaleA.foreach(_.expect(0.S))
      dut.dpaU4ScaleB.foreach(_.expect(0.S))
      dut.dpaU8ScaleA0.expect(0.S)
      dut.dpaU8ScaleB0.expect(0.S)

      issueCalc(dut, NeoMatDataType.sint4, bf16 = false,
        regA = 0, regB = 0)
      expectModes(dut, tf32 = false, fp14 = false, fp4 = false, int4 = true)
    }
  }
}
