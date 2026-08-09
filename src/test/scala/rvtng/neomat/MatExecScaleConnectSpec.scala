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
    val result = Valid(new MatResultRowBlock(params))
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
  val dpaU4ScaleASpatial = IO(Output(Vec(params.cM / 4, SInt(9.W))))
  val dpaU4ScaleBSpatial = IO(Output(Vec(params.cN / 4, SInt(9.W))))
  val dpaU8ScaleASpatial = IO(Output(Vec(params.cM / 4, SInt(9.W))))
  val dpaU8ScaleBSpatial = IO(Output(Vec(params.cN / 4, SInt(9.W))))

  dpaValid := BoringUtils.tapAndRead(inner.dpa.io.in_valid)
  dpaModeTF32 := BoringUtils.tapAndRead(inner.dpa.io.in_mode_tf32)
  dpaModeFP14 := BoringUtils.tapAndRead(inner.dpa.io.in_mode_fp14)
  dpaModeFP4 := BoringUtils.tapAndRead(inner.dpa.io.in_mode_fp4)
  dpaModeINT4 := BoringUtils.tapAndRead(inner.dpa.io.in_mode_int4)
  for (group <- 0 until MatScaleRegisters.Mxfp4GroupsPerCalc) {
    // Pair 0/2/4/6 are the first pair consuming each K32 scale group.
    dpaU4ScaleA(group) := BoringUtils.tapAndRead(inner.dpa.io.in_scale_a(0)(group * 2))
    dpaU4ScaleB(group) := BoringUtils.tapAndRead(inner.dpa.io.in_scale_b(0)(group * 2))
  }
  dpaU8ScaleA0 := BoringUtils.tapAndRead(inner.dpa.io.in_u8_scale_a(0))
  dpaU8ScaleB0 := BoringUtils.tapAndRead(inner.dpa.io.in_u8_scale_b(0))
  for (group <- 0 until params.cM / 4) {
    dpaU4ScaleASpatial(group) :=
      BoringUtils.tapAndRead(inner.dpa.io.in_scale_a(group * 4)(0))
    dpaU8ScaleASpatial(group) :=
      BoringUtils.tapAndRead(inner.dpa.io.in_u8_scale_a(group * 4))
  }
  for (group <- 0 until params.cN / 4) {
    dpaU4ScaleBSpatial(group) :=
      BoringUtils.tapAndRead(inner.dpa.io.in_scale_b(group * 4)(0))
    dpaU8ScaleBSpatial(group) :=
      BoringUtils.tapAndRead(inner.dpa.io.in_u8_scale_b(group * 4))
  }
}

class MatExecScaleConnectSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    addrWidth = 12,
    MNKWidth = 8,
    sM = 2,
    sN = 2,
    sK = 2,
    cM = 4,
    cN = 8,
    cK = 32,
    busChannel = 8,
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
    load.bits.zeroPad.wiValidMask.poke(((BigInt(1) << params.cM) - 1).U)
    load.bits.scale.enable.poke(scaleEnable.B)
    load.bits.scale.addr.poke(0x80.U)
    load.bits.scale.stride.poke(1.U)
    load.bits.scale.zeroPad.hiValid.poke(true.B)
    load.bits.scale.zeroPad.wiValidMask.poke(((BigInt(1) << params.cM) - 1).U)
  }

  private def initResp[T <: MatInnerTileChannelReadResp](resp: Vec[T]): Unit = {
    resp.foreach { r =>
      r.valid.poke(false.B)
      r.regId.poke(0.U)
      r.position.poke(0.U)
      r.dataType.poke(NeoMatDataType.bf16)
      r.wideK.poke(false.B)
      r.zeroPad.hiValid.poke(true.B)
      r.zeroPad.wiValidMask.poke(((BigInt(1) << params.cM) - 1).U)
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
    dut.io.calc.bits.cSlotMask.poke("b0001".U)
    dut.io.calc.bits.releaseA.poke(false.B)
    dut.io.calc.bits.releaseB.poke(false.B)
    dut.io.calc.bits.clear.poke(true.B)
    dut.io.calc.bits.writeback.poke(false.B)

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
      r.zeroPad.wiValidMask.poke(((BigInt(1) << params.cM) - 1).U)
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
    assert(requests.forall(_.portMask != 0))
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
    dut.io.calc.bits.cSlotMask.poke("b0001".U)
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
        groupBytes = Seq(Seq(0x90, 0x91, 0x92, 0x93))
      )
      val selectedA = loadScaleSlot(
        dut.io.ldA, dut.io.busAScaleReq, dut.io.busAScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp8E4M3,
        wideK = false,
        regId = 1,
        groupBytes = Seq(Seq(0x7f, 0x81, 0x82, 0x83))
      )
      loadScaleSlot(
        dut.io.ldB, dut.io.busBScaleReq, dut.io.busBScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp8E4M3,
        wideK = false,
        regId = 0,
        groupBytes = Seq(Seq(0x91, 0x92, 0x93, 0x94, 0x95, 0x96, 0x97, 0x98))
      )
      val selectedB = loadScaleSlot(
        dut.io.ldB, dut.io.busBScaleReq, dut.io.busBScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp8E4M3,
        wideK = false,
        regId = 1,
        groupBytes = Seq(Seq(0x7e, 0x80, 0x81, 0x82, 0x83, 0x84, 0x85, 0x86))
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
        Seq(0x90, 0x94, 0x98, 0x9c),
        Seq(0x91, 0x95, 0x99, 0x9d),
        Seq(0x92, 0x96, 0x9a, 0x9e),
        Seq(0x93, 0x97, 0x9b, 0x9f)
      )
      val decoyGroupsB = Seq(
        Seq(0x98, 0x9c, 0xa0, 0xa4, 0xa8, 0xac, 0xb0, 0xb4),
        Seq(0x99, 0x9d, 0xa1, 0xa5, 0xa9, 0xad, 0xb1, 0xb5),
        Seq(0x9a, 0x9e, 0xa2, 0xa6, 0xaa, 0xae, 0xb2, 0xb6),
        Seq(0x9b, 0x9f, 0xa3, 0xa7, 0xab, 0xaf, 0xb3, 0xb7)
      )
      val selectedGroupsA = Seq(
        Seq(0x80, 0x70, 0x60, 0x50),
        Seq(0x81, 0x71, 0x61, 0x51),
        Seq(0x82, 0x72, 0x62, 0x52),
        Seq(0x83, 0x73, 0x63, 0x53)
      )
      val selectedGroupsB = Seq(
        Seq(0x7e, 0x90, 0x91, 0x92, 0x93, 0x94, 0x95, 0x96),
        Seq(0x7d, 0x91, 0x92, 0x93, 0x94, 0x95, 0x96, 0x97),
        Seq(0x7c, 0x92, 0x93, 0x94, 0x95, 0x96, 0x97, 0x98),
        Seq(0x7b, 0x93, 0x94, 0x95, 0x96, 0x97, 0x98, 0x99)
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

class MatExecScaleSpatialSkewSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    addrWidth = 12,
    MNKWidth = 8,
    sM = 2,
    sN = 2,
    sK = 4,
    cM = 16,
    cN = 8,
    cK = 32,
    busChannel = 8,
    channelWidth = 32
  )
  private val allLaneMask = (BigInt(1) << params.cM) - 1

  private case class CapturedRequest(
    position: BigInt,
    portMask: BigInt,
    last: Boolean
  )

  private def initResp[T <: MatInnerTileChannelReadResp](resp: Vec[T]): Unit = {
    resp.foreach { r =>
      r.valid.poke(false.B)
      r.regId.poke(0.U)
      if (r.position.getWidth > 0) r.position.poke(0.U)
      r.dataType.poke(NeoMatDataType.bf16)
      r.wideK.poke(false.B)
      r.zeroPad.hiValid.poke(true.B)
      r.zeroPad.wiValidMask.poke(allLaneMask.U)
      r.last.poke(false.B)
      r.data.foreach(_.poke(0.U))
    }
  }

  private def pokeLoad(
    load: DecoupledIO[DPALoadCmd],
    slot: Int,
    dataType: UInt,
    wideK: Boolean
  ): Unit = {
    load.bits.regId.poke(slot.U)
    load.bits.dataType.poke(dataType)
    load.bits.wideK.poke(wideK.B)
    load.bits.addr.poke(0.U)
    load.bits.stride.poke(32.U)
    load.bits.swizzle.poke(0.U)
    load.bits.zeroPad.hiValid.poke(true.B)
    load.bits.zeroPad.wiValidMask.poke(allLaneMask.U)
    load.bits.scale.enable.poke(true.B)
    load.bits.scale.addr.poke(0x100.U)
    load.bits.scale.stride.poke(1.U)
    load.bits.scale.zeroPad.hiValid.poke(true.B)
    load.bits.scale.zeroPad.wiValidMask.poke(allLaneMask.U)
  }

  private def initIO(dut: MatExecScaleConnectHarness): Unit = {
    dut.io.ldA.valid.poke(false.B)
    dut.io.ldB.valid.poke(false.B)
    pokeLoad(dut.io.ldA, 0, NeoMatDataType.mxfp4, wideK = true)
    pokeLoad(dut.io.ldB, 0, NeoMatDataType.mxfp4, wideK = true)
    dut.io.calc.valid.poke(false.B)
    dut.io.calc.bits.poke(0.U.asTypeOf(dut.io.calc.bits))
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

  private def loadScaleSlot[T <: MatInnerTileChannelReadResp](
    load: DecoupledIO[DPALoadCmd],
    req: DecoupledIO[MatInnerTileReadReq],
    resp: Vec[T],
    lanes: Int,
    slot: Int,
    dataType: UInt,
    wideK: Boolean,
    exponent: (Int, Int) => Int,
    clock: Clock
  ): Unit = {
    pokeLoad(load, slot, dataType, wideK)
    load.valid.poke(true.B)
    var guard = 0
    while (!load.ready.peek().litToBoolean && guard < 200) {
      clock.step()
      guard += 1
    }
    assert(guard < 200, s"scale load for slot $slot did not become ready")
    clock.step()
    load.valid.poke(false.B)

    val laneChunks = (lanes + params.busChannel - 1) / params.busChannel
    var ordinal = 0
    var complete = false
    while (!complete) {
      guard = 0
      while (!req.valid.peek().litToBoolean && guard < 200) {
        clock.step()
        guard += 1
      }
      assert(guard < 200, s"scale request $ordinal for slot $slot did not appear")
      val captured = CapturedRequest(
        position = req.bits.position.peek().litValue,
        portMask = req.bits.portMask.peek().litValue,
        last = req.bits.last.peek().litToBoolean
      )
      val group = ordinal / laneChunks
      val chunk = ordinal % laneChunks
      initResp(resp)
      for (port <- 0 until params.busChannel if captured.portMask.testBit(port)) {
        val lane = chunk * params.busChannel + port
        val r = resp(port)
        r.valid.poke(true.B)
        r.regId.poke(slot.U)
        r.position.poke(captured.position.U)
        r.dataType.poke(dataType)
        r.wideK.poke(wideK.B)
        r.zeroPad.hiValid.poke(true.B)
        r.zeroPad.wiValidMask.poke(allLaneMask.U)
        r.last.poke(captured.last.B)
        r.data(0).poke((127 + exponent(lane, group)).U)
      }
      req.ready.poke(true.B)
      clock.step()
      req.ready.poke(false.B)
      initResp(resp)
      complete = captured.last
      ordinal += 1
    }
    clock.step(2)
  }

  private def issueCalc(
    dut: MatExecScaleConnectHarness,
    slot: Int,
    dataType: UInt,
    release: Boolean
  ): Unit = {
    dut.io.calc.bits.regA.poke(slot.U)
    dut.io.calc.bits.regB.poke(slot.U)
    dut.io.calc.bits.regC.poke(slot.U)
    dut.io.calc.bits.cSlotMask.poke("b0011".U)
    dut.io.calc.bits.releaseA.poke(release.B)
    dut.io.calc.bits.releaseB.poke(release.B)
    dut.io.calc.bits.dataType.poke(dataType)
    dut.io.calc.bits.bf16.poke(false.B)
    dut.io.calc.bits.clear.poke(true.B)
    dut.io.calc.bits.writeback.poke(false.B)
    dut.io.calc.valid.poke(true.B)
    var guard = 0
    while (!dut.io.calc.ready.peek().litToBoolean && guard < 100) {
      dut.clock.step()
      guard += 1
    }
    assert(guard < 100, s"calc slot $slot did not become ready")
    dut.clock.step()
    dut.io.calc.valid.poke(false.B)
  }

  behavior of "MatExec scale spatial skew"

  it should "keep back-to-back MXFP4 and MXFP8 slot scales aligned with every DPTile row and column" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatExecScaleConnectHarness(params)) { dut =>
      initIO(dut)

      def aExp(slot: Int)(lane: Int, group: Int): Int = 1 + slot * 20 + lane + group
      def bExp(slot: Int)(lane: Int, group: Int): Int = 51 + slot * 20 + lane + group

      for (slot <- 0 to 1) {
        loadScaleSlot(dut.io.ldA, dut.io.busAScaleReq, dut.io.busAScaleResp,
          lanes = params.cM, slot = slot, dataType = NeoMatDataType.mxfp4,
          wideK = true, exponent = aExp(slot), clock = dut.clock)
        loadScaleSlot(dut.io.ldB, dut.io.busBScaleReq, dut.io.busBScaleResp,
          lanes = params.cN, slot = slot, dataType = NeoMatDataType.mxfp4,
          wideK = true, exponent = bExp(slot), clock = dut.clock)
      }

      issueCalc(dut, slot = 0, dataType = NeoMatDataType.mxfp4, release = true)
      dut.dpaU4ScaleASpatial(0).expect(aExp(0)(0, 0).S)
      dut.dpaU4ScaleBSpatial(0).expect(bExp(0)(0, 0).S)

      issueCalc(dut, slot = 1, dataType = NeoMatDataType.mxfp4, release = true)
      dut.dpaU4ScaleASpatial(0).expect(aExp(1)(0, 0).S)
      dut.dpaU4ScaleASpatial(1).expect(aExp(0)(4, 0).S)
      dut.dpaU4ScaleBSpatial(0).expect(bExp(1)(0, 0).S)
      dut.dpaU4ScaleBSpatial(1).expect(bExp(0)(4, 0).S)

      dut.clock.step()
      dut.dpaU4ScaleASpatial(1).expect(aExp(1)(4, 0).S)
      dut.dpaU4ScaleASpatial(2).expect(aExp(0)(8, 0).S)
      dut.dpaU4ScaleBSpatial(1).expect(bExp(1)(4, 0).S)
      dut.clock.step()
      dut.dpaU4ScaleASpatial(2).expect(aExp(1)(8, 0).S)
      dut.dpaU4ScaleASpatial(3).expect(aExp(0)(12, 0).S)
      dut.clock.step()
      dut.dpaU4ScaleASpatial(3).expect(aExp(1)(12, 0).S)
      dut.clock.step(5)

      for (slot <- 0 to 1) {
        loadScaleSlot(dut.io.ldA, dut.io.busAScaleReq, dut.io.busAScaleResp,
          lanes = params.cM, slot = slot, dataType = NeoMatDataType.mxfp8E4M3,
          wideK = false, exponent = aExp(slot), clock = dut.clock)
        loadScaleSlot(dut.io.ldB, dut.io.busBScaleReq, dut.io.busBScaleResp,
          lanes = params.cN, slot = slot, dataType = NeoMatDataType.mxfp8E4M3,
          wideK = false, exponent = bExp(slot), clock = dut.clock)
      }

      issueCalc(dut, slot = 0, dataType = NeoMatDataType.mxfp8E4M3, release = false)
      issueCalc(dut, slot = 1, dataType = NeoMatDataType.mxfp8E4M3, release = false)
      dut.clock.step(3)
      dut.dpaU8ScaleASpatial(0).expect(aExp(0)(0, 0).S)
      dut.dpaU8ScaleBSpatial(0).expect(bExp(0)(0, 0).S)
      dut.clock.step()
      dut.dpaU8ScaleASpatial(0).expect(aExp(1)(0, 0).S)
      dut.dpaU8ScaleASpatial(1).expect(aExp(0)(4, 0).S)
      dut.dpaU8ScaleBSpatial(0).expect(bExp(1)(0, 0).S)
      dut.dpaU8ScaleBSpatial(1).expect(bExp(0)(4, 0).S)
      dut.clock.step()
      dut.dpaU8ScaleASpatial(1).expect(aExp(1)(4, 0).S)
      dut.dpaU8ScaleASpatial(2).expect(aExp(0)(8, 0).S)
      dut.dpaU8ScaleBSpatial(1).expect(bExp(1)(4, 0).S)
      dut.clock.step()
      dut.dpaU8ScaleASpatial(2).expect(aExp(1)(8, 0).S)
      dut.dpaU8ScaleASpatial(3).expect(aExp(0)(12, 0).S)
      dut.clock.step()
      dut.dpaU8ScaleASpatial(3).expect(aExp(1)(12, 0).S)
    }
  }
}
