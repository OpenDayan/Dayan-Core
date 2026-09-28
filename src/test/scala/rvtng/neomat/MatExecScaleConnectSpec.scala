/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: datatype modes, slot-scale selection, atomic payload/scale admission,
 * ordered completion, owner remapping, and Stage-4 scale alignment into DPArray.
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
  private val aPayloadGeometry = params.a
  private val bPayloadGeometry = params.b
  private val aScalePositionWidth = params.aScale.positionWidth
  private val bScalePositionWidth = params.bScale.positionWidth

  val io = IO(new Bundle {
    val ldA = Flipped(Decoupled(new DPALoadCmd(params, params.log2CountATile)))
    val ldAAck = Output(Bool())
    val ldARelease = Output(Bool())
    val ldB = Flipped(Decoupled(new DPALoadCmd(params, params.log2CountBTile)))
    val ldBAck = Output(Bool())
    val ldBRelease = Output(Bool())
    val calc = Flipped(Decoupled(new DPACalcCmd(params)))
    val result = Valid(new MatResultRowBlock(params))
    val busAReq = Decoupled(new MatTileReadReq(
      params, params.a))
    val busBReq = Decoupled(new MatTileReadReq(
      params, params.b))
    val busAScaleReq = Decoupled(new MatScaleReadReq(
      params, params.aScale))
    val busBScaleReq = Decoupled(new MatScaleReadReq(
      params, params.bScale))
    val busAResp = Flipped(Decoupled(
      new MatTileReadResp(params, params.a)))
    val busBResp = Flipped(Decoupled(
      new MatTileReadResp(params, params.b)))
    val busAScaleResp = Flipped(Decoupled(
      new MatScaleReadResp(params.aScale)))
    val busBScaleResp = Flipped(Decoupled(
      new MatScaleReadResp(params.bScale)))
  })

  inner.io <> io

  val dpaValid = IO(Output(Bool()))
  val dpaModeTF32 = IO(Output(Bool()))
  val dpaModeFP14 = IO(Output(Bool()))
  val dpaMode4Bit = IO(Output(Bool()))
  val dpaModeAIsFP4 = IO(Output(Bool()))
  val dpaModeBIsFP4 = IO(Output(Bool()))
  val dpaModeAIsS4 = IO(Output(Bool()))
  val dpaModeBIsS4 = IO(Output(Bool()))
  val aLoadUsesScale = IO(Output(Bool()))
  val bLoadUsesScale = IO(Output(Bool()))
  val dpaU4ScaleA = IO(Output(Vec(MatProtocol.ScaleGroupsPerWord, SInt(9.W))))
  val dpaU4ScaleB = IO(Output(Vec(MatProtocol.ScaleGroupsPerWord, SInt(9.W))))
  val dpaU8ScaleA0 = IO(Output(SInt(9.W)))
  val dpaU8ScaleB0 = IO(Output(SInt(9.W)))
  val dpaU8ScaleA = IO(Output(Vec(params.cM, SInt(9.W))))
  val dpaU8ScaleB = IO(Output(Vec(params.cN, SInt(9.W))))
  val dpaU4ScaleASpatial = IO(Output(Vec(params.cM / 4, SInt(9.W))))
  val dpaU4ScaleBSpatial = IO(Output(Vec(params.cN / 4, SInt(9.W))))
  val dpaU8ScaleASpatial = IO(Output(Vec(params.cM / 4, SInt(9.W))))
  val dpaU8ScaleBSpatial = IO(Output(Vec(params.cN / 4, SInt(9.W))))

  dpaValid := BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_valid)
  dpaModeTF32 := BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_mode_tf32)
  dpaModeFP14 := BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_mode_fp14)
  dpaMode4Bit := BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_mode_4bit)
  dpaModeAIsFP4 := BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_mode_a_is_fp4)
  dpaModeBIsFP4 := BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_mode_b_is_fp4)
  dpaModeAIsS4 := BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_mode_a_is_s4)
  dpaModeBIsS4 := BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_mode_b_is_s4)
  aLoadUsesScale := BoringUtils.tapAndRead(inner.aLoadUsesScale)
  bLoadUsesScale := BoringUtils.tapAndRead(inner.bLoadUsesScale)
  for (group <- 0 until MatProtocol.ScaleGroupsPerWord) {
    // Pair 0/2/4/6 are the first pair consuming each K32 scale group.
    dpaU4ScaleA(group) := BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_scale_a(0)(group * 2))
    dpaU4ScaleB(group) := BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_scale_b(0)(group * 2))
  }
  dpaU8ScaleA0 := BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_u8_scale_a(0))
  dpaU8ScaleB0 := BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_u8_scale_b(0))
  for (lane <- 0 until params.cM) {
    dpaU8ScaleA(lane) := BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_u8_scale_a(lane))
  }
  for (lane <- 0 until params.cN) {
    dpaU8ScaleB(lane) := BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_u8_scale_b(lane))
  }
  for (group <- 0 until params.cM / 4) {
    dpaU4ScaleASpatial(group) :=
      BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_scale_a(group * 4)(0))
    dpaU8ScaleASpatial(group) :=
      BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_u8_scale_a(group * 4))
  }
  for (group <- 0 until params.cN / 4) {
    dpaU4ScaleBSpatial(group) :=
      BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_scale_b(group * 4)(0))
    dpaU8ScaleBSpatial(group) :=
      BoringUtils.tapAndRead(inner.matDpa.dpa.io.in_u8_scale_b(group * 4))
  }
}

class MatExecScaleConnectSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    tcsr = MatTcsrParams(mnkWidth = 8),
    sM = 2,
    sN = 2,
    sK = 2,
    cM = 4,
    cN = 8)
  private lazy val compiled = compileCached(
    cacheKey = "neomat-mat-exec-scale-connect",
    module = new MatExecScaleConnectHarness(params)
  )

  private case class ScaleRequest(
    ownerId: BigInt,
    position: BigInt
  )

  private def pairedType(aBase: Int, bBase: Int,
                         aMX: Boolean = false, bMX: Boolean = false): UInt = {
    val value = BigInt(0x8000) |
      (BigInt((if (bMX) 0x20 else 0) | bBase) << 6) |
      BigInt((if (aMX) 0x20 else 0) | aBase)
    value.U(NeoMatDataType.width.W)
  }

  private def pokeLoad(
    load: DecoupledIO[DPALoadCmd],
    regId: Int,
    dataType: UInt,
    wideK: Boolean
  ): Unit = {
    load.bits.regId.poke(regId.U)
    load.bits.dataType.poke(dataType)
    load.bits.wideK.poke(wideK.B)
    load.bits.addr.poke(0.U)
    load.bits.stride.poke(1.U)
    load.bits.swizzle.poke(0.U)
    load.bits.zeroPad.hiValid.poke(true.B)
    load.bits.zeroPad.wiValidMask.poke(((BigInt(1) << params.cM) - 1).U)
    load.bits.scale.ownerAddr.poke((0x80 + regId * 0x40).U)
    load.bits.scale.ownerId.poke(regId.U)
    load.bits.scale.groupSel.poke(0.U)
    load.bits.scale.ownerLast.poke(true.B)
  }

  private def initResp(resp: DecoupledIO[MatTileReadResp]): Unit = {
    resp.valid.poke(false.B)
    resp.bits.poke(0.U.asTypeOf(resp.bits))
  }

  private def initScaleResp(resp: DecoupledIO[MatScaleReadResp]): Unit = {
    resp.valid.poke(false.B)
    resp.bits.poke(0.U.asTypeOf(resp.bits))
  }

  private def initIO(dut: MatExecScaleConnectHarness): Unit = {
    dut.io.ldA.valid.poke(false.B)
    dut.io.ldB.valid.poke(false.B)
    pokeLoad(dut.io.ldA, 0, NeoMatDataType.bf16, wideK = false)
    pokeLoad(dut.io.ldB, 0, NeoMatDataType.bf16, wideK = false)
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
    initResp(dut.io.busAResp)
    initResp(dut.io.busBResp)
    initScaleResp(dut.io.busAScaleResp)
    initScaleResp(dut.io.busBScaleResp)
    dut.clock.step(4)
  }

  private def issueLoad(
    load: DecoupledIO[DPALoadCmd],
    clock: Clock,
    regId: Int,
    dataType: UInt,
    wideK: Boolean
  ): Unit = {
    pokeLoad(load, regId, dataType, wideK)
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

  private def issueLoadWithLogicalOwner(
    load: DecoupledIO[DPALoadCmd],
    clock: Clock,
    regId: Int,
    logicalOwnerId: Int,
    dataType: UInt,
    wideK: Boolean
  ): Unit = {
    pokeLoad(load, regId, dataType, wideK)
    load.bits.scale.ownerId.poke(logicalOwnerId.U)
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
    req: DecoupledIO[MatScaleReadReq],
    clock: Clock,
    expectedCount: Int
  ): Seq[ScaleRequest] = {
    req.ready.poke(false.B)
    val requests = ArrayBuffer.empty[ScaleRequest]
    var guard = 0
    while (requests.size < expectedCount && guard < 200) {
      while (!req.valid.peek().litToBoolean && guard < 200) {
        clock.step()
        guard += 1
      }
      assert(guard < 200, "timed out waiting for a scale request")
      val captured = ScaleRequest(
        ownerId = req.bits.info.ownerId.peek().litValue,
        position = req.bits.info.position.peek().litValue
      )
      requests += captured
      req.ready.poke(true.B)
      clock.step()
      req.ready.poke(false.B)
      guard += 1
    }
    assert(requests.size == expectedCount)
    requests.toSeq
  }

  private def driveScaleResponse(
    resp: DecoupledIO[MatScaleReadResp],
    req: ScaleRequest,
    bytes: Seq[Int],
    clock: Clock
  ): Unit = {
    assert(bytes.length == MatProtocol.ScaleWordBytes)
    initScaleResp(resp)
    resp.valid.poke(true.B)
    resp.bits.info.ownerId.poke(req.ownerId.U)
    resp.bits.info.position.poke(req.position.U)
    bytes.zipWithIndex.foreach { case (byte, index) =>
      resp.bits.data(index).poke(byte.U)
    }
    clock.step()
    initScaleResp(resp)
  }

  private def driveAckScaleResponse(
    resp: DecoupledIO[MatScaleReadResp],
    req: ScaleRequest,
    laneBytes: Seq[Int],
    clock: Clock
  ): Unit = {
    assert(laneBytes.length <= MatProtocol.ScaleLanesPerWord)
    initScaleResp(resp)
    resp.valid.poke(true.B)
    resp.bits.info.ownerId.poke(req.ownerId.U)
    resp.bits.info.position.poke(req.position.U)
    for (byte <- 0 until MatProtocol.ScaleWordBytes) {
      resp.bits.data(byte).poke(0x7f.U)
    }
    laneBytes.zipWithIndex.foreach { case (value, lane) =>
      resp.bits.data(lane * MatProtocol.ScaleGroupsPerWord).poke(value.U)
    }
    clock.step()
    initScaleResp(resp)
  }

  private def drivePayloadCompletion(
    resp: DecoupledIO[MatTileReadResp],
    regId: Int,
    dataType: UInt,
    wideK: Boolean,
    clock: Clock
  ): Unit = {
    initResp(resp)
    resp.valid.poke(true.B)
    resp.bits.info.portMask.poke(((BigInt(1) << resp.bits.info.portMask.getWidth) - 1).U)
    resp.bits.info.regId.poke(regId.U)
    if (resp.bits.info.position.getWidth > 0) {
      resp.bits.info.position.poke(0.U)
    }
    resp.bits.info.dataType.poke(dataType)
    resp.bits.info.wideK.poke(wideK.B)
    resp.bits.info.zeroPad.hiValid.poke(true.B)
    resp.bits.info.zeroPad.wiValidMask.poke(((BigInt(1) << params.cM) - 1).U)
    resp.bits.info.last.poke(true.B)
    clock.step()
    initResp(resp)
  }

  private def expectNoAckFor(ack: Bool, clock: Clock, cycles: Int): Unit = {
    for (_ <- 0 until cycles) {
      ack.expect(false.B)
      clock.step()
    }
    ack.expect(false.B)
  }

  private def waitForAck(ack: Bool, clock: Clock): Unit = {
    var guard = 0
    while (!ack.peek().litToBoolean && guard < 50) {
      clock.step()
      guard += 1
    }
    assert(guard < 50, "timed out waiting for joined load ack")
    ack.expect(true.B)
  }

  private def assertRequestSequence(
    requests: Seq[ScaleRequest],
    regId: Int,
    expectedGroups: Int
  ): Unit = {
    assert(requests.length == expectedGroups)
    assert(requests.forall(_.ownerId == regId))
    assert(requests.map(_.position).distinct.length == expectedGroups)
  }

  private def loadScaleSlot(
    load: DecoupledIO[DPALoadCmd],
    req: DecoupledIO[MatScaleReadReq],
    resp: DecoupledIO[MatScaleReadResp],
    clock: Clock,
    dataType: UInt,
    wideK: Boolean,
    regId: Int,
    lanes: Int,
    groupBytes: Seq[Seq[Int]]
  ): Seq[ScaleRequest] = {
    issueLoad(load, clock, regId, dataType, wideK)
    val wordCount = (lanes + MatProtocol.ScaleLanesPerWord - 1) /
      MatProtocol.ScaleLanesPerWord
    val requests = collectScaleRequests(req, clock, wordCount)
    assertRequestSequence(requests, regId, wordCount)
    val words = (0 until wordCount).map { word =>
      val packed = Array.fill(MatProtocol.ScaleWordBytes)(0x7f)
      for {
        laneInWord <- 0 until MatProtocol.ScaleLanesPerWord
        lane = word * MatProtocol.ScaleLanesPerWord + laneInWord
        if lane < lanes
        group <- groupBytes.indices
      } {
        packed(laneInWord * MatProtocol.ScaleGroupsPerWord + group) =
          groupBytes(group)(lane)
      }
      packed.toSeq
    }
    requests.zip(words).foreach { case (captured, bytes) =>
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
    // TileRegister returns the full slot at D1; the DPA-native payload/control
    // boundary adds one mandatory FF, so DPA admission is D2.
    dut.dpaValid.expect(false.B)
    dut.clock.step()
    dut.dpaValid.expect(true.B)
    dut.dpaModeTF32.expect(tf32.B)
    dut.dpaModeFP14.expect(fp14.B)
    dut.dpaMode4Bit.expect((fp4 || int4).B)
    dut.dpaModeAIsFP4.expect(fp4.B)
    dut.dpaModeBIsFP4.expect(fp4.B)
    dut.dpaModeAIsS4.expect(int4.B)
    dut.dpaModeBIsS4.expect(int4.B)
  }

  behavior of "MatExec scale connection"

  it should "cover scale admission, datatype routing, slot selection, and owner lifecycle" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    val scenarios = ArrayBuffer.empty[(String, MatExecScaleConnectHarness => Unit)]
    def scenario(name: String)(body: MatExecScaleConnectHarness => Unit): Unit =
      scenarios += name -> { dut =>
        initIO(dut)
        withClue(s"$name: ")(body(dut))
      }

      scenario("MXFP8 scale storage selected by payload regId") { dut =>
      loadScaleSlot(
        dut.io.ldA, dut.io.busAScaleReq, dut.io.busAScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp8E4M3,
        wideK = false,
        regId = 0,
        lanes = params.cM,
        groupBytes = Seq(Seq(0x90, 0x91, 0x92, 0x93))
      )
      val selectedA = loadScaleSlot(
        dut.io.ldA, dut.io.busAScaleReq, dut.io.busAScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp8E4M3,
        wideK = false,
        regId = 1,
        lanes = params.cM,
        groupBytes = Seq(Seq(0x7f, 0x81, 0x82, 0x83))
      )
      loadScaleSlot(
        dut.io.ldB, dut.io.busBScaleReq, dut.io.busBScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp8E4M3,
        wideK = false,
        regId = 0,
        lanes = params.cN,
        groupBytes = Seq(Seq(0x91, 0x92, 0x93, 0x94, 0x95, 0x96, 0x97, 0x98))
      )
      val selectedB = loadScaleSlot(
        dut.io.ldB, dut.io.busBScaleReq, dut.io.busBScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp8E4M3,
        wideK = false,
        regId = 1,
        lanes = params.cN,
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
      Seq(0, 2, 3, 4).zip(dut.dpaU8ScaleA).foreach {
        case (expected, actual) => actual.expect(expected.S)
      }
      Seq(-1, 1, 2, 3).zip(dut.dpaU8ScaleB.take(4)).foreach {
        case (expected, actual) => actual.expect(expected.S)
      }
      dut.clock.step()
      Seq(4, 5, 6, 7).zip(dut.dpaU8ScaleB.drop(4)).foreach {
        case (expected, actual) => actual.expect(expected.S)
      }
      }

      scenario("all MXFP4 groups mapped to DP pairs 0 2 4 and 6") { dut =>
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
        lanes = params.cM,
        groupBytes = decoyGroupsA
      )
      val selectedA = loadScaleSlot(
        dut.io.ldA, dut.io.busAScaleReq, dut.io.busAScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp4,
        wideK = true,
        regId = 1,
        lanes = params.cM,
        groupBytes = selectedGroupsA
      )
      loadScaleSlot(
        dut.io.ldB, dut.io.busBScaleReq, dut.io.busBScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp4,
        wideK = true,
        regId = 0,
        lanes = params.cN,
        groupBytes = decoyGroupsB
      )
      val selectedB = loadScaleSlot(
        dut.io.ldB, dut.io.busBScaleReq, dut.io.busBScaleResp, dut.clock,
        dataType = NeoMatDataType.mxfp4,
        wideK = true,
        regId = 1,
        lanes = params.cN,
        groupBytes = selectedGroupsB
      )
      assert(selectedA.length == 1 && selectedB.length == 1)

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

      scenario("DPArray modes for unscaled and mixed datatypes") { dut =>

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

      issueCalc(dut, pairedType(0x0a, 0x04), bf16 = false,
        regA = 0, regB = 0)
      expectModes(dut, tf32 = false, fp14 = true, fp4 = false, int4 = false)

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

      issueCalc(dut, pairedType(0x12, 0x11), bf16 = false,
        regA = 0, regB = 0)
      expectModes(dut, tf32 = true, fp14 = false, fp4 = false, int4 = false)

      issueCalc(dut, pairedType(0x18, 0x1a), bf16 = false,
        regA = 0, regB = 0)
      dut.dpaValid.expect(false.B)
      dut.clock.step()
      dut.dpaValid.expect(true.B)
      dut.dpaMode4Bit.expect(true.B)
      dut.dpaModeAIsFP4.expect(true.B)
      dut.dpaModeBIsFP4.expect(false.B)
      dut.dpaModeAIsS4.expect(false.B)
      dut.dpaModeBIsS4.expect(false.B)
      }

      scenario("independent A and B MX scale controls") { dut =>
      val aOnlyMX = pairedType(0x04, 0x09, aMX = true, bMX = false)
      pokeLoad(dut.io.ldA, 0, aOnlyMX, wideK = false)
      pokeLoad(dut.io.ldB, 0, aOnlyMX, wideK = false)
      dut.aLoadUsesScale.expect(true.B)
      dut.bLoadUsesScale.expect(false.B)

      val bOnlyMX = pairedType(0x08, 0x05, aMX = false, bMX = true)
      pokeLoad(dut.io.ldA, 0, bOnlyMX, wideK = false)
      pokeLoad(dut.io.ldB, 0, bOnlyMX, wideK = false)
      dut.aLoadUsesScale.expect(false.B)
      dut.bLoadUsesScale.expect(true.B)
      }

      scenario("unscaled A load acks on payload completion") { dut =>
        issueLoad(dut.io.ldA, dut.clock, 0, NeoMatDataType.bf16,
          wideK = false)
        drivePayloadCompletion(dut.io.busAResp, 0, NeoMatDataType.bf16,
          wideK = false, clock = dut.clock)
        waitForAck(dut.io.ldAAck, dut.clock)
        dut.clock.step()
        dut.io.ldAAck.expect(false.B)
        dut.io.busAScaleReq.valid.expect(false.B)
      }

      scenario("A payload waits for its tagged scale completion") { dut =>
        issueLoad(dut.io.ldA, dut.clock, 1, NeoMatDataType.mxfp8E4M3,
          wideK = false)
        val scaleReq = collectScaleRequests(
          dut.io.busAScaleReq, dut.clock, expectedCount = 1).head
        assert(scaleReq.ownerId == 1)

        drivePayloadCompletion(dut.io.busAResp, 1, NeoMatDataType.mxfp8E4M3,
          wideK = false, clock = dut.clock)
        expectNoAckFor(dut.io.ldAAck, dut.clock, cycles = 4)
        driveAckScaleResponse(dut.io.busAScaleResp, scaleReq,
          laneBytes = Seq(0x7f, 0x80, 0x81, 0x82), clock = dut.clock)
        waitForAck(dut.io.ldAAck, dut.clock)
      }

      scenario("B scale waits for its payload completion") { dut =>
        issueLoad(dut.io.ldB, dut.clock, 1, NeoMatDataType.mxfp8E4M3,
          wideK = false)
        val scaleReq = collectScaleRequests(
          dut.io.busBScaleReq, dut.clock, expectedCount = 1).head
        assert(scaleReq.ownerId == 1)

        driveAckScaleResponse(dut.io.busBScaleResp, scaleReq,
          laneBytes = Seq(0x7f, 0x80, 0x81, 0x82, 0x83, 0x84, 0x85, 0x86),
          clock = dut.clock)
        expectNoAckFor(dut.io.ldBAck, dut.clock, cycles = 4)
        drivePayloadCompletion(dut.io.busBResp, 1, NeoMatDataType.mxfp8E4M3,
          wideK = false, clock = dut.clock)
        waitForAck(dut.io.ldBAck, dut.clock)
      }

      scenario("completed scaled loads retire in allocation order") { dut =>
        issueLoad(dut.io.ldA, dut.clock, 0, NeoMatDataType.mxfp8E4M3,
          wideK = false)
        val firstReq = collectScaleRequests(
          dut.io.busAScaleReq, dut.clock, expectedCount = 1).head
        issueLoad(dut.io.ldA, dut.clock, 1, NeoMatDataType.mxfp8E4M3,
          wideK = false)
        val secondReq = collectScaleRequests(
          dut.io.busAScaleReq, dut.clock, expectedCount = 1).head
        assert(firstReq.ownerId == 0)
        assert(secondReq.ownerId == 1)
        driveAckScaleResponse(dut.io.busAScaleResp, firstReq,
          laneBytes = Seq(0x7f, 0x80, 0x81, 0x82), clock = dut.clock)
        driveAckScaleResponse(dut.io.busAScaleResp, secondReq,
          laneBytes = Seq(0x81, 0x82, 0x83, 0x84), clock = dut.clock)

        drivePayloadCompletion(dut.io.busAResp, 1, NeoMatDataType.mxfp8E4M3,
          wideK = false, clock = dut.clock)
        expectNoAckFor(dut.io.ldAAck, dut.clock, cycles = 2)
        drivePayloadCompletion(dut.io.busAResp, 0, NeoMatDataType.mxfp8E4M3,
          wideK = false, clock = dut.clock)
        waitForAck(dut.io.ldAAck, dut.clock)
        dut.clock.step()
        dut.io.ldAAck.expect(true.B)
      }

      scenario("scaled load backpressures behind the live issue descriptor") { dut =>
        issueLoad(dut.io.ldA, dut.clock, 0, NeoMatDataType.mxfp8E4M3,
          wideK = false)
        pokeLoad(dut.io.ldA, 1, NeoMatDataType.mxfp8E4M3, wideK = false)
        dut.io.ldA.valid.poke(true.B)
        dut.io.busAScaleReq.ready.poke(false.B)
        dut.io.ldA.ready.expect(false.B)
        dut.clock.step(2)
        dut.io.ldA.ready.expect(false.B)

        dut.io.busAScaleReq.ready.poke(true.B)
        dut.io.busAScaleReq.valid.expect(true.B)
        dut.io.ldA.ready.expect(true.B)
        dut.clock.step()
        dut.io.ldA.valid.poke(false.B)
      }

      Seq(
        "MXFP8" -> (NeoMatDataType.mxfp8E4M3, false),
        "MXFP4" -> (NeoMatDataType.mxfp4, true)
      ).foreach { case (name, (dataType, wideK)) =>
        scenario(s"$name repeated logical A owner remapping") { dut =>
          issueLoadWithLogicalOwner(
            dut.io.ldA, dut.clock, regId = 0, logicalOwnerId = 0,
            dataType = dataType, wideK = wideK)
          val firstReq = collectScaleRequests(
            dut.io.busAScaleReq, dut.clock, expectedCount = 1).head
          issueLoadWithLogicalOwner(
            dut.io.ldA, dut.clock, regId = 1, logicalOwnerId = 0,
            dataType = dataType, wideK = wideK)
          val secondReq = collectScaleRequests(
            dut.io.busAScaleReq, dut.clock, expectedCount = 1).head
          assert(firstReq.ownerId == 0)
          assert(secondReq.ownerId == 1)
        }
      }

      scenario("repeated logical B owner remapping") { dut =>
        issueLoadWithLogicalOwner(
          dut.io.ldB, dut.clock, regId = 0, logicalOwnerId = 0,
          dataType = NeoMatDataType.mxfp8E4M3, wideK = false)
        val firstReq = collectScaleRequests(
          dut.io.busBScaleReq, dut.clock, expectedCount = 1).head
        issueLoadWithLogicalOwner(
          dut.io.ldB, dut.clock, regId = 1, logicalOwnerId = 0,
          dataType = NeoMatDataType.mxfp8E4M3, wideK = false)
        val secondReq = collectScaleRequests(
          dut.io.busBScaleReq, dut.clock, expectedCount = 1).head
        assert(firstReq.ownerId == 0)
        assert(secondReq.ownerId == 1)
      }

      scenario("reset releases live scale owners for deterministic reuse") { dut =>
        issueLoadWithLogicalOwner(
          dut.io.ldA, dut.clock, regId = 0, logicalOwnerId = 0,
          dataType = NeoMatDataType.mxfp8E4M3, wideK = false)
        val firstReq = collectScaleRequests(
          dut.io.busAScaleReq, dut.clock, expectedCount = 1).head
        assert(firstReq.ownerId == 0)

        dut.reset.poke(true.B)
        dut.clock.step(2)
        dut.reset.poke(false.B)
        initIO(dut)

        issueLoadWithLogicalOwner(
          dut.io.ldA, dut.clock, regId = 1, logicalOwnerId = 0,
          dataType = NeoMatDataType.mxfp8E4M3, wideK = false)
        val reusedReq = collectScaleRequests(
          dut.io.busAScaleReq, dut.clock, expectedCount = 1).head
        assert(reusedReq.ownerId == 0)
      }
    compiled.runParallel(scenarios.toSeq: _*)
  }
}

abstract class MatShapeScaleSpatialSkewSpec(cM: Int, cN: Int)
    extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    tcsr = MatTcsrParams(mnkWidth = 8),
    sM = 2,
    sN = 2,
    sK = 4,
    cM = cM,
    cN = cN)
  private lazy val compiled = compileCached(
    cacheKey = s"neomat-mat-exec-scale-spatial-skew-${cM}x${cN}",
    module = new MatExecScaleConnectHarness(params)
  )
  private val allLaneMask = (BigInt(1) << params.cM) - 1

  private case class CapturedRequest(
    position: BigInt
  )

  private def initResp(resp: DecoupledIO[MatTileReadResp]): Unit = {
    resp.valid.poke(false.B)
    resp.bits.poke(0.U.asTypeOf(resp.bits))
  }

  private def initScaleResp(resp: DecoupledIO[MatScaleReadResp]): Unit = {
    resp.valid.poke(false.B)
    resp.bits.poke(0.U.asTypeOf(resp.bits))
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
    load.bits.scale.ownerAddr.poke((0x100 + slot * 0x40).U)
    load.bits.scale.ownerId.poke(slot.U)
    load.bits.scale.groupSel.poke(0.U)
    load.bits.scale.ownerLast.poke(true.B)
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
    initResp(dut.io.busAResp)
    initResp(dut.io.busBResp)
    initScaleResp(dut.io.busAScaleResp)
    initScaleResp(dut.io.busBScaleResp)
    dut.clock.step(4)
  }

  private def loadScaleSlot(
    load: DecoupledIO[DPALoadCmd],
    req: DecoupledIO[MatScaleReadReq],
    resp: DecoupledIO[MatScaleReadResp],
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

    val wordCount = (lanes + MatProtocol.ScaleLanesPerWord - 1) /
      MatProtocol.ScaleLanesPerWord
    var ordinal = 0
    while (ordinal < wordCount) {
      guard = 0
      while (!req.valid.peek().litToBoolean && guard < 200) {
        clock.step()
        guard += 1
      }
      assert(guard < 200, s"scale request $ordinal for slot $slot did not appear")
      val captured = CapturedRequest(
        position = req.bits.info.position.peek().litValue
      )
      initScaleResp(resp)
      resp.valid.poke(true.B)
      resp.bits.info.ownerId.poke(slot.U)
      resp.bits.info.position.poke(captured.position.U)
      for (laneInWord <- 0 until MatProtocol.ScaleLanesPerWord) {
        val lane = ordinal * MatProtocol.ScaleLanesPerWord + laneInWord
        for (group <- 0 until MatProtocol.ScaleGroupsPerWord) {
          val byte = if (lane < lanes) 127 + exponent(lane, group) else 0x7f
          resp.bits.data(laneInWord * MatProtocol.ScaleGroupsPerWord + group)
            .poke(byte.U)
        }
      }
      req.ready.poke(true.B)
      clock.step()
      req.ready.poke(false.B)
      initScaleResp(resp)
      ordinal += 1
    }
    assert(ordinal == wordCount,
      s"slot $slot returned $ordinal scale words, expected $wordCount")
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
    compiled.run("scale-spatial-skew") { dut =>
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
      issueCalc(dut, slot = 1, dataType = NeoMatDataType.mxfp4, release = true)
      def checkSpatial(a: Vec[SInt], b: Vec[SInt]): Unit = {
        for (cycle <- 0 to math.max(a.size, b.size)) {
          a.indices.foreach { group =>
            val slot = cycle - group
            if (slot >= 0 && slot <= 1) a(group).expect(aExp(slot)(group * 4, 0).S)
          }
          b.indices.foreach { group =>
            val slot = cycle - group
            if (slot >= 0 && slot <= 1) b(group).expect(bExp(slot)(group * 4, 0).S)
          }
          dut.clock.step()
        }
      }
      checkSpatial(dut.dpaU4ScaleASpatial, dut.dpaU4ScaleBSpatial)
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
      dut.clock.step(4)
      checkSpatial(dut.dpaU8ScaleASpatial, dut.dpaU8ScaleBSpatial)
    }
  }
}

class MatExecScaleSpatialSkewSpec extends MatShapeScaleSpatialSkewSpec(16, 8)
class Mat4x8ScaleSpatialSkewSpec extends MatShapeScaleSpatialSkewSpec(4, 8)
