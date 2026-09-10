/*
 * NeoMat Chisel test metadata
 * Tier: Regression
 * Covers: conv one-hot payloads through producer, memory issue, and tile-register integration.
 * Notes: Keep as a narrow integration guard; fold it when General tile-load scenarios cover the same path.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class ConvATileWithMemIssueProbe(params: MatTaskConfig, operand: MatOperandParams) extends Module {
  val producer = Module(new ConvAProducerTaskGen(params))
  val tile = Module(new MatTileRegisters(
    params, operand, enableLaneMask = true))
  val issue = Module(new MatMemLoadTaskIssue(
    matParams = params,
    operandParams = operand))

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvAProducerTaskGenCmd(params)))
    val uramAReady = Input(Bool())
    val uramDValid = Input(Bool())
    val uramDId = Input(UInt(issue.io.uramIf.params.idWidth.W))
    val uramDData = Input(Vec(operand.portCount, UInt((params.channelWidth * 8).W)))
    val tileRe = Input(Bool())
    val tileRegId = Input(UInt(params.log2CountATile.W))

    val uramAValid = Output(Bool())
    val uramAPortValid = Output(Vec(operand.portCount, Bool()))
    val uramAAddr = Output(Vec(operand.portCount, UInt(params.addrWidth.W)))
    val uramAId = Output(UInt(issue.io.uramIf.params.idWidth.W))
    val tileBytes = Output(Vec(params.cM, Vec(params.cK, UInt(8.W))))
    val tileAck = Output(Bool())
    val tileAckRegId = Output(UInt(params.log2CountATile.W))
  })

  producer.io.cmdIn <> io.cmdIn
  producer.io.ackIn := false.B
  producer.io.ackOut.ready := true.B
  producer.io.releaseIn := false.B

  tile.io.cmdIn <> producer.io.cmdOut
  issue.io.busRReq.valid := tile.io.busReq.valid
  tile.io.busReq.ready := issue.io.busRReq.ready
  issue.io.busRReq.bits.regId := tile.io.busReq.bits.regId
  issue.io.busRReq.bits.position := tile.io.busReq.bits.position
  issue.io.busRReq.bits.addr := tile.io.busReq.bits.addr
  issue.io.busRReq.bits.stride := tile.io.busReq.bits.stride
  issue.io.busRReq.bits.swizzle := tile.io.busReq.bits.swizzle
  issue.io.busRReq.bits.uramRange := tile.io.busReq.bits.uramRange
  issue.io.busRReq.bits.portMask := tile.io.busReq.bits.portMask
  issue.io.busRReq.bits.dataType := tile.io.busReq.bits.dataType
  issue.io.busRReq.bits.wideK := tile.io.busReq.bits.wideK
  issue.io.busRReq.bits.zeroPad := tile.io.busReq.bits.zeroPad
  issue.io.busRReq.bits.last := tile.io.busReq.bits.last
  tile.io.busResp <> issue.io.busRResp
  tile.io.re := io.tileRe
  tile.io.regId := io.tileRegId

  issue.io.uramIf.a.ready := io.uramAReady
  issue.io.uramIf.d.valid := io.uramDValid
  issue.io.uramIf.d.bits.id := io.uramDId
  issue.io.uramIf.d.bits.data.get := io.uramDData

  io.uramAValid := issue.io.uramIf.a.valid
  io.uramAPortValid := VecInit(issue.io.uramIf.a.bits.port.map(_.valid))
  io.uramAId := issue.io.uramIf.a.bits.id
  io.uramAAddr := VecInit(issue.io.uramIf.a.bits.port.map(_.bits.address))
  io.tileBytes := tile.io.data.asTypeOf(Vec(params.cM, Vec(params.cK, UInt(8.W))))
  io.tileAck := tile.io.ack
  io.tileAckRegId := tile.io.ackRegId
}

class ConvBTileWithMemIssueProbe(params: MatTaskConfig, operand: MatOperandParams) extends Module {
  val producer = Module(new ConvBProducerTaskGen(params))
  val tile = Module(new MatTileRegisters(
    params, operand, enableLaneMask = false))
  val issue = Module(new MatMemLoadTaskIssue(
    matParams = params,
    operandParams = operand))

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvBProducerTaskGenCmd(params)))
    val uramAReady = Input(Bool())
    val uramDValid = Input(Bool())
    val uramDId = Input(UInt(issue.io.uramIf.params.idWidth.W))
    val uramDData = Input(Vec(operand.portCount, UInt((params.channelWidth * 8).W)))
    val tileRe = Input(Bool())
    val tileRegId = Input(UInt(params.log2CountBTile.W))

    val uramAValid = Output(Bool())
    val uramAPortValid = Output(Vec(operand.portCount, Bool()))
    val uramAAddr = Output(Vec(operand.portCount, UInt(params.addrWidth.W)))
    val uramAId = Output(UInt(issue.io.uramIf.params.idWidth.W))
    val tileBytes = Output(Vec(params.cN, Vec(params.cK, UInt(8.W))))
    val tileAck = Output(Bool())
    val tileAckRegId = Output(UInt(params.log2CountBTile.W))
  })

  producer.io.cmdIn <> io.cmdIn
  producer.io.ackIn := false.B
  producer.io.ackOut.ready := true.B
  producer.io.releaseIn := false.B

  tile.io.cmdIn <> producer.io.cmdOut
  issue.io.busRReq.valid := tile.io.busReq.valid
  tile.io.busReq.ready := issue.io.busRReq.ready
  issue.io.busRReq.bits.regId := tile.io.busReq.bits.regId
  issue.io.busRReq.bits.position := tile.io.busReq.bits.position
  issue.io.busRReq.bits.addr := tile.io.busReq.bits.addr
  issue.io.busRReq.bits.stride := tile.io.busReq.bits.stride
  issue.io.busRReq.bits.swizzle := tile.io.busReq.bits.swizzle
  issue.io.busRReq.bits.uramRange := tile.io.busReq.bits.uramRange
  issue.io.busRReq.bits.portMask := tile.io.busReq.bits.portMask
  issue.io.busRReq.bits.dataType := tile.io.busReq.bits.dataType
  issue.io.busRReq.bits.wideK := tile.io.busReq.bits.wideK
  issue.io.busRReq.bits.zeroPad := tile.io.busReq.bits.zeroPad
  issue.io.busRReq.bits.last := tile.io.busReq.bits.last
  tile.io.busResp <> issue.io.busRResp
  tile.io.re := io.tileRe
  tile.io.regId := io.tileRegId

  issue.io.uramIf.a.ready := io.uramAReady
  issue.io.uramIf.d.valid := io.uramDValid
  issue.io.uramIf.d.bits.id := io.uramDId
  issue.io.uramIf.d.bits.data.get := io.uramDData

  io.uramAValid := issue.io.uramIf.a.valid
  io.uramAPortValid := VecInit(issue.io.uramIf.a.bits.port.map(_.valid))
  io.uramAId := issue.io.uramIf.a.bits.id
  io.uramAAddr := VecInit(issue.io.uramIf.a.bits.port.map(_.bits.address))
  io.tileBytes := tile.io.data.asTypeOf(Vec(params.cN, Vec(params.cK, UInt(8.W))))
  io.tileAck := tile.io.ack
  io.tileAckRegId := tile.io.ackRegId
}

class ConvTileLoadWithMemIssueSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val payloadPorts = 8
  private def aOperand(p: MatTaskConfig): MatOperandParams =
    MatOperandParams(p.cM, p.countATile, payloadPorts, p.channelWidth)
  private def bOperand(p: MatTaskConfig): MatOperandParams =
    MatOperandParams(p.cN, p.countBTile, payloadPorts, p.channelWidth)
  private val params = MatTaskParams(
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

  // Use the production 32B URAM port width. Two A rows per resident block also
  // guarantee a non-zero regId width.
  private val maskedParams = MatTaskParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 1,
    sK = 1,
    cM = 16,
    cN = 1,
    cK = 32,
    channelWidth = 32
  )
  private val maskedRowBytes = maskedParams.channelWidth

  private final case class ObservedARequest(
    activePorts: Set[Int],
    addresses: Vector[BigInt]
  )

  private def oneHotPortWord(activePort: Int, targetPort: Int, elemK: Int): BigInt = {
    val bytes = (0 until params.channelWidth).map { idx =>
      if (activePort == targetPort && idx == elemK * 2) (bf16One & 0xff).toInt
      else if (activePort == targetPort && idx == elemK * 2 + 1) ((bf16One >> 8) & 0xff).toInt
      else 0
    }
    BigInt(bytes.reverse.map(v => f"$v%02x").mkString, 16)
  }

  private def initMaskedA(dut: ConvATileWithMemIssueProbe): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.uramAReady.poke(true.B)
    dut.io.uramDValid.poke(false.B)
    dut.io.uramDId.poke(0.U)
    dut.io.uramDData.foreach(_.poke(0.U))
    dut.io.tileRe.poke(false.B)
    dut.io.tileRegId.poke(0.U)
  }

  private def issueMaskedACmd(
    dut: ConvATileWithMemIssueProbe,
    baseAddr: BigInt,
    taskHi: Int,
    taskWi: Int,
    taskWo: Int,
    padU: Int,
    padL: Int,
    strideW: Int,
    taskHk: Int = 1,
    taskHo: Int = 1,
    dilationH: Int = 1,
    swizzle: BigInt = 0
  ): Unit = {
    dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.bf16)
    dut.io.cmdIn.bits.bf16.poke(true.B)
    dut.io.cmdIn.bits.addr.poke(baseAddr.U)
    dut.io.cmdIn.bits.scaleBaseAddr.poke(0.U)
    dut.io.cmdIn.bits.scaleBlockStride.poke(0.U)
    dut.io.cmdIn.bits.hiStride.poke(0x1000.U)
    dut.io.cmdIn.bits.wiStride.poke(maskedRowBytes.U)
    dut.io.cmdIn.bits.swizzle.poke(swizzle.U)
    dut.io.cmdIn.bits.taskHi.poke(taskHi.U)
    dut.io.cmdIn.bits.taskWi.poke(taskWi.U)
    dut.io.cmdIn.bits.taskCi.poke(maskedParams.cK.U)
    dut.io.cmdIn.bits.taskHk.poke(taskHk.U)
    dut.io.cmdIn.bits.taskWk.poke(1.U)
    dut.io.cmdIn.bits.taskHo.poke(taskHo.U)
    dut.io.cmdIn.bits.taskWo.poke(taskWo.U)
    dut.io.cmdIn.bits.strideH.poke(1.U)
    dut.io.cmdIn.bits.strideW.poke(strideW.U)
    dut.io.cmdIn.bits.dilationH.poke(dilationH.U)
    dut.io.cmdIn.bits.dilationW.poke(1.U)
    dut.io.cmdIn.bits.strideDilationH.poke((dilationH * 0x1000).U)
    dut.io.cmdIn.bits.strideDilationW.poke(maskedRowBytes.U)
    dut.io.cmdIn.bits.padU.poke(padU.U)
    dut.io.cmdIn.bits.padL.poke(padL.U)

    dut.io.cmdIn.valid.poke(true.B)
    var guard = 0
    while (!dut.io.cmdIn.ready.peek().litToBoolean && guard < 100) {
      dut.clock.step()
      guard += 1
    }
    assert(guard < 100, "A producer command did not become ready")
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  private def respondToMaskedARequest(
    dut: ConvATileWithMemIssueProbe,
    baseAddr: BigInt,
    poisonInvalidPorts: Int = 0xee
  ): ObservedARequest = {
    var guard = 0
    while (!dut.io.uramAValid.peek().litToBoolean && guard < 100) {
      dut.clock.step()
      guard += 1
    }
    assert(guard < 100, "masked A request did not reach URAM")

    val active = (0 until payloadPorts).filter { port =>
      dut.io.uramAPortValid(port).peek().litToBoolean
    }.toSet
    val addresses = Vector.tabulate(payloadPorts) { port =>
      dut.io.uramAAddr(port).peek().litValue
    }
    val requestId = dut.io.uramAId.peek().litValue

    dut.io.uramDId.poke(requestId.U)
    for (port <- 0 until payloadPorts) {
      // Put BF16 1.0 at an address-derived element position. Besides separating
      // valid from packed-zero rows, this detects responses landing in the
      // wrong destination lane. Invalid ports deliberately carry poison.
      val value = if (active(port)) {
        val element = (((addresses(port) - baseAddr) / maskedRowBytes) % 8).toInt
        bf16One << (element * 16)
      } else BigInt(poisonInvalidPorts & 0xff)
      dut.io.uramDData(port).poke(value.U)
    }
    dut.io.uramDValid.poke(true.B)
    dut.clock.step()
    dut.io.uramDValid.poke(false.B)

    ObservedARequest(active, addresses)
  }

  private def waitForTileAckAndRead(dut: ConvATileWithMemIssueProbe): Unit = {
    var guard = 0
    while (!dut.io.tileAck.peek().litToBoolean && guard < 100) {
      dut.clock.step()
      guard += 1
    }
    assert(guard < 100, "masked A tile never acknowledged completion")
    dut.io.tileRe.poke(true.B)
    dut.io.tileRegId.poke(0.U)
    dut.clock.step()
    dut.io.tileRe.poke(false.B)
  }

  private def swizzleAddress(addr: BigInt, mbs: BigInt, addrWidth: Int): BigInt = {
    val widthMask = (BigInt(1) << addrWidth) - 1
    val wrapped = addr & widthMask
    val s = (mbs & 0xff).toInt
    val b = ((mbs >> 8) & 0xff).toInt
    val m = ((mbs >> 16) & 0xff).toInt
    val fieldMask = (((BigInt(1) << b) - 1) << m) & widthMask
    (wrapped ^ ((wrapped >> s) & fieldMask)) & widthMask
  }

  private def verifyMaskedALoad(
    taskWi: Int,
    taskWo: Int,
    padL: Int,
    strideW: Int,
    expectedValidLanes: Set[Int]
  ): Unit = {
    val baseAddr = BigInt(0x100)
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new ConvATileWithMemIssueProbe(maskedParams, aOperand(maskedParams))) { dut =>
      initMaskedA(dut)
      issueMaskedACmd(
        dut,
        baseAddr = baseAddr,
        taskHi = 1,
        taskWi = taskWi,
        taskWo = taskWo,
        padU = 0,
        padL = padL,
        strideW = strideW
      )

      val requests = Vector(
        respondToMaskedARequest(dut, baseAddr),
        respondToMaskedARequest(dut, baseAddr)
      )

      for (chunk <- requests.indices) {
        val chunkBase = chunk * payloadPorts
        val expectedPorts = (0 until payloadPorts).filter { port =>
          expectedValidLanes(chunkBase + port)
        }.toSet
        if (expectedPorts.nonEmpty) {
          assert(requests(chunk).activePorts == expectedPorts,
            s"chunk=$chunk active=${requests(chunk).activePorts} expected=$expectedPorts")
          for (port <- expectedPorts) {
            val lane = chunkBase + port
            val semanticWi = lane * strideW - padL
            val expectedAddr = baseAddr + semanticWi * maskedRowBytes
            assert(requests(chunk).addresses(port) == expectedAddr,
              s"chunk=$chunk port=$port lane=$lane addr=0x${requests(chunk).addresses(port).toString(16)} " +
                s"expected=0x${expectedAddr.toString(16)}")
          }
        } else {
          // The legacy completion protocol still needs one response for an
          // empty chunk. It must use a real in-footprint lane, and its response
          // is discarded when the destination lanes are deterministically
          // cleared.
          val firstValidLane = expectedValidLanes.min
          val semanticWi = firstValidLane * strideW - padL
          val expectedDummyAddr = baseAddr + semanticWi * maskedRowBytes
          assert(requests(chunk).activePorts == Set(0),
            s"chunk=$chunk must issue only dummy port0, got ${requests(chunk).activePorts}")
          assert(requests(chunk).addresses(0) == expectedDummyAddr,
            s"chunk=$chunk dummy addr=0x${requests(chunk).addresses(0).toString(16)} " +
              s"expected=0x${expectedDummyAddr.toString(16)}")
        }
      }

      waitForTileAckAndRead(dut)
      for (lane <- 0 until maskedParams.cM; k <- 0 until maskedParams.cK) {
        val semanticWi = lane * strideW - padL
        val oneElement = Math.floorMod(semanticWi, 8)
        val wordIdx = k / 4
        val wordByte = k % 4
        val expected =
          if (expectedValidLanes(lane) && wordIdx == oneElement) packedBf16OneBytes(wordByte)
          else packedBf16ZeroBytes(wordByte)
        dut.io.tileBytes(lane)(k).expect(expected.U)
      }
    }
  }

  behavior of "Conv tile load with MatMemLoadTaskIssue"

  it should "place a left-padded valid suffix without shifting payload lanes" in {
    verifyMaskedALoad(
      taskWi = 15,
      taskWo = 16,
      padL = 1,
      strideW = 1,
      expectedValidLanes = (1 until 16).toSet
    )
  }

  it should "mask a right-padded suffix while preserving the valid prefix" in {
    verifyMaskedALoad(
      taskWi = 10,
      taskWo = 16,
      padL = 0,
      strideW = 1,
      expectedValidLanes = (0 until 10).toSet
    )
  }

  it should "scatter one valid interval across the eight-port chunk boundary" in {
    verifyMaskedALoad(
      taskWi = 5,
      taskWo = 11,
      padL = 6,
      strideW = 1,
      expectedValidLanes = (6 to 10).toSet
    )
  }

  it should "reuse the first valid lane when left padding empties the first eight-port chunk" in {
    verifyMaskedALoad(
      taskWi = 7,
      taskWo = 16,
      padL = 9,
      strideW = 1,
      expectedValidLanes = (9 until 16).toSet
    )
  }

  it should "use the affine base for a strideW remainder after left padding" in {
    verifyMaskedALoad(
      taskWi = 28,
      taskWo = 16,
      padL = 3,
      strideW = 2,
      expectedValidLanes = (2 until 16).toSet
    )
  }

  it should "wrap a left-padded affine address before applying nonzero swizzle" in {
    // lane0 is -32 bytes and therefore wraps to 0xfffe0 at addrWidth=20.
    // For lane1, the wide intermediate addition carries into bit20.  Choosing
    // S=8/M=12 makes that carry corrupt bit12 if swizzle runs before truncation.
    val baseAddr = BigInt(0)
    val swizzleMbs = (BigInt(12) << 16) | (BigInt(1) << 8) | BigInt(8)
    val addrMask = (BigInt(1) << maskedParams.addrWidth) - 1
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new ConvATileWithMemIssueProbe(maskedParams, aOperand(maskedParams))) { dut =>
      initMaskedA(dut)
      issueMaskedACmd(
        dut,
        baseAddr = baseAddr,
        taskHi = 1,
        taskWi = 15,
        taskWo = 16,
        padU = 0,
        padL = 1,
        strideW = 1,
        swizzle = swizzleMbs
      )

      val requests = Vector(
        respondToMaskedARequest(dut, baseAddr),
        respondToMaskedARequest(dut, baseAddr)
      )
      val expectedPorts = Vector((1 until payloadPorts).toSet, (0 until payloadPorts).toSet)
      assert(requests.map(_.activePorts) == expectedPorts)

      for (chunk <- requests.indices; port <- requests(chunk).activePorts) {
        val lane = chunk * payloadPorts + port
        val semanticAddr = baseAddr + (lane - 1) * maskedRowBytes
        val expected = swizzleAddress(semanticAddr, swizzleMbs, maskedParams.addrWidth)
        assert(requests(chunk).addresses(port) == expected,
          s"chunk=$chunk port=$port lane=$lane addr=0x${requests(chunk).addresses(port).toString(16)} " +
            s"expected=0x${expected.toString(16)} raw=0x${(semanticAddr & addrMask).toString(16)}")
      }
      assert(requests.head.addresses(1) == 0,
        "lane1 must not inherit the temporary bit20 carry through swizzle")
      waitForTileAckAndRead(dut)
    }
  }

  it should "reuse a valid first-chunk lane when right padding empties the second chunk" in {
    verifyMaskedALoad(
      taskWi = 8,
      taskWo = 16,
      padL = 0,
      strideW = 1,
      expectedValidLanes = (0 until payloadPorts).toSet
    )
  }

  it should "read every unpadded lane at strideW two rather than adjacent Wi" in {
    verifyMaskedALoad(
      taskWi = 31,
      taskWo = 16,
      padL = 0,
      strideW = 2,
      expectedValidLanes = (0 until 16).toSet
    )
  }

  it should "clear a vertically all-padded tile even when dummy memory returns poison" in {
    val baseAddr = BigInt(0x100)
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new ConvATileWithMemIssueProbe(maskedParams, aOperand(maskedParams))) { dut =>
      initMaskedA(dut)
      issueMaskedACmd(
        dut,
        baseAddr = baseAddr,
        taskHi = 1,
        taskWi = 16,
        taskWo = 16,
        padU = 1,
        padL = 0,
        strideW = 1
      )

      var requests = Vector.empty[ObservedARequest]
      var guard = 0
      while (!dut.io.tileAck.peek().litToBoolean && guard < 100) {
        if (dut.io.uramAValid.peek().litToBoolean) {
          requests :+= respondToMaskedARequest(dut, baseAddr, poisonInvalidPorts = 0xa5)
        } else {
          dut.clock.step()
        }
        guard += 1
      }
      assert(guard < 100, "vertically padded dummy load did not complete")
      assert(requests.nonEmpty, "the current protocol requires at least one safe dummy request")

      waitForTileAckAndRead(dut)
      for (lane <- 0 until maskedParams.cM; k <- 0 until maskedParams.cK) {
        dut.io.tileBytes(lane)(k).expect(packedBf16ZeroBytes(k % 4).U)
      }
    }
  }

  it should "keep a bottom-padding dummy request in bounds and discard its poison response" in {
    val bottomParams = MatTaskParams(
      addrWidth = 20,
      MNKWidth = 16,
      sM = 16,
      sN = 1,
      sK = 1,
      cM = 16,
      cN = 1,
      cK = 32,
      channelWidth = 32
    )
    val baseAddr = BigInt(0x1000)
    val hiStride = BigInt(0x1000)
    val inputEnd = baseAddr + 3 * hiStride
    val targetRegId = 8
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new ConvATileWithMemIssueProbe(bottomParams, aOperand(bottomParams))) { dut =>
      initMaskedA(dut)
      issueMaskedACmd(
        dut,
        baseAddr = baseAddr,
        taskHi = 3,
        taskWi = 16,
        taskWo = 16,
        padU = 1,
        padL = 0,
        strideW = 1,
        taskHk = 3,
        taskHo = 3
      )

      // One Ci/W leaf gives two 8-row requests per (r,h). The final pair is
      // r=2,h=2, whose hiOffset is 3 and therefore exactly beyond Hi=3.
      val requests = Vector.fill(18)(
        respondToMaskedARequest(dut, baseAddr, poisonInvalidPorts = 0xd5))
      val bottomRequests = requests.takeRight(2)
      bottomRequests.foreach { req =>
        assert(req.activePorts == Set(0),
          s"bottom-padding request must use only the safe dummy port: ${req.activePorts}")
        val activeAddr = req.addresses(0)
        assert(activeAddr >= baseAddr && activeAddr < inputEnd,
          s"bottom-padding dummy address 0x${activeAddr.toString(16)} escaped " +
            s"[0x${baseAddr.toString(16)},0x${inputEnd.toString(16)})")
        assert(activeAddr == baseAddr,
          s"bottom-padding dummy must use base+ciByteOffset, got 0x${activeAddr.toString(16)}")
      }

      var guard = 0
      while (!(dut.io.tileAck.peek().litToBoolean &&
          dut.io.tileAckRegId.peek().litValue == targetRegId) && guard < 100) {
        dut.clock.step()
        guard += 1
      }
      assert(guard < 100, "bottom-padding target tile did not acknowledge")
      dut.io.tileRe.poke(true.B)
      dut.io.tileRegId.poke(targetRegId.U)
      dut.clock.step()
      dut.io.tileRe.poke(false.B)

      for (lane <- 0 until bottomParams.cM; k <- 0 until bottomParams.cK) {
        dut.io.tileBytes(lane)(k).expect(packedBf16ZeroBytes(k % 4).U)
      }
    }
  }

  it should "keep both MXFP4 wide halves distinct across two masked row chunks" in {
    val wideParams = MatTaskParams(
      addrWidth = 20,
      MNKWidth = 16,
      sM = 2,
      sN = 1,
      sK = 1,
      cM = 16,
      cN = 1,
      cK = 32,
      channelWidth = 32
    )
    val baseAddr = BigInt(0x1000)
    val rowStride = 64
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new ConvATileWithMemIssueProbe(wideParams, aOperand(wideParams))) { dut =>
      initMaskedA(dut)
      dut.io.cmdIn.bits.dataType.poke(NeoMatDataType.mxfp4)
      dut.io.cmdIn.bits.bf16.poke(false.B)
      dut.io.cmdIn.bits.addr.poke(baseAddr.U)
      dut.io.cmdIn.bits.scaleBaseAddr.poke(0.U)
      dut.io.cmdIn.bits.scaleBlockStride.poke(0.U)
      dut.io.cmdIn.bits.hiStride.poke(0x1000.U)
      dut.io.cmdIn.bits.wiStride.poke(rowStride.U)
      dut.io.cmdIn.bits.swizzle.poke(0.U)
      dut.io.cmdIn.bits.taskHi.poke(1.U)
      dut.io.cmdIn.bits.taskWi.poke(5.U)
      dut.io.cmdIn.bits.taskCi.poke(128.U)
      dut.io.cmdIn.bits.taskHk.poke(1.U)
      dut.io.cmdIn.bits.taskWk.poke(1.U)
      dut.io.cmdIn.bits.taskHo.poke(1.U)
      dut.io.cmdIn.bits.taskWo.poke(11.U)
      dut.io.cmdIn.bits.strideH.poke(1.U)
      dut.io.cmdIn.bits.strideW.poke(1.U)
      dut.io.cmdIn.bits.dilationH.poke(1.U)
      dut.io.cmdIn.bits.dilationW.poke(1.U)
      dut.io.cmdIn.bits.strideDilationH.poke(0x1000.U)
      dut.io.cmdIn.bits.strideDilationW.poke(rowStride.U)
      dut.io.cmdIn.bits.padU.poke(0.U)
      dut.io.cmdIn.bits.padL.poke(6.U)
      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) { dut.clock.step() }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      val requests = Vector.fill(4)(respondToMaskedARequest(dut, baseAddr))
      val expectedActive = Vector(Set(6, 7), Set(6, 7), Set(0, 1, 2), Set(0, 1, 2))
      assert(requests.map(_.activePorts) == expectedActive)

      for (pos <- requests.indices) {
        val chunk = pos / 2
        val halfOffset = if ((pos & 1) == 0) 0 else wideParams.channelWidth
        for (port <- requests(pos).activePorts) {
          val lane = chunk * payloadPorts + port
          val inputWi = lane - 6
          val expectedAddr = baseAddr + inputWi * rowStride + halfOffset
          assert(requests(pos).addresses(port) == expectedAddr,
            s"wide pos=$pos port=$port lane=$lane addr=0x${requests(pos).addresses(port).toString(16)} " +
              s"expected=0x${expectedAddr.toString(16)}")
        }
      }
    }
  }

  it should "keep the A onehot on the expected local slot through the real load-issue path" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new ConvATileWithMemIssueProbe(params, aOperand(params))) { dut =>
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.uramAReady.poke(true.B)
      dut.io.uramDValid.poke(false.B)
      dut.io.uramDId.poke(0.U)
      dut.io.uramDData.foreach(_.poke(0.U))
      dut.io.tileRe.poke(false.B)
      dut.io.tileRegId.poke(0.U)

      dut.io.cmdIn.bits.dataType.poke(2.U)
      dut.io.cmdIn.bits.bf16.poke(true.B)
      dut.io.cmdIn.bits.addr.poke(0.U)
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
      dut.io.cmdIn.bits.strideDilationH.poke(1024.U)
      dut.io.cmdIn.bits.strideDilationW.poke(32.U)
      dut.io.cmdIn.bits.padU.poke(0.U)
      dut.io.cmdIn.bits.padL.poke(0.U)

      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) { dut.clock.step() }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      while (!dut.io.uramAValid.peek().litToBoolean) { dut.clock.step() }
      dut.io.uramAAddr(0).expect(0.U)
      dut.io.uramAAddr(3).expect(96.U)
      val capturedId = dut.io.uramAId.peek().litValue

      dut.io.uramDId.poke(capturedId.U)
      dut.io.uramDData.zipWithIndex.foreach { case (sink, port) =>
        sink.poke(oneHotPortWord(port, targetPort = 3, elemK = 5).U)
      }
      dut.io.uramDValid.poke(true.B)
      dut.clock.step()
      dut.io.uramDValid.poke(false.B)

      dut.io.tileRe.poke(true.B)
      dut.io.tileRegId.poke(0.U)
      dut.clock.step()

      for (w <- 0 until params.cM; k <- 0 until params.cK) {
        val wordIdx = k / 4
        val wordByte = k % 4
        val expected =
          if (w == 3 && wordIdx == 5)
            packedBf16OneBytes(wordByte)
          else
            packedBf16ZeroBytes(wordByte)
        val observed = dut.io.tileBytes(w)(k).peek().litValue
        assert(observed == expected,
          s"A packed byte w=$w k=$k observed=0x${observed.toString(16)} expected=0x${Integer.toHexString(expected)}")
      }
    }
  }

  it should "keep the B onehot on the expected local slot through the real load-issue path" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new ConvBTileWithMemIssueProbe(params, bOperand(params))) { dut =>
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.uramAReady.poke(true.B)
      dut.io.uramDValid.poke(false.B)
      dut.io.uramDId.poke(0.U)
      dut.io.uramDData.foreach(_.poke(0.U))
      dut.io.tileRe.poke(false.B)
      dut.io.tileRegId.poke(0.U)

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

      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) { dut.clock.step() }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      while (!dut.io.uramAValid.peek().litToBoolean) { dut.clock.step() }
      dut.io.uramAAddr(0).expect("h1000".U)
      dut.io.uramAAddr(7).expect("h11c0".U)
      val capturedId = dut.io.uramAId.peek().litValue

      dut.io.uramDId.poke(capturedId.U)
      dut.io.uramDData.zipWithIndex.foreach { case (sink, port) =>
        sink.poke(oneHotPortWord(port, targetPort = 7, elemK = 5).U)
      }
      dut.io.uramDValid.poke(true.B)
      dut.clock.step()
      dut.io.uramDValid.poke(false.B)

      dut.io.tileRe.poke(true.B)
      dut.io.tileRegId.poke(0.U)
      dut.clock.step()

      for (co <- 0 until params.cN; k <- 0 until params.cK) {
        val wordIdx = k / 4
        val wordByte = k % 4
        val expected =
          if (co == 7 && wordIdx == 5)
            packedBf16OneBytes(wordByte)
          else
            packedBf16ZeroBytes(wordByte)
        val observed = dut.io.tileBytes(co)(k).peek().litValue
        assert(observed == expected,
          s"B packed byte co=$co k=$k observed=0x${observed.toString(16)} expected=0x${Integer.toHexString(expected)}")
      }
    }
  }
}
