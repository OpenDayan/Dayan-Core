/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: conv/GEMM A payload sequencing, slot-scale window metadata, padding masks, and 4-bit wide-K grouping.
 * Notes: Fold one-off padding/scale races into table-driven A-producer scenarios when they stabilize.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

class ConvAProducerTaskGenSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 1,
    sK = 2,
    cM = 2,
    cN = 1,
    cK = 2
  )

  private def moduloAddr(value: BigInt, width: Int = params.addrWidth): BigInt =
    value & ((BigInt(1) << width) - 1)

  private def pokeCmd(
    dut: ConvAProducerTaskGen,
    addr: BigInt,
    hiStride: BigInt,
    wiStride: BigInt,
    taskWi: BigInt,
    padL: BigInt,
    scaleEnable: Boolean = false,
    scaleBaseAddr: BigInt = 0,
    scaleWiStride: BigInt = 0,
    scaleHiStride: BigInt = 0,
    dataType: BigInt = 0,
    taskCi: BigInt = 8,
    strideW: BigInt = 1,
    taskHi: BigInt = 8,
    taskWo: BigInt = 8,
    padU: BigInt = 0,
    strideH: BigInt = 1,
    taskHk: BigInt = 1,
    taskHo: BigInt = 1,
    dilationH: BigInt = 1,
    taskWk: BigInt = 1,
    dilationW: BigInt = 1,
    swizzle: BigInt = 0
  ): Unit = {
    dut.io.cmdIn.bits.dataType.poke(dataType.U)
    dut.io.cmdIn.bits.bf16.poke(false.B)
    dut.io.cmdIn.bits.addr.poke(addr.U)
    dut.io.cmdIn.bits.scaleEnable.poke((if (scaleEnable) 1 else 0).B)
    dut.io.cmdIn.bits.scaleBaseAddr.poke(scaleBaseAddr.U)
    dut.io.cmdIn.bits.scaleWiStride.poke(scaleWiStride.U)
    dut.io.cmdIn.bits.scaleHiStride.poke(scaleHiStride.U)
    dut.io.cmdIn.bits.hiStride.poke(hiStride.U)
    dut.io.cmdIn.bits.wiStride.poke(wiStride.U)
    dut.io.cmdIn.bits.swizzle.poke(swizzle.U)
    dut.io.cmdIn.bits.taskHi.poke(taskHi.U)
    dut.io.cmdIn.bits.taskWi.poke(taskWi.U)
    dut.io.cmdIn.bits.taskCi.poke(taskCi.U)
    dut.io.cmdIn.bits.taskHk.poke(taskHk.U)
    dut.io.cmdIn.bits.taskWk.poke(taskWk.U)
    dut.io.cmdIn.bits.taskHo.poke(taskHo.U)
    dut.io.cmdIn.bits.taskWo.poke(taskWo.U)
    dut.io.cmdIn.bits.strideH.poke(strideH.U)
    dut.io.cmdIn.bits.strideW.poke(strideW.U)
    dut.io.cmdIn.bits.dilationH.poke(dilationH.U)
    dut.io.cmdIn.bits.dilationW.poke(dilationW.U)
    dut.io.cmdIn.bits.padU.poke(padU.U)
    dut.io.cmdIn.bits.padL.poke(padL.U)
  }

  private def issueCmd(dut: ConvAProducerTaskGen): Unit = {
    dut.io.ackIn.poke(false.B)
    dut.io.releaseIn.poke(false.B)
    dut.io.ackOut.ready.poke(true.B)
    // Keep the output closed while a recurrence implementation performs its
    // task-static setup.  Re-open it only after the first leaf is visible, so
    // directed checks never consume leaf zero while waiting for setup.
    dut.io.cmdOut.ready.poke(false.B)
    dut.io.cmdIn.valid.poke(true.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
    var guard = 0
    while (!dut.io.cmdOut.valid.peek().litToBoolean && guard < 20) {
      dut.clock.step()
      guard += 1
    }
    assert(guard < 20, "A producer did not expose its first leaf after setup")
    dut.io.cmdOut.ready.poke(true.B)
  }

  private def expectCmd(
    dut: ConvAProducerTaskGen,
    expectedAddr: BigInt,
    expectedStride: BigInt,
    expectedRegId: BigInt,
    expectedHiValid: Boolean,
    expectedMask: BigInt
  ): Unit = {
    dut.io.cmdOut.valid.expect(true.B)
    dut.io.cmdOut.bits.addr.expect(expectedAddr.U)
    dut.io.cmdOut.bits.stride.expect(expectedStride.U)
    dut.io.cmdOut.bits.regId.expect(expectedRegId.U)
    dut.io.cmdOut.bits.zeroPad.hiValid.expect((if (expectedHiValid) 1 else 0).B)
    dut.io.cmdOut.bits.zeroPad.wiValidMask.expect(expectedMask.U)
  }

  private def expectScale(
    dut: ConvAProducerTaskGen,
    expectedEnable: Boolean,
    expectedAddr: BigInt,
    expectedStride: BigInt,
    expectedHiValid: Boolean,
    expectedMask: BigInt
  ): Unit = {
    dut.io.cmdOut.bits.scale.enable.expect((if (expectedEnable) 1 else 0).B)
    dut.io.cmdOut.bits.scale.addr.expect(expectedAddr.U)
    dut.io.cmdOut.bits.scale.stride.expect(expectedStride.U)
    dut.io.cmdOut.bits.scale.zeroPad.hiValid.expect((if (expectedHiValid) 1 else 0).B)
    dut.io.cmdOut.bits.scale.zeroPad.wiValidMask.expect(expectedMask.U)
  }

  private case class CmdConfig(
    addr: BigInt,
    scaleBaseAddr: BigInt,
    hiStride: BigInt,
    wiStride: BigInt,
    scaleHiStride: BigInt,
    scaleWiStride: BigInt,
    taskHi: Int,
    taskWi: Int,
    taskCi: Int,
    taskHk: Int,
    taskWk: Int,
    taskHo: Int,
    taskWo: Int,
    strideH: Int,
    strideW: Int,
    dilationH: Int,
    dilationW: Int,
    padU: Int,
    padL: Int,
    dataType: BigInt = NeoMatDataType.fp8E4M3.litValue,
    scaleEnable: Boolean = true,
    swizzle: BigInt = 0
  )

  private case class ExpectedLeaf(
    state: String,
    addr: BigInt,
    stride: BigInt,
    regId: BigInt,
    dataType: BigInt,
    wideK: Boolean,
    hiValid: Boolean,
    wiValidMask: BigInt,
    scaleEnable: Boolean,
    scaleAddr: BigInt,
    scaleStride: BigInt,
    swizzle: BigInt
  )

  private def isWideK(dataType: BigInt): Boolean = Set(
    NeoMatDataType.fp4.litValue,
    NeoMatDataType.mxfp4.litValue,
    NeoMatDataType.sint4.litValue
  ).contains(dataType)

  private def modulo(value: BigInt, width: Int): BigInt =
    value & ((BigInt(1) << width) - 1)

  /**
    * Architectural reference model for the complete seven-level A-producer
    * traversal.  Deliberately recompute every leaf from its logical loop
    * coordinates: a future incremental implementation must be observationally
    * equivalent without this test mirroring its internal recurrence state.
    */
  private def expectedLeaves(
    p: MatParams,
    c: CmdConfig,
    firstRegId: BigInt = 0
  ): Seq[ExpectedLeaf] = {
    val wideK = isWideK(c.dataType)
    val ciStep = p.cK * (if (wideK) 4 else 1)
    val ciBlock = p.sK * ciStep
    val wBlock = p.sM * p.cM
    val regIdMask = (BigInt(1) << p.log2CountATile) - 1
    var outputIndex = 0

    val leaves = for {
      r <- 0 until c.taskHk
      s <- 0 until c.taskWk
      h <- 0 until c.taskHo
      ciTile <- 0 until c.taskCi by ciBlock
      wTile <- 0 until c.taskWo by wBlock
      subCiTile <- 0 until math.min(ciBlock, c.taskCi - ciTile) by ciStep
      subWTile <- 0 until math.min(wBlock, c.taskWo - wTile) by p.cM
    } yield {
      val ciIndex = ciTile + subCiTile
      val ciByteOffset = if (wideK) ciIndex / 2 else ciIndex
      val hiBase = h * c.strideH + r * c.dilationH
      val hiGePad = hiBase >= c.padU
      val hi = if (hiGePad) hiBase - c.padU else 0
      val hiValid = hiGePad && hi < c.taskHi

      val laneWiBases = (0 until p.cM).map { lane =>
        (wTile + subWTile + lane) * c.strideW + s * c.dilationW
      }
      val laneValid = laneWiBases.map { wiBase =>
        val wiGePad = wiBase >= c.padL
        val wi = if (wiGePad) wiBase - c.padL else 0
        hiValid && wiGePad && wi < c.taskWi
      }
      val wiValidMask = laneValid.zipWithIndex.foldLeft(BigInt(0)) {
        case (mask, (true, lane)) => mask | (BigInt(1) << lane)
        case (mask, _) => mask
      }

      val lane0WiBase = laneWiBases.head
      val lane0Wi = if (lane0WiBase >= c.padL) lane0WiBase - c.padL else 0
      val lane0ClampedAddr = c.addr + hi * c.hiStride + lane0Wi * c.wiStride + ciByteOffset
      val lane0Underflow = math.max(0, c.padL - lane0WiBase)
      val lane0AffineAddr = lane0ClampedAddr - lane0Underflow * c.wiStride
      val safePayloadAddr = c.addr + ciByteOffset
      val payloadAddr = modulo(
        if (wiValidMask != 0) lane0AffineAddr else safePayloadAddr,
        p.addrWidth)

      val scaleCiGroup = ciIndex >> p.log2CK
      val scaleAddr = modulo(
        c.scaleBaseAddr +
          (hiBase - c.padU) * c.scaleHiStride +
          (lane0WiBase - c.padL) * c.scaleWiStride +
          scaleCiGroup,
        p.addrWidth)

      val expected = ExpectedLeaf(
        state = s"r=$r,s=$s,h=$h,ciTile=$ciTile,wTile=$wTile,subCi=$subCiTile,subW=$subWTile",
        addr = payloadAddr,
        stride = modulo(c.wiStride * c.strideW, p.addrWidth),
        regId = (firstRegId + outputIndex) & regIdMask,
        dataType = c.dataType,
        wideK = wideK,
        hiValid = hiValid,
        wiValidMask = wiValidMask,
        scaleEnable = c.scaleEnable,
        scaleAddr = scaleAddr,
        scaleStride = modulo(c.scaleWiStride * c.strideW, p.addrWidth),
        swizzle = c.swizzle
      )
      outputIndex += 1
      expected
    }
    leaves
  }

  private def pokeConfig(dut: ConvAProducerTaskGen, c: CmdConfig): Unit =
    pokeCmd(
      dut,
      addr = c.addr,
      hiStride = c.hiStride,
      wiStride = c.wiStride,
      taskWi = c.taskWi,
      padL = c.padL,
      scaleEnable = c.scaleEnable,
      scaleBaseAddr = c.scaleBaseAddr,
      scaleWiStride = c.scaleWiStride,
      scaleHiStride = c.scaleHiStride,
      dataType = c.dataType,
      taskCi = c.taskCi,
      strideW = c.strideW,
      taskHi = c.taskHi,
      taskWo = c.taskWo,
      padU = c.padU,
      strideH = c.strideH,
      taskHk = c.taskHk,
      taskHo = c.taskHo,
      dilationH = c.dilationH,
      taskWk = c.taskWk,
      dilationW = c.dilationW,
      swizzle = c.swizzle
    )

  private def checkLeaf(dut: ConvAProducerTaskGen, e: ExpectedLeaf): Unit = {
    withClue(e.state + ": ") {
      dut.io.cmdOut.bits.addr.expect(e.addr.U)
      dut.io.cmdOut.bits.stride.expect(e.stride.U)
      dut.io.cmdOut.bits.regId.expect(e.regId.U)
      dut.io.cmdOut.bits.dataType.expect(e.dataType.U)
      dut.io.cmdOut.bits.wideK.expect((if (e.wideK) 1 else 0).B)
      dut.io.cmdOut.bits.swizzle.expect(e.swizzle.U)
      dut.io.cmdOut.bits.zeroPad.hiValid.expect((if (e.hiValid) 1 else 0).B)
      dut.io.cmdOut.bits.zeroPad.wiValidMask.expect(e.wiValidMask.U)
      dut.io.cmdOut.bits.scale.enable.expect((if (e.scaleEnable) 1 else 0).B)
      dut.io.cmdOut.bits.scale.addr.expect(e.scaleAddr.U)
      dut.io.cmdOut.bits.scale.stride.expect(e.scaleStride.U)
      dut.io.cmdOut.bits.scale.zeroPad.hiValid.expect((if (e.hiValid) 1 else 0).B)
      dut.io.cmdOut.bits.scale.zeroPad.wiValidMask.expect(e.wiValidMask.U)
    }
  }

  private case class RunResult(stalledValidCycles: Int, emittedLeaves: Int)

  /** Drive one command through arbitrary output stalls and report its observed
    * stalls and allocation count. */
  private def runWithBackpressure(
    dut: ConvAProducerTaskGen,
    p: MatParams,
    c: CmdConfig,
    random: Random,
    firstRegId: BigInt = 0
  ): RunResult = {
    pokeConfig(dut, c)
    issueCmd(dut)
    val expected = expectedLeaves(p, c, firstRegId)
    var leaf = 0
    var cycles = 0
    var releasePreviousFire = false
    var stalledValidCycles = 0

    while (leaf < expected.size && cycles < expected.size * 12 + 100) {
      val ready = random.nextInt(4) != 0
      dut.io.cmdOut.ready.poke(ready.B)
      dut.io.releaseIn.poke(releasePreviousFire.B)
      dut.io.ackIn.poke(false.B)
      dut.io.ackOut.ready.poke(true.B)

      val valid = dut.io.cmdOut.valid.peek().litToBoolean
      if (valid) checkLeaf(dut, expected(leaf))
      val fire = valid && ready
      if (valid && !ready) stalledValidCycles += 1
      dut.clock.step()
      if (fire) leaf += 1
      releasePreviousFire = fire
      cycles += 1
    }

    withClue(s"emitted $leaf/${expected.size} leaves after $cycles cycles: ") {
      assert(leaf == expected.size)
    }

    // Return the slot consumed by the final fire before starting another
    // command in the same simulation.
    dut.io.cmdOut.ready.poke(false.B)
    dut.io.releaseIn.poke(releasePreviousFire.B)
    dut.clock.step()
    dut.io.releaseIn.poke(false.B)
    dut.io.cmdOut.valid.expect(false.B)
    RunResult(stalledValidCycles, expected.size)
  }

  behavior of "ConvAProducerTaskGen"

  it should "emit the expected first load for a simple in-range configuration" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(dut, addr = 16, hiStride = 100, wiStride = 10, taskWi = 8, padL = 0)
      issueCmd(dut)
      expectCmd(dut, expectedAddr = 16, expectedStride = 10, expectedRegId = 0, expectedHiValid = true, expectedMask = 0x3)
    }
  }

  it should "mask off left-padded lanes on the first tile" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(dut, addr = 16, hiStride = 100, wiStride = 10, taskWi = 8, padL = 1)
      issueCmd(dut)
      // cmd.addr is the affine address of physical lane zero, even though that
      // lane is masked. The enabled lane1 still lands at address 16.
      expectCmd(dut, expectedAddr = 6, expectedStride = 10, expectedRegId = 0, expectedHiValid = true, expectedMask = 0x2)
    }
  }

  it should "emit a modulo-affine lane-zero base and include strideW" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 8,
        padL = 1,
        strideW = 2
      )
      issueCmd(dut)

      // lane0 maps to W=-1 and is invalid, so its affine address is base-10.
      // lane1 maps to W=1: (base-10) + 1*(2*wiStride) = base+10.
      expectCmd(dut, expectedAddr = 6, expectedStride = 20,
        expectedRegId = 0, expectedHiValid = true, expectedMask = 0x2)
    }
  }

  it should "include strideW in an unpadded payload stride" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 8,
        padL = 0,
        strideW = 2
      )
      issueCmd(dut)

      expectCmd(dut, expectedAddr = 16, expectedStride = 20,
        expectedRegId = 0, expectedHiValid = true, expectedMask = 0x3)
    }
  }

  it should "preserve the valid prefix for right padding" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 1,
        padL = 0
      )
      issueCmd(dut)

      expectCmd(dut, expectedAddr = 16, expectedStride = 10,
        expectedRegId = 0, expectedHiValid = true, expectedMask = 0x1)
    }
  }

  it should "mark a vertically padded payload as entirely invalid" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 8,
        padL = 0,
        taskHi = 1,
        padU = 1
      )
      issueCmd(dut)

      // The exact address is a safe dummy address; no returned byte may become
      // architecturally visible because hiValid is false.
      expectCmd(dut, expectedAddr = 16, expectedStride = 10,
        expectedRegId = 0, expectedHiValid = false, expectedMask = 0x0)
    }
  }

  it should "keep a bottom-padding dummy payload address inside the input footprint" in {
    val deepProducerParams = MatParams(
      addrWidth = 20,
      MNKWidth = 16,
      sM = 4,
      sN = 1,
      sK = 4,
      cM = 2,
      cN = 1,
      cK = 2
    )
    simulate(new ConvAProducerTaskGen(deepProducerParams)) { dut =>
      pokeCmd(
        dut,
        addr = 0x1000,
        hiStride = 0x100,
        wiStride = 0x20,
        taskWi = 8,
        padL = 0,
        taskCi = 2,
        taskHi = 3,
        taskWo = 2,
        padU = 1,
        taskHk = 3,
        taskHo = 3
      )
      issueCmd(dut)

      // With one Ci/W leaf per (r,h), the ninth leaf is r=2,h=2:
      // hiOffset = h - padU + r = 3, hence hiOffset >= Hi. Unlike top
      // padding, its unclamped address would be exactly one row past input.
      dut.clock.step(8)
      expectCmd(dut, expectedAddr = 0x1000, expectedStride = 0x20,
        expectedRegId = 8, expectedHiValid = false, expectedMask = 0x0)
    }
  }

  it should "describe one contiguous valid interval across two eight-port chunks" in {
    val wideMParams = MatParams(
      addrWidth = 20,
      MNKWidth = 16,
      sM = 2,
      sN = 1,
      sK = 2,
      cM = 16,
      cN = 1,
      cK = 2
    )
    simulate(new ConvAProducerTaskGen(wideMParams)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 5,
        padL = 6,
        taskWo = 11
      )
      issueCmd(dut)

      // lanes 6..10 map to input W0..W4. The command retains physical lane0's
      // affine W=-6 address modulo addrWidth; masked ports cannot issue it.
      expectCmd(dut, expectedAddr = moduloAddr(16 - 6 * 10, wideMParams.addrWidth), expectedStride = 10,
        expectedRegId = 0, expectedHiValid = true, expectedMask = 0x07c0)
    }
  }

  it should "advance address and regId across subW and subCi iterations" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(dut, addr = 16, hiStride = 100, wiStride = 10, taskWi = 8, padL = 0)
      issueCmd(dut)

      expectCmd(dut, expectedAddr = 16, expectedStride = 10, expectedRegId = 0, expectedHiValid = true, expectedMask = 0x3)
      dut.clock.step()
      expectCmd(dut, expectedAddr = 36, expectedStride = 10, expectedRegId = 1, expectedHiValid = true, expectedMask = 0x3)
      dut.clock.step()
      expectCmd(dut, expectedAddr = 18, expectedStride = 10, expectedRegId = 2, expectedHiValid = true, expectedMask = 0x3)
      dut.clock.step()
      expectCmd(dut, expectedAddr = 38, expectedStride = 10, expectedRegId = 3, expectedHiValid = true, expectedMask = 0x3)
    }
  }

  Seq(
    NeoMatDataType.fp4.litValue -> "FP4",
    NeoMatDataType.mxfp4.litValue -> "MXFP4",
    NeoMatDataType.sint4.litValue -> "SINT4"
  ).foreach {
    case (dataType, name) =>
      it should s"advance $name subCi by four base K groups and mark wideK" in {
        simulate(new ConvAProducerTaskGen(params)) { dut =>
          pokeCmd(dut, addr = 16, hiStride = 100, wiStride = 10, taskWi = 4, padL = 0, dataType = dataType, taskCi = 16)
          issueCmd(dut)

          expectCmd(dut, expectedAddr = 16, expectedStride = 10, expectedRegId = 0, expectedHiValid = true, expectedMask = 0x3)
          dut.io.cmdOut.bits.wideK.expect(true.B)
          dut.clock.step()
          expectCmd(dut, expectedAddr = 36, expectedStride = 10, expectedRegId = 1, expectedHiValid = true, expectedMask = 0x3)
          dut.io.cmdOut.bits.wideK.expect(true.B)
          dut.clock.step()
          expectCmd(dut, expectedAddr = 20, expectedStride = 10, expectedRegId = 2, expectedHiValid = true, expectedMask = 0x3)
          dut.io.cmdOut.bits.wideK.expect(true.B)
        }
      }
    }

  it should "disable A scale metadata when scaleEnable is false" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 8,
        padL = 0,
        scaleEnable = false,
        scaleBaseAddr = 1000,
        scaleWiStride = 7,
        scaleHiStride = 70
      )
      issueCmd(dut)

      expectCmd(dut, expectedAddr = 16, expectedStride = 10, expectedRegId = 0, expectedHiValid = true, expectedMask = 0x3)
      dut.io.cmdOut.bits.scale.enable.expect(false.B)
    }
  }

  it should "emit A scale address stride and mask for the first in-range tile" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 8,
        padL = 0,
        scaleEnable = true,
        scaleBaseAddr = 1000,
        scaleWiStride = 7,
        scaleHiStride = 70
      )
      issueCmd(dut)

      expectScale(dut, expectedEnable = true, expectedAddr = 1000, expectedStride = 7, expectedHiValid = true, expectedMask = 0x3)
    }
  }

  it should "advance A scale address across subW and subCi iterations" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 8,
        padL = 0,
        scaleEnable = true,
        scaleBaseAddr = 1000,
        scaleWiStride = 7,
        scaleHiStride = 70
      )
      issueCmd(dut)

      expectScale(dut, expectedEnable = true, expectedAddr = 1000, expectedStride = 7, expectedHiValid = true, expectedMask = 0x3)
      dut.clock.step()
      expectScale(dut, expectedEnable = true, expectedAddr = 1014, expectedStride = 7, expectedHiValid = true, expectedMask = 0x3)
      dut.clock.step()
      expectScale(dut, expectedEnable = true, expectedAddr = 1001, expectedStride = 7, expectedHiValid = true, expectedMask = 0x3)
    }
  }

  it should "point MXFP4 A scale metadata at the first K32 group of K128" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 8,
        padL = 0,
        scaleEnable = true,
        scaleBaseAddr = 1000,
        scaleWiStride = 7,
        scaleHiStride = 70,
        dataType = NeoMatDataType.mxfp4.litValue,
        taskCi = 16
      )
      issueCmd(dut)

      expectScale(dut, expectedEnable = true, expectedAddr = 1000, expectedStride = 7, expectedHiValid = true, expectedMask = 0x3)
      dut.clock.step()
      expectScale(dut, expectedEnable = true, expectedAddr = 1014, expectedStride = 7, expectedHiValid = true, expectedMask = 0x3)
      dut.clock.step()
      expectScale(dut, expectedEnable = true, expectedAddr = 1004, expectedStride = 7, expectedHiValid = true, expectedMask = 0x3)
    }
  }

  it should "pass A padding mask into scale metadata" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 8,
        padL = 1,
        scaleEnable = true,
        scaleBaseAddr = 1000,
        scaleWiStride = 7,
        scaleHiStride = 70
      )
      issueCmd(dut)

      // scale.addr names physical lane zero, whose affine coordinate is W=-1.
      // The ScaleRegister uses the mask to start the compact read at lane1.
      expectScale(dut, expectedEnable = true, expectedAddr = 993, expectedStride = 7, expectedHiValid = true, expectedMask = 0x2)
    }
  }

  it should "base A scale metadata on physical lane zero and include strideW" in {
    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeCmd(
        dut,
        addr = 16,
        hiStride = 100,
        wiStride = 10,
        taskWi = 8,
        padL = 1,
        scaleEnable = true,
        scaleBaseAddr = 1000,
        scaleWiStride = 7,
        scaleHiStride = 70,
        strideW = 2
      )
      issueCmd(dut)

      // lane0 addresses W=-1 even though it is invalid; lane1 addresses W=1.
      // The affine origin remains lane0 and the mask suppresses its request.
      expectScale(dut, expectedEnable = true, expectedAddr = 993,
        expectedStride = 14, expectedHiValid = true, expectedMask = 0x2)
    }
  }

  it should "admit the next task on the final leaf without carrying old affine state" in {
    val oldTask = CmdConfig(
      addr = 0x12000,
      scaleBaseAddr = 0x22000,
      hiStride = 0x100,
      wiStride = 0x20,
      scaleHiStride = 0x40,
      scaleWiStride = 0x4,
      taskHi = 16,
      taskWi = 16,
      taskCi = 1,
      taskHk = 3,
      taskWk = 3,
      taskHo = 3,
      taskWo = 1,
      strideH = 2,
      strideW = 2,
      dilationH = 3,
      dilationW = 3,
      padU = 0,
      padL = 0,
      dataType = NeoMatDataType.mxfp8E4M3.litValue
    )
    val nextTask = CmdConfig(
      addr = 0x65000,
      scaleBaseAddr = 0x35000,
      hiStride = 0x180,
      wiStride = 0x30,
      scaleHiStride = 0x50,
      scaleWiStride = 0x7,
      taskHi = 4,
      taskWi = 4,
      taskCi = 1,
      taskHk = 1,
      taskWk = 1,
      taskHo = 1,
      taskWo = 1,
      strideH = 1,
      strideW = 1,
      dilationH = 1,
      dilationW = 1,
      padU = 0,
      padL = 0,
      dataType = NeoMatDataType.mxfp8E4M3.litValue
    )
    val oldLeaves = expectedLeaves(params, oldTask)
    assert(oldLeaves.size == 27)
    val nextFirst = expectedLeaves(
      params,
      nextTask,
      firstRegId = oldLeaves.size).head

    simulate(new ConvAProducerTaskGen(params)) { dut =>
      pokeConfig(dut, oldTask)
      issueCmd(dut)

      var releasePrevious = false
      oldLeaves.dropRight(1).foreach { leaf =>
        dut.io.cmdOut.ready.poke(true.B)
        dut.io.releaseIn.poke(releasePrevious.B)
        dut.io.cmdOut.valid.expect(true.B)
        checkLeaf(dut, leaf)
        dut.clock.step()
        releasePrevious = true
      }

      // Present the next command while the final old leaf is firing.  `ready`
      // must be finish-lookahead, and the old leaf must remain observable until
      // this edge even though cmdIn.bits already carries the new task.
      pokeConfig(dut, nextTask)
      dut.io.cmdIn.valid.poke(true.B)
      dut.io.releaseIn.poke(releasePrevious.B)
      dut.io.cmdOut.ready.poke(true.B)
      dut.io.cmdOut.valid.expect(true.B)
      checkLeaf(dut, oldLeaves.last)
      dut.io.cmdIn.ready.expect(true.B)
      dut.clock.step()

      // The admitted task spends exactly its setup cycle with no leaf visible.
      // Return the final old slot on that cycle, then check that its first leaf
      // starts from the new origins and the allocation pointer after 27 fires.
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.releaseIn.poke(true.B)
      dut.io.cmdOut.valid.expect(false.B)
      dut.io.cmdIn.ready.expect(false.B)
      dut.clock.step()
      dut.io.releaseIn.poke(false.B)
      dut.io.cmdOut.valid.expect(true.B)
      checkLeaf(dut, nextFirst)
    }
  }

  it should "match the explicit GEMM-as-degenerate-Conv A and scale address sequence" in {
    val gemmParams = MatParams(
      addrWidth = 20,
      MNKWidth = 16,
      sM = 2,
      sN = 2,
      sK = 16,
      cM = 16,
      cN = 8,
      cK = 32
    )
    // MatTop's GEMM normalization: one input/output height, 1x1 reduction,
    // unit spatial stride/dilation, no padding, and Wi=Wo=M.
    val gemm = CmdConfig(
      addr = 0x1000,
      scaleBaseAddr = 0x4000,
      hiStride = 0,
      wiStride = 0x40,
      scaleHiStride = 0,
      scaleWiStride = 2,
      taskHi = 1,
      taskWi = 20,
      taskCi = 64,
      taskHk = 1,
      taskWk = 1,
      taskHo = 1,
      taskWo = 20,
      strideH = 1,
      strideW = 1,
      dilationH = 1,
      dilationW = 1,
      padU = 0,
      padL = 0,
      dataType = NeoMatDataType.mxfp8E4M3.litValue
    )
    val expected = expectedLeaves(gemmParams, gemm)
    assert(expected.map(_.addr) == Seq(0x1000, 0x1400, 0x1020, 0x1420))
    assert(expected.map(_.scaleAddr) == Seq(0x4000, 0x4020, 0x4001, 0x4021))
    assert(expected.map(_.wiValidMask) == Seq(0xffff, 0x000f, 0xffff, 0x000f))

    simulate(new ConvAProducerTaskGen(gemmParams)) { dut =>
      pokeConfig(dut, gemm)
      issueCmd(dut)
      var releasePrevious = false
      expected.foreach { leaf =>
        dut.io.cmdOut.ready.poke(true.B)
        dut.io.releaseIn.poke(releasePrevious.B)
        dut.io.cmdOut.valid.expect(true.B)
        checkLeaf(dut, leaf)
        dut.clock.step()
        releasePrevious = true
      }
    }
  }

  it should "preserve the complete seven-level traversal across rollovers and random backpressure" in {
    val rolloverParams = MatParams(
      addrWidth = 20,
      MNKWidth = 12,
      sM = 2,
      sN = 1,
      sK = 2,
      cM = 4,
      cN = 1,
      cK = 2
    )
    val command = CmdConfig(
      addr = 0x12340,
      scaleBaseAddr = 0x54320,
      hiStride = 0x181,
      wiStride = 0x13,
      scaleHiStride = 0x31,
      scaleWiStride = 0x5,
      taskHi = 9,
      taskWi = 18,
      taskCi = 10,
      taskHk = 2,
      taskWk = 3,
      taskHo = 2,
      taskWo = 11,
      strideH = 2,
      strideW = 3,
      dilationH = 2,
      dilationW = 2,
      padU = 2,
      padL = 5,
      swizzle = 0x654321
    )

    // This shape crosses every loop boundary and wraps the four-entry regId
    // allocator repeatedly: 2*3*2*(2+2+1)*(2+1) = 180 leaves.
    assert(expectedLeaves(rolloverParams, command).size == 180)
    simulate(new ConvAProducerTaskGen(rolloverParams)) { dut =>
      val result = runWithBackpressure(dut, rolloverParams, command, new Random(0x5a17))
      assert(result.stalledValidCycles > 0)
      assert(result.emittedLeaves == 180)
    }
  }

  it should "keep all-padding loads safe and advance FP4 K128 leaves by four K32 scale groups" in {
    val recurrenceParams = MatParams(
      addrWidth = 20,
      MNKWidth = 12,
      sM = 2,
      sN = 1,
      sK = 2,
      cM = 4,
      cN = 1,
      cK = 2
    )
    val allPadding = CmdConfig(
      addr = 0xffff8,
      scaleBaseAddr = 0xffff4,
      hiStride = 0x101,
      wiStride = 0x21,
      scaleHiStride = 0x41,
      scaleWiStride = 0xb,
      taskHi = 2,
      taskWi = 3,
      taskCi = 5,
      taskHk = 2,
      taskWk = 2,
      taskHo = 2,
      taskWo = 9,
      strideH = 1,
      strideW = 2,
      dilationH = 1,
      dilationW = 1,
      padU = 7,
      padL = 15
    )
    val fp4 = CmdConfig(
      addr = 0x100,
      scaleBaseAddr = 0x800,
      hiStride = 0x80,
      wiStride = 0x10,
      scaleHiStride = 0x20,
      scaleWiStride = 0x3,
      taskHi = 1,
      taskWi = 4,
      taskCi = 19,
      taskHk = 1,
      taskWk = 1,
      taskHo = 1,
      taskWo = 1,
      strideH = 1,
      strideW = 1,
      dilationH = 1,
      dilationW = 1,
      padU = 0,
      padL = 0,
      dataType = NeoMatDataType.mxfp4.litValue
    )

    val allPadExpected = expectedLeaves(recurrenceParams, allPadding)
    assert(allPadExpected.nonEmpty && allPadExpected.forall(_.wiValidMask == 0))
    val fp4Expected = expectedLeaves(recurrenceParams, fp4)
    assert(fp4Expected.map(_.scaleAddr) == Seq(0x800, 0x804, 0x808))

    simulate(new ConvAProducerTaskGen(recurrenceParams)) { dut =>
      val allPadResult = runWithBackpressure(
        dut, recurrenceParams, allPadding, new Random(0xa11), firstRegId = 0)
      val fp4Result = runWithBackpressure(
        dut,
        recurrenceParams,
        fp4,
        new Random(0xf04),
        firstRegId = allPadResult.emittedLeaves)
      assert(fp4Result.emittedLeaves == 3)
    }
  }

  it should "match randomized affine addresses including addrWidth wrap" in {
    val randomParams = MatParams(
      addrWidth = 20,
      MNKWidth = 12,
      sM = 2,
      sN = 1,
      sK = 2,
      cM = 4,
      cN = 1,
      cK = 2
    )
    val generator = new Random(0xadd2e55L)
    val addrMask = (BigInt(1) << randomParams.addrWidth) - 1
    val dataTypes = Seq(
      NeoMatDataType.fp8E4M3.litValue,
      NeoMatDataType.mxfp4.litValue,
      NeoMatDataType.sint4.litValue
    )
    val commands = Seq.tabulate(12) { index =>
      CmdConfig(
        // Alternate high bases with ordinary bases so additions and affine
        // left-padding subtraction both cross the 20-bit boundary.
        addr = if ((index & 1) == 0) addrMask - generator.nextInt(96) else generator.nextInt(1 << 18),
        scaleBaseAddr = if ((index % 3) == 0) addrMask - generator.nextInt(64) else generator.nextInt(1 << 18),
        hiStride = 33 + generator.nextInt(512),
        wiStride = 3 + generator.nextInt(96),
        scaleHiStride = 11 + generator.nextInt(160),
        scaleWiStride = 1 + generator.nextInt(31),
        taskHi = 1 + generator.nextInt(8),
        taskWi = 1 + generator.nextInt(13),
        taskCi = 1 + generator.nextInt(23),
        taskHk = 1 + generator.nextInt(2),
        taskWk = 1 + generator.nextInt(2),
        taskHo = 1 + generator.nextInt(2),
        taskWo = 1 + generator.nextInt(11),
        strideH = 1 + generator.nextInt(3),
        strideW = 1 + generator.nextInt(3),
        dilationH = 1 + generator.nextInt(3),
        dilationW = 1 + generator.nextInt(3),
        padU = generator.nextInt(6),
        padL = generator.nextInt(9),
        dataType = dataTypes(index % dataTypes.size),
        swizzle = generator.nextInt(1 << 24)
      )
    }

    assert(commands.exists(c => expectedLeaves(randomParams, c).exists(_.addr < c.addr)))
    assert(commands.exists(c => expectedLeaves(randomParams, c).exists(_.scaleAddr < c.scaleBaseAddr)))

    simulate(new ConvAProducerTaskGen(randomParams)) { dut =>
      var firstRegId = BigInt(0)
      commands.zipWithIndex.foreach { case (command, index) =>
        val result = runWithBackpressure(
          dut,
          randomParams,
          command,
          new Random(0x900dL + index),
          firstRegId)
        firstRegId += result.emittedLeaves
      }
    }
  }
}
