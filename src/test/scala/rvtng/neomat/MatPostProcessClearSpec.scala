/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: MatPostProcess clear/RMW store behavior, same-address hazards, finish timing, and default cM16 tails.
 * Notes: Keep RMW race cases as regression capsules until scenario helpers cover the same hazards.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import rvtng.fpmath.signedFP.SignedFPFrom

class MatPostProcessClearProbe(params: MatParams) extends Module {
  val inner = Module(new MatPostProcess(params))

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new DPAPostProcessCmd(params)))
    val ppAllocReady = Input(Bool())
    val resultValid = Input(Bool())
    val resultFp32 = Input(Vec(params.cM * params.cN, UInt(32.W)))
    val finish = Output(Bool())
    val busRReq = Decoupled(new MatInnerTileReadReq(params, params.log2CountCTile, inner.log2CReadTransactionCount))
    val busRResp = Input(Vec(params.busChannel, new MatInnerTileChannelReadResp(params,
      params.log2CountCTile, inner.log2CReadTransactionCount)))
    val busWReq = Vec(params.busWriteChannel, Decoupled(new MatInnerTileWriteReq(params)))
    val busWResp = Input(Vec(params.busWriteChannel, new MatInnerTileChannelWriteResp))
  })

  inner.io.cmdIn <> io.cmdIn
  inner.io.ppAlloc.ready := io.ppAllocReady
  inner.io.result.valid := io.resultValid
  inner.io.result.bits := VecInit(io.resultFp32.map(SignedFPFrom(params.wE, params.wF, _)))
  io.busRReq <> inner.io.busRReq
  inner.io.busRResp := io.busRResp
  io.busWReq <> inner.io.busWReq
  inner.io.busWResp := io.busWResp
  io.finish := inner.io.finish
}

class MatPostProcessClearSpec extends AnyFlatSpec with ChiselSim with Matchers {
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

  private val fp32Zero = BigInt("00000000", 16)
  private val fp32One = BigInt("3f800000", 16)
  private val fp32Two = BigInt("40000000", 16)
  private val fp32Four = BigInt("40800000", 16)
  private val fp32Seven = BigInt("40e00000", 16)

  private def initIO(dut: MatPostProcessClearProbe, p: MatParams = params): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdIn.bits.addr.poke(0.U)
    dut.io.cmdIn.bits.stride.poke(0.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.clear.poke(false.B)
    dut.io.cmdIn.bits.last.poke(false.B)
    dut.io.ppAllocReady.poke(false.B)
    dut.io.resultValid.poke(false.B)
    dut.io.resultFp32.foreach(_.poke(fp32Zero.U))
    dut.io.busRReq.ready.poke(true.B)
    dut.io.busRResp.foreach { resp =>
      resp.valid.poke(false.B)
      resp.regId.poke(0.U)
      if (resp.position.getWidth > 0) {
        resp.position.poke(0.U)
      }
      resp.dataType.poke(NeoMatDataType.bf16)
      resp.wideK.poke(false.B)
      resp.zeroPad.hiValid.poke(true.B)
      resp.zeroPad.wiValidMask.poke(((BigInt(1) << p.cM) - 1).U)
      resp.last.poke(false.B)
      resp.data.foreach(_.poke(0.U))
    }
    dut.io.busWReq.foreach(_.ready.poke(true.B))
    dut.io.busWResp.foreach { resp =>
      resp.valid.poke(false.B)
      resp.last.poke(false.B)
    }
  }

  private def issueClearWrite(dut: MatPostProcessClearProbe, baseAddr: BigInt, stride: BigInt): Unit = {
    dut.io.cmdIn.valid.poke(true.B)
    dut.io.cmdIn.bits.addr.poke(baseAddr.U)
    dut.io.cmdIn.bits.stride.poke(stride.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.clear.poke(true.B)
    dut.io.cmdIn.bits.last.poke(true.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  private def pokeCmd(
    dut: MatPostProcessClearProbe,
    baseAddr: BigInt,
    stride: BigInt,
    clear: Boolean,
    last: Boolean = false
  ): Unit = {
    dut.io.cmdIn.valid.poke(true.B)
    dut.io.cmdIn.bits.addr.poke(baseAddr.U)
    dut.io.cmdIn.bits.stride.poke(stride.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.clear.poke(clear.B)
    dut.io.cmdIn.bits.last.poke(last.B)
  }

  private def completeOneStore(dut: MatPostProcessClearProbe, p: MatParams = params): Unit = {
    val transactionCount = (p.cM * p.cN * 4 + (p.busWriteChannel * p.channelWidth) - 1) /
      (p.busWriteChannel * p.channelWidth)
    for (cycle <- 0 until transactionCount) {
      dut.io.busWResp.foreach { resp =>
        resp.valid.poke(true.B)
        resp.last.poke((cycle == transactionCount - 1).B)
      }
      dut.clock.step()
    }
    dut.io.busWResp.foreach { resp =>
      resp.valid.poke(false.B)
      resp.last.poke(false.B)
    }
  }

  private def driveOneHotResult(
    dut: MatPostProcessClearProbe,
    localW: Int,
    localCo: Int,
    p: MatParams = params
  ): Unit = {
    dut.io.resultFp32.zipWithIndex.foreach { case (elem, idx) =>
      val row = idx / p.cN
      val col = idx % p.cN
      elem.poke((if (row == localW && col == localCo) fp32One else fp32Zero).U)
    }
    dut.io.resultValid.poke(true.B)
    dut.clock.step()
    dut.io.resultValid.poke(false.B)
    dut.io.resultFp32.foreach(_.poke(fp32Zero.U))
  }

  private def collectNonZeroWrites(
    dut: MatPostProcessClearProbe,
    p: MatParams = params
  ): Seq[(BigInt, BigInt)] = {
    var remain = (p.cM * p.cN * 4) / p.channelWidth
    var nonZeros = Vector.empty[(BigInt, BigInt)]
    var idleCycles = 0

    while (remain > 0) {
      val fires = dut.io.busWReq.zipWithIndex.filter(_._1.valid.peek().litToBoolean)
      if (fires.nonEmpty) {
        fires.foreach { case (port, _) =>
          val baseAddr = port.bits.addr.peek().litValue
          val bytes = port.bits.data.map(_.peek().litValue.toInt)
          for (wordIdx <- 0 until (p.channelWidth / 4)) {
            val byteBase = wordIdx * 4
            val word =
              (BigInt(bytes(byteBase + 3)) << 24) |
              (BigInt(bytes(byteBase + 2)) << 16) |
              (BigInt(bytes(byteBase + 1)) << 8) |
              BigInt(bytes(byteBase))
            if (word != 0) {
              nonZeros :+= (baseAddr + wordIdx * 4, word)
            }
          }
        }
        remain -= fires.length
        idleCycles = 0
      } else {
        idleCycles += 1
        require(idleCycles < 32, "timed out waiting for busWReq traffic")
      }
      dut.clock.step()
    }

    nonZeros
  }

  private def collectWritesToMemory(
    dut: MatPostProcessClearProbe,
    memory: scala.collection.mutable.Map[BigInt, BigInt],
    p: MatParams = params
  ): Unit = {
    val transactionCount = (p.cM * p.cN * 4 + (p.busWriteChannel * p.channelWidth) - 1) /
      (p.busWriteChannel * p.channelWidth)
    var remain = transactionCount * p.busWriteChannel
    var idleCycles = 0

    while (remain > 0) {
      val fires = dut.io.busWReq.filter(_.valid.peek().litToBoolean)
      if (fires.nonEmpty) {
        fires.foreach { port =>
          val baseAddr = port.bits.addr.peek().litValue
          val bytes = port.bits.data.map(_.peek().litValue.toInt)
          for (wordIdx <- 0 until (p.channelWidth / 4)) {
            val byteBase = wordIdx * 4
            val word =
              (BigInt(bytes(byteBase + 3)) << 24) |
              (BigInt(bytes(byteBase + 2)) << 16) |
              (BigInt(bytes(byteBase + 1)) << 8) |
              BigInt(bytes(byteBase))
            memory(baseAddr + wordIdx * 4) = word
          }
        }
        remain -= fires.length
        idleCycles = 0
      } else {
        idleCycles += 1
        require(idleCycles < 64, "timed out waiting for busWReq traffic")
      }
      dut.clock.step()
    }
  }

  private def driveReadResponses(
    dut: MatPostProcessClearProbe,
    p: MatParams,
    wordFor: (Int, Int) => BigInt
  ): Unit = {
    val readTransactionCount = (p.cM * p.cN * 4 + (p.busChannel * p.channelWidth) - 1) /
      (p.busChannel * p.channelWidth)

    var served = 0
    var cycles = 0
    while (served < readTransactionCount && cycles < 64) {
      if (dut.io.busRReq.valid.peek().litToBoolean) {
        val pos = dut.io.busRReq.bits.position.peek().litValue.toInt
        for (c <- 0 until p.busChannel) {
          val row = pos * p.busChannel + c
          dut.io.busRResp(c).valid.poke((row < p.cM).B)
          if (dut.io.busRResp(c).position.getWidth > 0) {
            dut.io.busRResp(c).position.poke(pos.U)
          }
          dut.io.busRResp(c).dataType.poke(NeoMatDataType.bf16)
          dut.io.busRResp(c).wideK.poke(false.B)
          dut.io.busRResp(c).zeroPad.hiValid.poke(true.B)
          dut.io.busRResp(c).zeroPad.wiValidMask.poke(((BigInt(1) << p.cM) - 1).U)
          dut.io.busRResp(c).last.poke((pos == readTransactionCount - 1).B)
          for (col <- 0 until p.cN) {
            val word = if (row < p.cM) wordFor(row, col) else fp32Zero
            for (byte <- 0 until 4) {
              dut.io.busRResp(c).data(col * 4 + byte).poke(((word >> (8 * byte)) & 0xff).U)
            }
          }
        }
        dut.clock.step()
        dut.io.busRResp.foreach(_.valid.poke(false.B))
        served += 1
      } else {
        dut.clock.step()
      }
      cycles += 1
    }
    assert(served == readTransactionCount, s"served $served/$readTransactionCount C read responses")
  }

  private def issueCmdAndWait(
    dut: MatPostProcessClearProbe,
    baseAddr: BigInt,
    stride: BigInt,
    clear: Boolean,
    last: Boolean
  ): Unit = {
    pokeCmd(dut, baseAddr = baseAddr, stride = stride, clear = clear, last = last)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
  }

  behavior of "MatPostProcess clear writeback"

  it should "write a single onehot result to the expected address for subCo0 tiles" in {
    simulate(new MatPostProcessClearProbe(params)) { dut =>
      initIO(dut)
      issueClearWrite(dut, baseAddr = 0, stride = 64)
      driveOneHotResult(dut, localW = 3, localCo = 7)

      val nonZeros = collectNonZeroWrites(dut)
      nonZeros should have size 1
      nonZeros.head._1 shouldBe 220
      nonZeros.head._2 shouldBe fp32One
    }
  }

  it should "write a single onehot result to the expected address for subCo1 tiles" in {
    simulate(new MatPostProcessClearProbe(params)) { dut =>
      initIO(dut)
      issueClearWrite(dut, baseAddr = 32, stride = 64)
      driveOneHotResult(dut, localW = 3, localCo = 7)

      val nonZeros = collectNonZeroWrites(dut)
      nonZeros should have size 1
      nonZeros.head._1 shouldBe 252
      nonZeros.head._2 shouldBe fp32One
    }
  }

  it should "stall read-modify-write commands only while the same C tile store is pending" in {
    simulate(new MatPostProcessClearProbe(params)) { dut =>
      initIO(dut)

      issueClearWrite(dut, baseAddr = 0, stride = 64)
      driveOneHotResult(dut, localW = 0, localCo = 0)
      dut.clock.step(8)

      pokeCmd(dut, baseAddr = 32, stride = 64, clear = false)
      dut.io.cmdIn.ready.expect(true.B)

      pokeCmd(dut, baseAddr = 0, stride = 64, clear = false)
      dut.io.cmdIn.ready.expect(false.B)

      completeOneStore(dut)
      dut.io.cmdIn.ready.expect(true.B)
      dut.io.cmdIn.valid.poke(false.B)
    }
  }

  // Regression: same-address RMW must wait for every pending store channel response.
  it should "keep a same-tile RMW blocked until every write channel retires the store" in {
    simulate(new MatPostProcessClearProbe(params)) { dut =>
      initIO(dut)

      issueClearWrite(dut, baseAddr = 0, stride = 64)

      for (_ <- 0 until 3) {
        dut.io.busWResp(0).valid.poke(true.B)
        dut.io.busWResp(1).valid.poke(true.B)
        dut.clock.step()
      }
      for (_ <- 0 until 2) {
        dut.io.busWResp(0).valid.poke(true.B)
        dut.io.busWResp(1).valid.poke(false.B)
        dut.clock.step()
      }
      dut.io.busWResp.foreach(_.valid.poke(false.B))

      pokeCmd(dut, baseAddr = 0, stride = 64, clear = false)
      dut.io.cmdIn.ready.expect(false.B)

      dut.io.busWResp(1).valid.poke(true.B)
      dut.clock.step()
      dut.io.busWResp.foreach(_.valid.poke(false.B))
      dut.io.cmdIn.ready.expect(true.B)
      dut.io.cmdIn.valid.poke(false.B)
    }
  }

  // Regression: writeback finish must not pulse before the final write-channel response returns.
  it should "latch writeback finish until all write channels report the final response" in {
    simulate(new MatPostProcessClearProbe(params)) { dut =>
      initIO(dut)

      issueClearWrite(dut, baseAddr = 0, stride = 64)
      driveOneHotResult(dut, localW = 0, localCo = 0)

      val transactionCount = (params.cM * params.cN * 4 + (params.busWriteChannel * params.channelWidth) - 1) /
        (params.busWriteChannel * params.channelWidth)
      for (_ <- 0 until (transactionCount - 1)) {
        dut.io.busWResp.foreach { resp =>
          resp.valid.poke(true.B)
          resp.last.poke(false.B)
        }
        dut.io.finish.expect(false.B)
        dut.clock.step()
      }

      dut.io.busWResp(0).valid.poke(true.B)
      dut.io.busWResp(0).last.poke(true.B)
      dut.io.busWResp(1).valid.poke(false.B)
      dut.io.busWResp(1).last.poke(false.B)
      dut.io.finish.expect(false.B)
      dut.clock.step()

      dut.io.busWResp(0).last.poke(false.B)
      dut.io.busWResp(0).valid.poke(false.B)
      dut.io.busWResp(1).valid.poke(true.B)
      dut.io.busWResp(1).last.poke(true.B)
      dut.io.finish.expect(true.B)
      dut.clock.step()

      dut.io.busWResp.foreach { resp =>
        resp.valid.poke(false.B)
        resp.last.poke(false.B)
      }
      dut.io.finish.expect(false.B)
    }
  }

  it should "write default cM16 tail rows to the expected C addresses" in {
    val p = MatParams()
    val stride = 1024

    simulate(new MatPostProcessClearProbe(p)) { dut =>
      initIO(dut)
      issueClearWrite(dut, baseAddr = 0, stride = stride)
      driveOneHotResult(dut, localW = 14, localCo = 7, p = p)

      val row14Writes = collectNonZeroWrites(dut, p)
      row14Writes should have size 1
      row14Writes.head._1 shouldBe (14 * stride + 7 * 4)
      row14Writes.head._2 shouldBe fp32One
    }

    simulate(new MatPostProcessClearProbe(p)) { dut =>
      initIO(dut)
      issueClearWrite(dut, baseAddr = 0, stride = stride)
      driveOneHotResult(dut, localW = 15, localCo = 7, p = p)

      val row15Writes = collectNonZeroWrites(dut, p)
      row15Writes should have size 1
      row15Writes.head._1 shouldBe (15 * stride + 7 * 4)
      row15Writes.head._2 shouldBe fp32One
    }
  }

  it should "keep default cM16 same-tile RMW blocked through all per-channel write responses" in {
    val p = MatParams()
    val transactionCount = (p.cM * p.cN * 4 + (p.busWriteChannel * p.channelWidth) - 1) /
      (p.busWriteChannel * p.channelWidth)

    simulate(new MatPostProcessClearProbe(p)) { dut =>
      initIO(dut)

      issueClearWrite(dut, baseAddr = 0, stride = 1024)

      for (_ <- 0 until (transactionCount - 1)) {
        dut.io.busWResp.foreach { resp =>
          resp.valid.poke(true.B)
          resp.last.poke(false.B)
        }
        dut.clock.step()
      }
      dut.io.busWResp.foreach(_.valid.poke(false.B))

      pokeCmd(dut, baseAddr = 0, stride = 1024, clear = false)
      dut.io.cmdIn.ready.expect(false.B)

      dut.io.busWResp(0).valid.poke(true.B)
      dut.clock.step()
      dut.io.busWResp(0).valid.poke(false.B)
      dut.io.cmdIn.ready.expect(false.B)

      dut.io.busWResp(1).valid.poke(true.B)
      dut.clock.step()
      dut.io.busWResp.foreach(_.valid.poke(false.B))
      dut.io.cmdIn.ready.expect(true.B)
      dut.io.cmdIn.valid.poke(false.B)
    }
  }

  it should "add old C and result for default cM16 tail rows during RMW" in {
    val p = MatParams()
    val stride = 256

    Seq(14, 15).foreach { localRow =>
      simulate(new MatPostProcessClearProbe(p)) { dut =>
        initIO(dut)

        pokeCmd(dut, baseAddr = 0, stride = stride, clear = false, last = true)
        while (!dut.io.cmdIn.ready.peek().litToBoolean) {
          dut.clock.step()
        }
        dut.clock.step()
        dut.io.cmdIn.valid.poke(false.B)

        driveReadResponses(dut, p, { (row, col) =>
          if (row == localRow && col == 7) fp32One else fp32Zero
        })
        driveOneHotResult(dut, localW = localRow, localCo = 7, p = p)

        val nonZeros = collectNonZeroWrites(dut, p)
        nonZeros should have size 1
        nonZeros.head._1 shouldBe (localRow * stride + 7 * 4)
        nonZeros.head._2 shouldBe fp32Two
      }
    }
  }

  // Regression: default cM16 tail rows must survive repeated same-address accumulation.
  it should "preserve default cM16 tail rows across three same-address accumulation passes" in {
    val p = MatParams()
    val baseAddr = BigInt(0)
    val stride = BigInt(256)
    val targetCol = 7
    val targetRows = Seq(14, 15)
    val memory = scala.collection.mutable.Map.empty[BigInt, BigInt]

    def targetAddr(row: Int): BigInt = baseAddr + row * stride + targetCol * 4

    def driveTailResult(dut: MatPostProcessClearProbe, word: BigInt): Unit = {
      dut.io.resultFp32.zipWithIndex.foreach { case (elem, idx) =>
        val row = idx / p.cN
        val col = idx % p.cN
        elem.poke((if (targetRows.contains(row) && col == targetCol) word else fp32Zero).U)
      }
      dut.io.resultValid.poke(true.B)
      dut.clock.step()
      dut.io.resultValid.poke(false.B)
      dut.io.resultFp32.foreach(_.poke(fp32Zero.U))
    }

    simulate(new MatPostProcessClearProbe(p)) { dut =>
      initIO(dut)

      issueCmdAndWait(dut, baseAddr, stride, clear = true, last = false)
      driveTailResult(dut, fp32One)
      collectWritesToMemory(dut, memory, p)
      completeOneStore(dut, p)

      issueCmdAndWait(dut, baseAddr, stride, clear = false, last = false)
      driveReadResponses(dut, p, { (row, col) =>
        memory.getOrElse(baseAddr + row * stride + col * 4, fp32Zero)
      })
      driveTailResult(dut, fp32Two)
      collectWritesToMemory(dut, memory, p)
      completeOneStore(dut, p)

      issueCmdAndWait(dut, baseAddr, stride, clear = false, last = true)
      driveReadResponses(dut, p, { (row, col) =>
        memory.getOrElse(baseAddr + row * stride + col * 4, fp32Zero)
      })
      driveTailResult(dut, fp32Four)
      collectWritesToMemory(dut, memory, p)
      completeOneStore(dut, p)

      targetRows.foreach { row =>
        memory(targetAddr(row)) shouldBe fp32Seven
      }
    }
  }
}
