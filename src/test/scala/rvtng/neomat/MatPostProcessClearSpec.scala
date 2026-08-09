/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: MatPostProcess clear/RMW behavior, same-address hazards, finish timing, and default-cM16 tails.
 * Notes: Keep RMW race cases as regression capsules until scenario helpers cover the same hazards.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import _root_.circt.stage.ChiselStage
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import rvtng.fpmath.signedFP.SignedFPFrom

class MatPostProcessClearProbe(params: MatParams) extends Module {
  val inner = Module(new MatPostProcess(params))

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new DPAPostProcessCmd(params)))
    val resultValid = Input(Bool())
    val resultFp32 = Input(Vec(params.cM * params.cN, UInt(32.W)))
    val resultRowBase = Input(UInt(log2Ceil(params.cM).W))
    val ppAllocReady = Input(Bool())
    val ppAllocValid = Output(Bool())
    val finish = Output(Bool())
    val busWReq = Vec(params.busWriteChannel, Decoupled(new MatInnerTileWriteReq(params)))
    val busWResp = Input(Vec(params.busWriteChannel, new MatInnerTileChannelWriteResp))
  })

  inner.io.cmdIn <> io.cmdIn
  inner.io.ppAlloc.ready := io.ppAllocReady
  io.ppAllocValid := inner.io.ppAlloc.valid
  inner.io.result.valid := io.resultValid
  inner.io.result.bits.rowBase := io.resultRowBase
  inner.io.result.bits.cSlot := 0.U
  for (r <- 0 until 4; n <- 0 until params.cN) {
    val flatIdx = ((io.resultRowBase + r.U) * params.cN.U + n.U)(
      log2Ceil(params.cM * params.cN) - 1, 0)
    inner.io.result.bits.data(r)(n) :=
      SignedFPFrom(params.wE, params.wF, io.resultFp32(flatIdx))
  }
  inner.io.busRReq.ready := true.B
  inner.io.busRResp := 0.U.asTypeOf(inner.io.busRResp)
  io.busWReq <> inner.io.busWReq
  inner.io.busWResp := io.busWResp
  io.finish := inner.io.finish
}

class MatPostProcessClearSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim with Matchers {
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

  private def initIO(dut: MatPostProcessClearProbe): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdIn.bits.addr.poke(0.U)
    dut.io.cmdIn.bits.stride.poke(0.U)
    dut.io.cmdIn.bits.swizzle.poke(0.U)
    dut.io.cmdIn.bits.clear.poke(false.B)
    dut.io.cmdIn.bits.last.poke(false.B)
    dut.io.resultValid.poke(false.B)
    dut.io.resultRowBase.poke(0.U)
    dut.io.ppAllocReady.poke(false.B)
    dut.io.resultFp32.foreach(_.poke(fp32Zero.U))
    dut.io.busWReq.foreach(_.ready.poke(false.B))
    dut.io.busWResp.foreach { resp =>
      resp.valid.poke(false.B)
      resp.last.poke(false.B)
    }
  }

  private def reserveOneResultTile(dut: MatPostProcessClearProbe): Unit = {
    var guard = 0
    while (!dut.io.ppAllocValid.peek().litToBoolean && guard < 32) {
      dut.clock.step()
      guard += 1
    }
    require(guard < 32, "timed out waiting for post-process capacity")
    dut.io.ppAllocReady.poke(true.B)
    dut.clock.step()
    dut.io.ppAllocReady.poke(false.B)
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

  private def completeOneStore(dut: MatPostProcessClearProbe): Unit = {
    for (cycle <- 0 until 4) {
      dut.io.busWResp.foreach { resp =>
        resp.valid.poke(true.B)
        resp.last.poke((cycle == 3).B)
      }
      dut.clock.step()
    }
    dut.io.busWResp.foreach { resp =>
      resp.valid.poke(false.B)
      resp.last.poke(false.B)
    }
  }

  private def driveOneHotResult(dut: MatPostProcessClearProbe, localW: Int, localCo: Int): Unit = {
    dut.io.resultFp32.zipWithIndex.foreach { case (elem, idx) =>
      val row = idx / params.cN
      val col = idx % params.cN
      elem.poke((if (row == localW && col == localCo) fp32One else fp32Zero).U)
    }
    (0 until params.cM by 4).reverse.foreach { rowBase =>
      dut.io.resultRowBase.poke(rowBase.U)
      dut.io.resultValid.poke(true.B)
      dut.clock.step()
    }
    dut.io.resultValid.poke(false.B)
    dut.io.resultFp32.foreach(_.poke(fp32Zero.U))
  }

  private def collectNonZeroWrites(dut: MatPostProcessClearProbe): Seq[(BigInt, BigInt)] = {
    var remain = (params.cM * params.cN * 4) / params.channelWidth
    var nonZeros = Vector.empty[(BigInt, BigInt)]
    var idleCycles = 0

    dut.io.busWReq.foreach(_.ready.poke(true.B))

    while (remain > 0) {
      val fires = dut.io.busWReq.zipWithIndex.filter(_._1.valid.peek().litToBoolean)
      if (fires.nonEmpty) {
        fires.foreach { case (port, _) =>
          val baseAddr = port.bits.addr.peek().litValue
          val bytes = port.bits.data.map(_.peek().litValue.toInt)
          for (wordIdx <- 0 until (params.channelWidth / 4)) {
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
        require(idleCycles < 32,
          s"timed out waiting for busWReq traffic: remaining=$remain, nonZeros=${nonZeros.size}")
      }
      dut.clock.step()
    }

    nonZeros
  }

  behavior of "MatPostProcess clear writeback"

  it should "elaborate sequential writeback without the systolic four-row constraint" in {
    ChiselStage.emitSystemVerilog(new MatPostProcess(MatParams(
      addrWidth = 20,
      MNKWidth = 16,
      sM = 2,
      sN = 2,
      sK = 16,
      cM = 6,
      cN = 8,
      cK = 32,
      busChannel = 2,
      busWriteChannel = 2
    )))
  }

  it should "write a single onehot result to the expected address for subCo0 tiles" in {
    simulate(new MatPostProcessClearProbe(params)) { dut =>
      initIO(dut)
      issueClearWrite(dut, baseAddr = 0, stride = 64)
      reserveOneResultTile(dut)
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
      reserveOneResultTile(dut)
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
      reserveOneResultTile(dut)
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
}
