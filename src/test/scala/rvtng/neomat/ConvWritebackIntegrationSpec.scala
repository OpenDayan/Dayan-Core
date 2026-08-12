/*
 * NeoMat Chisel test metadata
 * Tier: Regression
 * Covers: conv consumer writeback order through MatPostProcess and C-store address/data alignment.
 * Notes: Keep representative first-tile checks; larger output correctness remains a cosim concern.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import rvtng.fpmath.signedFP.SignedFPFrom

class ConvWritebackIntegrationProbe(params: MatParams) extends Module {
  val consumer = Module(new ConvConsumerTaskGen(params))
  val ppgen = Module(new ConvPostProcessTaskGen(params))
  val post = Module(new MatPostProcess(params))

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvConsumerTaskGenCmd(params)))
    val ppCmdIn = Flipped(Decoupled(new ConvPostProcessTaskGenCmd(params)))
    val aAck = Flipped(Decoupled(new MatProducerAck(params, params.log2CountATile)))
    val bAck = Flipped(Decoupled(new MatProducerAck(params, params.log2CountBTile)))
    val resultValid = Input(Bool())
    val resultFp32 = Input(Vec(params.cM * params.cN, UInt(32.W)))
    val resultRowBase = Input(UInt(log2Ceil(params.cM).W))
    val resultCSlot = Input(UInt(params.log2CountCTile.W))
    val busWReq = Decoupled(new MatAtomicCWriteReq(params))
    val busWResp = Input(new MatInnerTileChannelWriteResp)

    val calcValid = Output(Bool())
    val calcWriteback = Output(Bool())
    val calcRegC = Output(UInt(params.log2CountCTile.W))
    val ppCmdValid = Output(Bool())
    val ppCmdAddr = Output(UInt(params.addrWidth.W))
    val ppCmdClear = Output(Bool())
  })

  consumer.io.cmdIn <> io.cmdIn
  ppgen.io.cmdIn <> io.ppCmdIn
  consumer.io.aAck <> io.aAck
  consumer.io.bAck <> io.bAck
  consumer.io.ppAlloc <> post.io.ppAlloc

  post.io.cmdIn <> ppgen.io.cmdOut
  post.io.result.valid := io.resultValid
  post.io.result.bits.rowBase := io.resultRowBase
  post.io.result.bits.cSlot := io.resultCSlot
  post.io.result.bits.lastInGroup := io.resultCSlot === (params.countCTile - 1).U
  for (r <- 0 until 4; n <- 0 until params.cN) {
    val flatIdx = ((io.resultRowBase + r.U) * params.cN.U + n.U)(
      log2Ceil(params.cM * params.cN) - 1, 0)
    post.io.result.bits.data(r)(n) :=
      SignedFPFrom(params.wE, params.wF, io.resultFp32(flatIdx))
  }
  post.io.busRReq.ready := true.B
  post.io.busRResp.valid := false.B
  post.io.busRResp.bits := 0.U.asTypeOf(post.io.busRResp.bits)
  io.busWReq <> post.io.busWReq
  post.io.busWResp := io.busWResp

  io.calcValid := consumer.io.cmdOut.valid
  io.calcWriteback := consumer.io.cmdOut.bits.writeback
  io.calcRegC := consumer.io.cmdOut.bits.regC
  io.ppCmdValid := ppgen.io.cmdOut.valid
  io.ppCmdAddr := ppgen.io.cmdOut.bits.addr
  io.ppCmdClear := ppgen.io.cmdOut.bits.clear

  consumer.io.cmdOut.ready := true.B
}

class ConvWritebackIntegrationSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim with Matchers {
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

  private def initIO(dut: ConvWritebackIntegrationProbe): Unit = {
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.ppCmdIn.valid.poke(false.B)
    dut.io.aAck.valid.poke(true.B)
    dut.io.bAck.valid.poke(true.B)
    dut.io.resultValid.poke(false.B)
    dut.io.resultRowBase.poke(0.U)
    dut.io.resultCSlot.poke(0.U)
    dut.io.resultFp32.foreach(_.poke(fp32Zero.U))
    dut.io.busWReq.ready.poke(false.B)
    dut.io.busWResp.valid.poke(false.B)
    dut.io.busWResp.last.poke(false.B)
  }

  private def pokeSharedCmd(dut: ConvWritebackIntegrationProbe): Unit = {
    dut.io.cmdIn.bits.dataType.poke(2.U)
    dut.io.cmdIn.bits.bf16.poke(true.B)
    dut.io.cmdIn.bits.taskCi.poke(32.U)
    dut.io.cmdIn.bits.taskCo.poke(16.U)
    dut.io.cmdIn.bits.taskHk.poke(1.U)
    dut.io.cmdIn.bits.taskWk.poke(1.U)
    dut.io.cmdIn.bits.taskHo.poke(1.U)
    dut.io.cmdIn.bits.taskWo.poke(16.U)

    dut.io.ppCmdIn.bits.addr.poke("h2000".U)
    dut.io.ppCmdIn.bits.hoStride.poke(1024.U)
    dut.io.ppCmdIn.bits.woStride.poke(64.U)
    dut.io.ppCmdIn.bits.swizzle.poke(0.U)
    dut.io.ppCmdIn.bits.taskCi.poke(32.U)
    dut.io.ppCmdIn.bits.taskCo.poke(16.U)
    dut.io.ppCmdIn.bits.taskHk.poke(1.U)
    dut.io.ppCmdIn.bits.taskWk.poke(1.U)
    dut.io.ppCmdIn.bits.taskHo.poke(1.U)
    dut.io.ppCmdIn.bits.taskWo.poke(16.U)
    dut.io.ppCmdIn.bits.accumulate.poke(false.B)
  }

  private def issueCmd(dut: ConvWritebackIntegrationProbe): Unit = {
    dut.io.cmdIn.valid.poke(true.B)
    dut.io.ppCmdIn.valid.poke(true.B)
    while (!(dut.io.cmdIn.ready.peek().litToBoolean && dut.io.ppCmdIn.ready.peek().litToBoolean)) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.ppCmdIn.valid.poke(false.B)
  }

  private def driveFourOneHotResults(
    dut: ConvWritebackIntegrationProbe,
    localW: Int,
    localCo: Int
  ): Unit = {
    dut.io.resultFp32.zipWithIndex.foreach { case (elem, idx) =>
      val row = idx / params.cN
      val col = idx % params.cN
      elem.poke((if (row == localW && col == localCo) fp32One else fp32Zero).U)
    }
    (0 until params.cM by 4).reverse.foreach { rowBase =>
      for (cSlot <- 0 until params.countCTile) {
        dut.io.resultRowBase.poke(rowBase.U)
        dut.io.resultCSlot.poke(cSlot.U)
        dut.io.resultValid.poke(true.B)
        dut.clock.step()
      }
    }
    dut.io.resultValid.poke(false.B)
    dut.io.resultFp32.foreach(_.poke(fp32Zero.U))
  }

  private def collectNonZeroWrites(dut: ConvWritebackIntegrationProbe): Seq[(BigInt, BigInt)] = {
    val writesPerPpCmd = (params.cM * params.cN * 4) /
      (params.busWriteChannel * params.channelWidth)
    var remain = writesPerPpCmd * 4
    var nonZeros = Vector.empty[(BigInt, BigInt)]
    var idleCycles = 0

    dut.io.busWReq.ready.poke(true.B)

    while (remain > 0) {
      val fire = dut.io.busWReq.valid.peek().litToBoolean &&
        dut.io.busWReq.ready.peek().litToBoolean
      if (fire) {
        for (lane <- 0 until params.busWriteChannel) {
          val baseAddr = dut.io.busWReq.bits.addr(lane).peek().litValue
          val bytes = dut.io.busWReq.bits.data(lane).map(_.peek().litValue.toInt)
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
        remain -= 1
        idleCycles = 0
      } else {
        idleCycles += 1
        require(idleCycles < 64, "timed out waiting for busWReq traffic")
      }
      dut.clock.step()
    }

    nonZeros
  }

  behavior of "Conv writeback integration"

  it should "keep consumer writeback order aligned with pp command order for the first real full tile" in {
    simulate(new ConvWritebackIntegrationProbe(params)) { dut =>
      initIO(dut)
      pokeSharedCmd(dut)

      var nextA = 0
      var nextB = 0
      def driveAcks(): Unit = {
        dut.io.aAck.bits.regId.poke(nextA.U)
        dut.io.bAck.bits.regId.poke(nextB.U)
      }

      driveAcks()
      issueCmd(dut)

      val expectedPpBases = Seq(BigInt("2000", 16), BigInt("2020", 16), BigInt("2200", 16), BigInt("2220", 16))
      val expectedRegCs = Seq(0, 1, 2, 3)

      var ppIdx = 0
      var wbIdx = 0
      val maxCycles = 32
      for (_ <- 0 until maxCycles if (ppIdx < 4 || wbIdx < 4)) {
        driveAcks()

        if (dut.io.ppCmdValid.peek().litToBoolean && ppIdx < 4) {
          dut.io.ppCmdAddr.expect(expectedPpBases(ppIdx).U)
          dut.io.ppCmdClear.expect(true.B)
          ppIdx += 1
        }

        if (dut.io.calcValid.peek().litToBoolean && dut.io.calcWriteback.peek().litToBoolean && wbIdx < 4) {
          dut.io.calcRegC.expect(expectedRegCs(wbIdx).U)
          val aReady = dut.io.aAck.ready.peek().litToBoolean
          val bReady = dut.io.bAck.ready.peek().litToBoolean
          dut.clock.step()
          if (aReady) nextA = (nextA + 1) % params.countATile
          if (bReady) nextB = (nextB + 1) % params.countBTile
          wbIdx += 1
        } else {
          val aReady = dut.io.aAck.ready.peek().litToBoolean
          val bReady = dut.io.bAck.ready.peek().litToBoolean
          dut.clock.step()
          if (aReady) nextA = (nextA + 1) % params.countATile
          if (bReady) nextB = (nextB + 1) % params.countBTile
        }
      }

      ppIdx shouldBe 4
      wbIdx shouldBe 4

      driveFourOneHotResults(dut, localW = 3, localCo = 7)
      val nonZeros = collectNonZeroWrites(dut)
      nonZeros should contain theSameElementsAs Seq(
        (BigInt("20dc", 16), fp32One),
        (BigInt("20fc", 16), fp32One),
        (BigInt("22dc", 16), fp32One),
        (BigInt("22fc", 16), fp32One)
      )
    }
  }
}
