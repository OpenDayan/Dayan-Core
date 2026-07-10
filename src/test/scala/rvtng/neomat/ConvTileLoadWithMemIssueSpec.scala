/*
 * NeoMat Chisel test metadata
 * Tier: Regression
 * Covers: conv one-hot payloads through producer, memory issue, and tile-register integration.
 * Notes: Keep as a narrow integration guard; fold into General tile-load scenarios if they cover the same path.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class ConvATileWithMemIssueProbe(params: MatParams) extends Module {
  val producer = Module(new ConvAProducerTaskGen(params))
  val tile = Module(new MatTileRegisters(params, params.log2CountATile, params.cM * params.cK))
  val issue = Module(new MatMemLoadTaskIssue(params, 1, params.log2CountATile, 1))

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvAProducerTaskGenCmd(params)))
    val uramAReady = Input(Bool())
    val uramDValid = Input(Bool())
    val uramDId = Input(UInt(issue.io.uramIf.params.idWidth.W))
    val uramDData = Input(Vec(params.busChannel, UInt((params.channelWidth * 8).W)))
    val tileRe = Input(Bool())
    val tileRegId = Input(UInt(params.log2CountATile.W))

    val uramAValid = Output(Bool())
    val uramAAddr = Output(Vec(params.busChannel, UInt(params.addrWidth.W)))
    val uramAId = Output(UInt(issue.io.uramIf.params.idWidth.W))
    val tileBytes = Output(Vec(params.cM, Vec(params.cK, UInt(8.W))))
  })

  producer.io.cmdIn <> io.cmdIn
  producer.io.ackIn := false.B
  producer.io.ackOut.ready := true.B
  producer.io.releaseIn := false.B

  tile.io.cmdIn <> producer.io.cmdOut
  issue.io.busRReq(0).valid := tile.io.busReq.valid
  tile.io.busReq.ready := issue.io.busRReq(0).ready
  issue.io.busRReq(0).bits.regId := tile.io.busReq.bits.regId
  issue.io.busRReq(0).bits.position := tile.io.busReq.bits.position
  issue.io.busRReq(0).bits.addr := tile.io.busReq.bits.addr
  issue.io.busRReq(0).bits.stride := tile.io.busReq.bits.stride
  issue.io.busRReq(0).bits.swizzle := tile.io.busReq.bits.swizzle
  issue.io.busRReq(0).bits.portMask := Fill(params.busChannel, 1.U(1.W))
  issue.io.busRReq(0).bits.byteMode := false.B
  issue.io.busRReq(0).bits.dataType := tile.io.busReq.bits.dataType
  issue.io.busRReq(0).bits.wideK := tile.io.busReq.bits.wideK
  issue.io.busRReq(0).bits.zeroPad := tile.io.busReq.bits.zeroPad
  issue.io.busRReq(0).bits.last := tile.io.busReq.bits.last
  tile.io.busResp := issue.io.busRResp(0)
  tile.io.re := io.tileRe
  tile.io.regId := io.tileRegId

  issue.io.uramIf.a.ready := io.uramAReady
  issue.io.uramIf.d.valid := io.uramDValid
  issue.io.uramIf.d.bits.id := io.uramDId
  issue.io.uramIf.d.bits.data.get := io.uramDData

  io.uramAValid := issue.io.uramIf.a.valid
  io.uramAId := issue.io.uramIf.a.bits.id
  io.uramAAddr := VecInit(issue.io.uramIf.a.bits.port.map(_.bits.address))
  io.tileBytes := tile.io.data.asTypeOf(Vec(params.cM, Vec(params.cK, UInt(8.W))))
}

class ConvBTileWithMemIssueProbe(params: MatParams) extends Module {
  val producer = Module(new ConvBProducerTaskGen(params))
  val tile = Module(new MatTileRegisters(params, params.log2CountBTile, params.cN * params.cK))
  val issue = Module(new MatMemLoadTaskIssue(params, 1, params.log2CountBTile, 1))

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvBProducerTaskGenCmd(params)))
    val uramAReady = Input(Bool())
    val uramDValid = Input(Bool())
    val uramDId = Input(UInt(issue.io.uramIf.params.idWidth.W))
    val uramDData = Input(Vec(params.busChannel, UInt((params.channelWidth * 8).W)))
    val tileRe = Input(Bool())
    val tileRegId = Input(UInt(params.log2CountBTile.W))

    val uramAValid = Output(Bool())
    val uramAAddr = Output(Vec(params.busChannel, UInt(params.addrWidth.W)))
    val uramAId = Output(UInt(issue.io.uramIf.params.idWidth.W))
    val tileBytes = Output(Vec(params.cN, Vec(params.cK, UInt(8.W))))
  })

  producer.io.cmdIn <> io.cmdIn
  producer.io.ackIn := false.B
  producer.io.ackOut.ready := true.B
  producer.io.releaseIn := false.B

  tile.io.cmdIn <> producer.io.cmdOut
  issue.io.busRReq(0).valid := tile.io.busReq.valid
  tile.io.busReq.ready := issue.io.busRReq(0).ready
  issue.io.busRReq(0).bits.regId := tile.io.busReq.bits.regId
  issue.io.busRReq(0).bits.position := tile.io.busReq.bits.position
  issue.io.busRReq(0).bits.addr := tile.io.busReq.bits.addr
  issue.io.busRReq(0).bits.stride := tile.io.busReq.bits.stride
  issue.io.busRReq(0).bits.swizzle := tile.io.busReq.bits.swizzle
  issue.io.busRReq(0).bits.portMask := Fill(params.busChannel, 1.U(1.W))
  issue.io.busRReq(0).bits.byteMode := false.B
  issue.io.busRReq(0).bits.dataType := tile.io.busReq.bits.dataType
  issue.io.busRReq(0).bits.wideK := tile.io.busReq.bits.wideK
  issue.io.busRReq(0).bits.zeroPad := tile.io.busReq.bits.zeroPad
  issue.io.busRReq(0).bits.last := tile.io.busReq.bits.last
  tile.io.busResp := issue.io.busRResp(0)
  tile.io.re := io.tileRe
  tile.io.regId := io.tileRegId

  issue.io.uramIf.a.ready := io.uramAReady
  issue.io.uramIf.d.valid := io.uramDValid
  issue.io.uramIf.d.bits.id := io.uramDId
  issue.io.uramIf.d.bits.data.get := io.uramDData

  io.uramAValid := issue.io.uramIf.a.valid
  io.uramAId := issue.io.uramIf.a.bits.id
  io.uramAAddr := VecInit(issue.io.uramIf.a.bits.port.map(_.bits.address))
  io.tileBytes := tile.io.data.asTypeOf(Vec(params.cN, Vec(params.cK, UInt(8.W))))
}

class ConvTileLoadWithMemIssueSpec extends AnyFlatSpec with ChiselSim {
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

  private val bf16One = BigInt("3f80", 16)
  private val packedBf16ZeroBytes = Seq(0x00, 0x00, 0x00, 0x01)
  private val packedBf16OneBytes = Seq(0x00, 0x04, 0x00, 0x00)

  private def oneHotPortWord(activePort: Int, targetPort: Int, elemK: Int): BigInt = {
    val bytes = (0 until params.channelWidth).map { idx =>
      if (activePort == targetPort && idx == elemK * 2) (bf16One & 0xff).toInt
      else if (activePort == targetPort && idx == elemK * 2 + 1) ((bf16One >> 8) & 0xff).toInt
      else 0
    }
    BigInt(bytes.reverse.map(v => f"$v%02x").mkString, 16)
  }

  behavior of "Conv tile load with MatMemLoadTaskIssue"

  it should "keep the A onehot on the expected local slot through the real load-issue path" in {
    simulate(new ConvATileWithMemIssueProbe(params)) { dut =>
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
    simulate(new ConvBTileWithMemIssueProbe(params)) { dut =>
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
