/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: MatTop conv routing, command snapshot fields, and shared backend traffic after conv issue.
 * Notes: This probe partially reconstructs decode state; prefer direct taps or public effects for new cases.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}

class MatTopConvProbe(params: MatParams) extends Module {
  val inner = Module(new MatTop(params))

  val io = IO(new Bundle {
    val instReq = Flipped(Decoupled(new TensorInst))
    val instResp = Decoupled(new TensorResp)
    val sbComp = Decoupled(new ScoreboardComp())
    val finish = Output(Bool())
    val uramIfs = MixedVec(inner.io.uramIfs.map(_.cloneType))

    val routeConv = Output(Bool())
    val ownerIsConv = Output(Bool())
    val activeTaskValid = Output(Bool())
    val ctgenCmdFire = Output(Bool())
    val ctgenTaskCi = Output(UInt(params.MNKWidth.W))
    val ctgenABase = Output(UInt(params.addrWidth.W))
    val ctgenBBase = Output(UInt(params.addrWidth.W))
    val ctgenCBase = Output(UInt(params.addrWidth.W))
    val ctgenHoStride = Output(UInt(params.addrWidth.W))
    val ctgenWoStride = Output(UInt(params.addrWidth.W))
    val tgenCmdFire = Output(Bool())
    val exeLdAValid = Output(Bool())
    val exeLdBValid = Output(Bool())
    val ppCmdValid = Output(Bool())
    val ppCmdAddr = Output(UInt(params.addrWidth.W))
    val ppCmdStride = Output(UInt(params.addrWidth.W))
    val ppCmdClear = Output(Bool())
    val ppCmdLast = Output(Bool())
  })

  inner.io.instReq <> io.instReq
  inner.io.instResp <> io.instResp
  inner.io.sbComp <> io.sbComp
  inner.io.uramIfs <> io.uramIfs
  io.finish := inner.io.finish

  private val decodeMatTaskClass = io.instReq.bits.instWord(31, 29) === 0b001.U
  private val decodeTaskFunc3 = io.instReq.bits.instWord(14, 12)
  private val decodeMatTaskSplit = decodeMatTaskClass && (decodeTaskFunc3(2, 1) === 0b00.U)
  private val decodeConvTaskSplit = decodeMatTaskClass && (decodeTaskFunc3(2, 1) === 0b01.U)
  private val accepted = io.instReq.valid && io.instReq.ready

  private def tap[T <: Data](signal: T): T = BoringUtils.tapAndRead(signal)
  private val ctgenCmdValid = tap(inner.ctgen.cmdIn.valid)
  private val ctgenCmdReady = tap(inner.ctgen.cmdIn.ready)

  val activeTaskValid = RegInit(false.B)
  val ownerIsConv = RegInit(false.B)
  val convFire = accepted && decodeConvTaskSplit
  val matFire = accepted && decodeMatTaskSplit
  when(convFire) {
    activeTaskValid := true.B
    ownerIsConv := true.B
  }.elsewhen(matFire) {
    activeTaskValid := true.B
    ownerIsConv := false.B
  }.elsewhen(inner.io.finish) {
    activeTaskValid := false.B
  }

  io.routeConv := convFire || (activeTaskValid && ownerIsConv)
  io.ownerIsConv := Mux(convFire, true.B, ownerIsConv)
  io.activeTaskValid := convFire || matFire || activeTaskValid
  io.ctgenCmdFire := ctgenCmdValid && ctgenCmdReady && decodeConvTaskSplit
  io.ctgenTaskCi := tap(inner.ctgen.cmdIn.bits.taskCi)
  io.ctgenABase := tap(inner.ctgen.cmdIn.bits.aBaseAddr)(params.addrWidth - 1, 0)
  io.ctgenBBase := tap(inner.ctgen.cmdIn.bits.bBaseAddr)(params.addrWidth - 1, 0)
  io.ctgenCBase := tap(inner.ctgen.cmdIn.bits.cBaseAddr)(params.addrWidth - 1, 0)
  io.ctgenHoStride := tap(inner.ctgen.cmdIn.bits.hoStride)
  io.ctgenWoStride := tap(inner.ctgen.cmdIn.bits.woStride)
  io.tgenCmdFire := accepted && decodeMatTaskSplit
  io.exeLdAValid := tap(inner.exe.ldA.valid)
  io.exeLdBValid := tap(inner.exe.ldB.valid)
  io.ppCmdValid := tap(inner.pp.cmdIn.valid)
  io.ppCmdAddr := tap(inner.pp.cmdIn.bits.addr)
  io.ppCmdStride := tap(inner.pp.cmdIn.bits.stride)
  io.ppCmdClear := tap(inner.pp.cmdIn.bits.clear)
  io.ppCmdLast := tap(inner.pp.cmdIn.bits.last)
}

class MatTopConvSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 2,
    sK = 2,
    cM = 4,
    cN = 8,
    cK = 32,
    busChannel = 8,
    channelWidth = 32,
    tcsrBanks = 8
  )

  private def csrInstWord(bank: Int, subAddr: Int, isRead: Boolean = false, rd: Int = 0): BigInt = {
    (BigInt(0x2) << 23) | (BigInt(bank) << 18) | (BigInt(subAddr) << 13) |
      (BigInt(if (isRead) 1 else 0) << 12) | (BigInt(rd) << 7)
  }

  private def convTaskInstWord(bank: Int, mma: Boolean = false): BigInt = {
    (BigInt(0x1) << 29) | (BigInt(bank) << 25) |
      (BigInt(if (mma) 0x3 else 0x2) << 12)
  }

  private def initIO(dut: MatTopConvProbe): Unit = {
    dut.io.instReq.valid.poke(false.B)
    dut.io.instReq.bits.instWord.poke(0.U)
    dut.io.instReq.bits.rs1Data.poke(0.U)
    dut.io.instReq.bits.rs2Data.poke(0.U)
    dut.io.instReq.bits.rdData.poke(0.U)
    dut.io.instResp.ready.poke(true.B)
    dut.io.sbComp.ready.poke(true.B)
    dut.io.uramIfs.foreach { ch =>
      ch.a.ready.poke(true.B)
      ch.d.valid.poke(false.B)
      ch.d.bits.id.poke(0.U)
      ch.d.bits.data.foreach(_.foreach(_.poke(0.U)))
    }
  }

  private def sendInst(dut: MatTopConvProbe, instWord: BigInt, rs1: BigInt = 0, rs2: BigInt = 0, rd: BigInt = 0): Unit = {
    dut.io.instReq.valid.poke(true.B)
    dut.io.instReq.bits.instWord.poke(instWord.U)
    dut.io.instReq.bits.rs1Data.poke(rs1.U)
    dut.io.instReq.bits.rs2Data.poke(rs2.U)
    dut.io.instReq.bits.rdData.poke(rd.U)
    while (!dut.io.instReq.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
  }

  private def writeConvCsr(dut: MatTopConvProbe, bank: Int, subAddr: Int, data: BigInt): Unit = {
    sendInst(dut, csrInstWord(bank, subAddr), rd = data)
  }

  private def programConvBank(dut: MatTopConvProbe, bank: Int): Unit = {
    writeConvCsr(dut, bank, 0, 4)      // C / taskCi
    writeConvCsr(dut, bank, 1, 4)      // Wi
    writeConvCsr(dut, bank, 2, 4)      // Hi
    writeConvCsr(dut, bank, 3, 4)      // Wo
    writeConvCsr(dut, bank, 4, 1)      // Ho
    writeConvCsr(dut, bank, 5, 1)      // Wk
    writeConvCsr(dut, bank, 6, 1)      // Hk
    writeConvCsr(dut, bank, 7, 4)      // Co
    writeConvCsr(dut, bank, 8, 10)     // WiStride
    writeConvCsr(dut, bank, 9, 100)    // HiStride
    writeConvCsr(dut, bank, 10, 10000) // WkStride
    writeConvCsr(dut, bank, 11, 1000)  // HkStride
    writeConvCsr(dut, bank, 12, 100)   // CoStride
    writeConvCsr(dut, bank, 13, 20)    // WoStride
    writeConvCsr(dut, bank, 14, 1000)  // HoStride
    writeConvCsr(dut, bank, 15, 3)     // ASwizzle
    writeConvCsr(dut, bank, 16, 5)     // BSwizzle
    writeConvCsr(dut, bank, 17, 7)     // CSwizzle
    writeConvCsr(dut, bank, 18, 0)     // DataType = FP32 / non-BF16
    writeConvCsr(dut, bank, 24, 0)     // PadL
    writeConvCsr(dut, bank, 25, 0)     // PadU
    writeConvCsr(dut, bank, 26, 1)     // DilationW
    writeConvCsr(dut, bank, 27, 1)     // DilationH
    writeConvCsr(dut, bank, 28, 1)     // StrideW
    writeConvCsr(dut, bank, 29, 1)     // StrideH
    writeConvCsr(dut, bank, 30, 10)    // DilationW * WiStride
    writeConvCsr(dut, bank, 31, 100)   // DilationH * HiStride
  }

  behavior of "MatTop conv integration"

  it should "cover conv decode, command packing, and shared backend traffic" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopConvProbe(params)) { dut =>
      initIO(dut)
      def scenario(name: String)(body: => Unit): Unit = {
        dut.reset.poke(true.B)
        dut.clock.step(2)
        dut.reset.poke(false.B)
        initIO(dut)
        dut.clock.step(2)
        withClue(s"$name: ")(body)
      }

      scenario("MAT CSR writes do not misfire task generators") {
        dut.io.instReq.valid.poke(true.B)
        dut.io.instReq.bits.instWord.poke(csrInstWord(bank = 0, subAddr = 13).U)
        dut.io.instReq.bits.rs1Data.poke(0.U)
        dut.io.instReq.bits.rs2Data.poke(0.U)
        dut.io.instReq.bits.rdData.poke(20.U)

        while (!dut.io.instReq.ready.peek().litToBoolean) {
          dut.clock.step()
        }

        dut.io.ctgenCmdFire.expect(false.B)
        dut.io.tgenCmdFire.expect(false.B)
        dut.clock.step()
        dut.io.instReq.valid.poke(false.B)
      }

      scenario("func3=010 routes the shared backend to conv") {
      programConvBank(dut, bank = 0)

      dut.io.instReq.valid.poke(true.B)
      dut.io.instReq.bits.instWord.poke(convTaskInstWord(bank = 0).U)
      dut.io.instReq.bits.rs1Data.poke(16.U)
      dut.io.instReq.bits.rs2Data.poke(32.U)
      dut.io.instReq.bits.rdData.poke(100.U)

      while (!dut.io.instReq.ready.peek().litToBoolean) {
        dut.clock.step()
      }

      dut.io.ctgenCmdFire.expect(true.B)
      dut.io.tgenCmdFire.expect(false.B)
      dut.io.routeConv.expect(true.B)
      dut.io.ctgenABase.expect(16.U)
      dut.io.ctgenBBase.expect(32.U)
      dut.io.ctgenCBase.expect(100.U)
      dut.clock.step()
      dut.io.instReq.valid.poke(false.B)

      dut.io.ownerIsConv.expect(true.B)
      dut.io.activeTaskValid.expect(true.B)
      dut.io.routeConv.expect(true.B)
      }

      scenario("BF16 taskCi scales from elements to bytes") {
      programConvBank(dut, bank = 0)
      writeConvCsr(dut, bank = 0, subAddr = 0, data = 16) // C / taskCi elements
      writeConvCsr(dut, bank = 0, subAddr = 18, data = 2) // DataType = BF16 (0x02)

      dut.io.instReq.valid.poke(true.B)
      dut.io.instReq.bits.instWord.poke(convTaskInstWord(bank = 0).U)
      dut.io.instReq.bits.rs1Data.poke(16.U)
      dut.io.instReq.bits.rs2Data.poke(32.U)
      dut.io.instReq.bits.rdData.poke(100.U)
      while (!dut.io.instReq.ready.peek().litToBoolean) {
        dut.clock.step()
      }

      dut.io.ctgenCmdFire.expect(true.B)
      dut.io.ctgenTaskCi.expect(32.U)
      }

      scenario("host operands reach ctgen and the first pp command") {
      programConvBank(dut, bank = 0)
      sendInst(dut, convTaskInstWord(bank = 0), rs1 = 0, rs2 = 32, rd = 128)

      dut.io.ctgenABase.expect(0.U)
      dut.io.ctgenBBase.expect(32.U)
      dut.io.ctgenCBase.expect(128.U)
      dut.io.ctgenWoStride.expect(20.U)
      dut.io.ctgenHoStride.expect(1000.U)

      var sawPp = false
      for (_ <- 0 until 32) {
        if (!sawPp && dut.io.ppCmdValid.peek().litToBoolean) {
          dut.io.ppCmdAddr.expect(128.U)
          dut.io.ppCmdStride.expect(20.U)
          dut.io.ppCmdClear.expect(true.B)
          sawPp = true
        }
        dut.clock.step()
      }
      assert(sawPp, "conv issue should eventually produce the first pp command")
      }

      scenario("conv drives ldA ldB and pp onto the shared backend") {
      programConvBank(dut, bank = 0)
      sendInst(dut, convTaskInstWord(bank = 0), rs1 = 0, rs2 = 32, rd = 128)

      var sawLdA = false
      var sawLdB = false
      var sawPp = false
      for (_ <- 0 until 32) {
        sawLdA ||= dut.io.exeLdAValid.peek().litToBoolean
        sawLdB ||= dut.io.exeLdBValid.peek().litToBoolean
        sawPp ||= dut.io.ppCmdValid.peek().litToBoolean
        dut.clock.step()
      }

      assert(sawLdA, "conv issue should eventually drive exe.ldA")
      assert(sawLdB, "conv issue should eventually drive exe.ldB")
      assert(sawPp, "conv issue should eventually drive pp.cmdIn")
      }
    }
  }
}
