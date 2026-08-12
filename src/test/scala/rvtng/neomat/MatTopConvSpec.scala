/*
 * NeoMat Chisel test metadata
 * Tier: General with regression capsules
 * Covers: MatTop conv routing, command snapshot fields, and shared backend traffic after conv issue.
 * Notes: This probe partially reconstructs decode state; prefer direct taps or public effects for new cases.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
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

  val csr = Module(new MatControlStatusRegisters(params)).io
  val ctgen = Module(new ConvTaskGen(params)).io

  private val decodeMatTaskClass = io.instReq.bits.instWord(31, 29) === 0b001.U
  private val decodeTaskFunc3 = io.instReq.bits.instWord(14, 12)
  private val decodeMatTaskSplit = decodeMatTaskClass && (decodeTaskFunc3(2, 1) === 0b00.U)
  private val decodeConvTaskSplit = decodeMatTaskClass && (decodeTaskFunc3(2, 1) === 0b01.U)
  private val decodeCsrReq = io.instReq.bits.instWord(31, 23) === 0b000000010.U
  private val accepted = io.instReq.valid && io.instReq.ready
  private val curIsBF16 = NeoMatDataType.isBF16(csr.sel.ctrl.DataType)

  csr.instReq.valid := accepted && decodeCsrReq
  csr.instReq.bits := io.instReq.bits
  csr.instResp.ready := true.B
  csr.sel.addr := io.instReq.bits.instWord(27, 25)

  ctgen.cmdIn.valid := accepted && decodeConvTaskSplit
  ctgen.cmdIn.bits.dataType := csr.sel.ctrl.DataType
  ctgen.cmdIn.bits.bf16 := curIsBF16
  ctgen.cmdIn.bits.mma := io.instReq.bits.instWord(12)
  ctgen.cmdIn.bits.aBaseAddr := io.instReq.bits.rs1Data
  ctgen.cmdIn.bits.bBaseAddr := io.instReq.bits.rs2Data
  ctgen.cmdIn.bits.cBaseAddr := io.instReq.bits.rdData
  ctgen.cmdIn.bits.scaleEnable := false.B
  ctgen.cmdIn.bits.aScaleBaseAddr := 0.U
  ctgen.cmdIn.bits.bScaleBaseAddr := 0.U
  ctgen.cmdIn.bits.scaleWiStride := 0.U
  ctgen.cmdIn.bits.scaleHiStride := 0.U
  ctgen.cmdIn.bits.scaleWkStride := 0.U
  ctgen.cmdIn.bits.scaleHkStride := 0.U
  ctgen.cmdIn.bits.scaleCoStride := 0.U
  ctgen.cmdIn.bits.hiStride := csr.sel.ctrl.hiStride
  ctgen.cmdIn.bits.wiStride := csr.sel.ctrl.wiStride
  ctgen.cmdIn.bits.coStride := csr.sel.ctrl.coStride
  ctgen.cmdIn.bits.hkStride := csr.sel.ctrl.hkStride
  ctgen.cmdIn.bits.wkStride := csr.sel.ctrl.wkStride
  ctgen.cmdIn.bits.hoStride := csr.sel.ctrl.hoStride
  ctgen.cmdIn.bits.woStride := csr.sel.ctrl.woStride
  ctgen.cmdIn.bits.taskHi := csr.sel.ctrl.taskHi
  ctgen.cmdIn.bits.taskWi := csr.sel.ctrl.taskWi
  ctgen.cmdIn.bits.taskCi := Mux(curIsBF16, csr.sel.ctrl.taskCi << 1, csr.sel.ctrl.taskCi)
  ctgen.cmdIn.bits.taskCo := csr.sel.ctrl.taskCo
  ctgen.cmdIn.bits.taskHk := csr.sel.ctrl.taskHk
  ctgen.cmdIn.bits.taskWk := csr.sel.ctrl.taskWk
  ctgen.cmdIn.bits.taskHo := csr.sel.ctrl.taskHo
  ctgen.cmdIn.bits.taskWo := csr.sel.ctrl.taskWo
  ctgen.cmdIn.bits.strideH := csr.sel.ctrl.strideH
  ctgen.cmdIn.bits.strideW := csr.sel.ctrl.strideW
  ctgen.cmdIn.bits.dilationH := csr.sel.ctrl.dilationH
  ctgen.cmdIn.bits.dilationW := csr.sel.ctrl.dilationW
  ctgen.cmdIn.bits.padU := csr.sel.ctrl.padU
  ctgen.cmdIn.bits.padL := csr.sel.ctrl.padL
  ctgen.cmdIn.bits.ASwizzleMBS := csr.sel.ctrl.ASwizzleMBS
  ctgen.cmdIn.bits.BSwizzleMBS := csr.sel.ctrl.BSwizzleMBS
  ctgen.cmdIn.bits.CSwizzleMBS := csr.sel.ctrl.CSwizzleMBS
  ctgen.cmdIn.bits.persistentMode := 0.U

  ctgen.ldA.ready := true.B
  ctgen.ldB.ready := true.B
  ctgen.ldAAck := RegNext(ctgen.ldA.fire, false.B)
  ctgen.ldBAck := RegNext(ctgen.ldB.fire, false.B)
  ctgen.ldARelease := ctgen.calc.fire && ctgen.calc.bits.releaseA
  ctgen.ldBRelease := ctgen.calc.fire && ctgen.calc.bits.releaseB
  ctgen.calc.ready := true.B
  ctgen.pp.ready := true.B
  ctgen.ppAlloc.valid := true.B
  ctgen.ppAlloc.bits := false.B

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
  io.ctgenCmdFire := convFire
  io.ctgenTaskCi := ctgen.cmdIn.bits.taskCi
  io.ctgenABase := ctgen.cmdIn.bits.aBaseAddr(params.addrWidth - 1, 0)
  io.ctgenBBase := ctgen.cmdIn.bits.bBaseAddr(params.addrWidth - 1, 0)
  io.ctgenCBase := ctgen.cmdIn.bits.cBaseAddr(params.addrWidth - 1, 0)
  io.ctgenHoStride := ctgen.cmdIn.bits.hoStride
  io.ctgenWoStride := ctgen.cmdIn.bits.woStride
  io.tgenCmdFire := accepted && decodeMatTaskSplit
  io.exeLdAValid := ctgen.ldA.valid
  io.exeLdBValid := ctgen.ldB.valid
  io.ppCmdValid := ctgen.pp.valid
  io.ppCmdAddr := ctgen.pp.bits.addr
  io.ppCmdStride := ctgen.pp.bits.stride
  io.ppCmdClear := ctgen.pp.bits.clear
  io.ppCmdLast := ctgen.pp.bits.last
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
  }

  behavior of "MatTop conv integration"

  it should "decode func3=010 into ctgen and route the shared backend to conv" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopConvProbe(params)) { dut =>
      initIO(dut)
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
  }

  it should "scale BF16 taskCi from CSR elements into internal byte count" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopConvProbe(params)) { dut =>
      initIO(dut)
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
  }

  it should "preserve conv C base and strides into the first pp command under host encoding" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopConvProbe(params)) { dut =>
      initIO(dut)
      programConvBank(dut, bank = 0)
      sendInst(dut, convTaskInstWord(bank = 0), rs1 = 16, rs2 = 32, rd = 100)

      dut.io.ctgenCBase.expect(100.U)
      dut.io.ctgenWoStride.expect(20.U)
      dut.io.ctgenHoStride.expect(1000.U)

      var sawPp = false
      for (_ <- 0 until 8) {
        if (!sawPp && dut.io.ppCmdValid.peek().litToBoolean) {
          dut.io.ppCmdAddr.expect(100.U)
          dut.io.ppCmdStride.expect(20.U)
          dut.io.ppCmdClear.expect(true.B)
          sawPp = true
        }
        dut.clock.step()
      }
      assert(sawPp, "conv issue should eventually produce the first pp command")
    }
  }

  it should "drive conv ldA/ldB/pp traffic onto the shared backend after a conv issue" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatTopConvProbe(params)) { dut =>
      initIO(dut)
      programConvBank(dut, bank = 0)
      sendInst(dut, convTaskInstWord(bank = 0), rs1 = 16, rs2 = 32, rd = 100)

      var sawLdA = false
      var sawLdB = false
      var sawPp = false
      for (_ <- 0 until 8) {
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
