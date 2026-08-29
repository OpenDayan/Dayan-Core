package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.utils.{Context, RVTIntPlacer}

class VecInstDispatchSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecInstDispatch"

  private val params = VecParams(
    maxInstCount = 16,
    maxThreadCount = 4,
    maxVecGroup = 1,
    maxVecSubCore = 4
  )

  private def vecInst(tag: Int): BigInt =
    BigInt(1) << 27 | BigInt(tag & 0x1f) << 7 | 0x0b

  private def tcsrInst(addr: Int, read: Boolean, rd: Int = 1): BigInt =
    BigInt(3) << 23 |
      BigInt(addr) << 13 |
      BigInt(if (read) 1 else 0) << 12 |
      BigInt(rd & 0x1f) << 7 |
      0x0b

  private def contextInst(read: Boolean, rd: Int = 1): BigInt =
    BigInt(Context.address) << 13 |
      BigInt(if (read) 1 else 0) << 12 |
      BigInt(rd & 0x1f) << 7 |
      0x0b

  private def contextWord(vecBase: Int, vecCount: Int = 1): BigInt = {
    def tMap(count: Int, base: Int): BigInt = BigInt(count) | (BigInt(base) << 4)

    BigInt(48) << 8 |
      tMap(count = 8, base = 0) << 16 |
      tMap(count = 8, base = 0) << 26 |
      tMap(count = vecCount, base = vecBase) << 36 |
      tMap(count = 8, base = 0) << 46
  }

  private def vforkPayload(epi0End: Int, dynamic: Boolean = false): BigInt =
    BigInt(if (dynamic) 1 else 0) << 40 | BigInt(epi0End & 0xff) << 32

  private def clearInputs(dut: VecInstDispatch): Unit = {
    dut.io.instReq.valid.poke(false.B)
    dut.io.instReq.bits.instWord.poke(0.U)
    dut.io.instReq.bits.rdData.poke(0.U)
    dut.io.instReq.bits.rs1Data.poke(0.U)
    dut.io.instReq.bits.rs2Data.poke(0.U)
    dut.io.instQEnq.ready.poke(true.B)
    dut.io.vForkReq.ready.poke(true.B)
    dut.io.vForkCommit.valid.poke(false.B)
    dut.io.vForkCommit.bits.poke(0.U)
    dut.io.instResp.ready.poke(true.B)
  }

  private def enqueue(dut: VecInstDispatch, raw: BigInt, rdData: BigInt = 0): Unit = {
    dut.io.instReq.valid.poke(true.B)
    dut.io.instReq.bits.instWord.poke(raw.U)
    dut.io.instReq.bits.rdData.poke(rdData.U)
    dut.io.instReq.ready.expect(true.B)
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
  }

  private def acceptVec(dut: VecInstDispatch, raw: BigInt, rdData: BigInt): Unit = {
    dut.io.instQEnq.valid.expect(true.B)
    dut.io.instQEnq.bits.inst.expect(raw.U)
    dut.io.instQEnq.bits.data.expect(rdData.U)
    dut.clock.step()
  }

  private def executeWrite(dut: VecInstDispatch, raw: BigInt, data: BigInt): Unit = {
    enqueue(dut, raw, data)
    dut.clock.step()
  }

  private def executeRead(dut: VecInstDispatch, raw: BigInt): BigInt = {
    enqueue(dut, raw)
    dut.clock.step()
    dut.io.instResp.valid.expect(true.B)
    val data = dut.io.instResp.bits.data.peek().litValue
    dut.clock.step()
    data
  }

  it should "enqueue vector instructions, issue vFork, and reclaim committed slots" in {
    simulate(new VecInstDispatch(params)) { dut =>
      clearInputs(dut)

      enqueue(dut, vecInst(1), 0x1111)
      acceptVec(dut, vecInst(1), 0x1111)
      enqueue(dut, vecInst(2), 0x2222)
      acceptVec(dut, vecInst(2), 0x2222)

      enqueue(dut, tcsrInst(addr = 0, read = false), vforkPayload(epi0End = 2))
      dut.io.vForkReq.valid.expect(true.B)
      dut.io.vForkReq.bits.startSlot.expect(0.U)
      dut.io.vForkReq.bits.instCount.expect(2.U)
      dut.io.vForkReq.bits.cmd.raw.expect(vforkPayload(epi0End = 2).U)
      dut.clock.step()

      dut.io.vForkCommit.valid.poke(true.B)
      dut.io.vForkCommit.bits.poke(2.U)
      dut.clock.step()
      dut.io.vForkCommit.valid.poke(false.B)

      enqueue(dut, tcsrInst(addr = 0, read = true, rd = 5))
      dut.clock.step()
      dut.io.instResp.valid.expect(true.B)
      dut.io.instResp.bits.rd.expect(5.U)
      dut.io.instResp.bits.data.expect(params.maxInstCount.U)
    }
  }

  it should "backpressure vFork when inflight block tracking is full" in {
    val oneInflight = params.copy(maxInflightBlock = 1)

    simulate(new VecInstDispatch(oneInflight)) { dut =>
      clearInputs(dut)

      enqueue(dut, vecInst(1), 0x1111)
      acceptVec(dut, vecInst(1), 0x1111)
      enqueue(dut, tcsrInst(addr = 0, read = false), vforkPayload(epi0End = 1))
      dut.io.vForkReq.valid.expect(true.B)
      dut.clock.step()

      enqueue(dut, vecInst(2), 0x2222)
      acceptVec(dut, vecInst(2), 0x2222)
      enqueue(dut, tcsrInst(addr = 0, read = false), vforkPayload(epi0End = 1))
      dut.io.vForkReq.valid.expect(false.B)

      dut.io.vForkCommit.valid.poke(true.B)
      dut.io.vForkCommit.bits.poke(1.U)
      dut.clock.step()
      dut.io.vForkCommit.valid.poke(false.B)

      dut.io.vForkReq.valid.expect(true.B)
      dut.io.vForkReq.bits.startSlot.expect(1.U)
      dut.io.vForkReq.bits.instCount.expect(1.U)
    }
  }

  it should "read pending unforked instruction count from sync tcsr" in {
    simulate(new VecInstDispatch(params)) { dut =>
      clearInputs(dut)

      enqueue(dut, vecInst(1), 0x1111)
      acceptVec(dut, vecInst(1), 0x1111)

      enqueue(dut, tcsrInst(addr = 1, read = true, rd = 6))
      dut.clock.step()
      dut.io.instResp.valid.expect(true.B)
      dut.io.instResp.bits.rd.expect(6.U)
      dut.io.instResp.bits.data.expect(1.U)
    }
  }

  it should "register and discard illegal local decode requests" in {
    simulate({
      val dut = new VecInstDispatch(params)
      assert(RVTIntPlacer.placed.contains("flexvec_decode_error"))
      dut
    }) { dut =>
      clearInputs(dut)

      val illegalInstruction = (BigInt(15) << 23) | 0x0b
      enqueue(dut, illegalInstruction)

      dut.io.instQEnq.valid.expect(false.B)
      dut.io.vForkReq.valid.expect(false.B)
      dut.io.sbReq.valid.expect(false.B)
      dut.io.instResp.valid.expect(false.B)

      dut.clock.step()
    }
  }

  it should "select four physical TCSR banks with the VEC TMap" in {
    simulate(new VecInstDispatch(params)) { dut =>
      clearInputs(dut)

      dut.io.context.uramRange.lo.expect(0.U)
      dut.io.context.uramRange.hi.expect(48.U)
      dut.io.context.lsuTMap.tcsrCnt.expect(8.U)
      dut.io.context.matTMap.tcsrCnt.expect(8.U)
      dut.io.context.vecTMap.tcsrCnt.expect(1.U)
      dut.io.context.vecTMap.tcsrBase.expect(0.U)
      dut.io.context.macroTMap.tcsrCnt.expect(8.U)

      for (bank <- 0 until FlexVecTCSR.bankCount) {
        executeWrite(dut, contextInst(read = false), contextWord(vecBase = bank))
        executeWrite(dut, tcsrInst(addr = 2, read = false), 0x100 + bank)
      }

      for (bank <- 0 until FlexVecTCSR.bankCount) {
        executeWrite(dut, contextInst(read = false), contextWord(vecBase = bank))
        assert(executeRead(dut, tcsrInst(addr = 2, read = true, rd = bank + 1)) == 0x100 + bank)
      }

      executeWrite(dut, contextInst(read = false), contextWord(vecBase = 2))
      enqueue(dut, vecInst(1), 0x1111)
      acceptVec(dut, vecInst(1), 0x1111)
      enqueue(dut, tcsrInst(addr = 0, read = false), vforkPayload(epi0End = 1))
      dut.io.vForkReq.valid.expect(true.B)
      dut.io.vForkReq.bits.csr.dim0.expect(0x102.U)
    }
  }

  it should "ignore TCFGCNT for its single logical TCSR window" in {
    simulate(new VecInstDispatch(params)) { dut =>
      clearInputs(dut)

      executeWrite(dut, contextInst(read = false), contextWord(vecBase = 2, vecCount = 0))
      executeWrite(dut, tcsrInst(addr = 2, read = false), 0x123)
      assert(executeRead(dut, tcsrInst(addr = 2, read = true)) == 0x123)
    }
  }

  it should "reset and snapshot one URAM channel stride per iterator selector" in {
    simulate(new VecInstDispatch(params)) { dut =>
      clearInputs(dut)

      for (sel <- 0 until 4) {
        assert(executeRead(dut, tcsrInst(addr = 65 + sel, read = true)) == 32)
      }

      executeWrite(dut, tcsrInst(addr = 67, read = false), 512)
      enqueue(dut, vecInst(1), 0x1111)
      acceptVec(dut, vecInst(1), 0x1111)
      enqueue(dut, tcsrInst(addr = 0, read = false), vforkPayload(epi0End = 1))
      dut.io.vForkReq.valid.expect(true.B)
      dut.io.vForkReq.bits.csr.uramChannelStride(0).expect(32.U)
      dut.io.vForkReq.bits.csr.uramChannelStride(1).expect(32.U)
      dut.io.vForkReq.bits.csr.uramChannelStride(2).expect(512.U)
      dut.io.vForkReq.bits.csr.uramChannelStride(3).expect(32.U)
    }
  }

  it should "treat Context as write-only without producing a local response" in {
    simulate(new VecInstDispatch(params)) { dut =>
      clearInputs(dut)

      executeWrite(dut, contextInst(read = false), contextWord(vecBase = 2))
      dut.io.context.vecTMap.tcsrBase.expect(2.U)

      enqueue(dut, contextInst(read = true, rd = 7))
      for (_ <- 0 until 4) {
        dut.io.instResp.valid.expect(false.B)
        dut.io.instQEnq.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.context.vecTMap.tcsrBase.expect(2.U)
    }
  }
}
