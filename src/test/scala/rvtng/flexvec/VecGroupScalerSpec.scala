package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecGroupScalerSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecGroupScaler"

  private val params = VecParams(
    maxInstCount = 16,
    maxInflightBlock = 2,
    maxThreadCount = 4,
    maxVecGroup = 1,
    maxVecSubCore = 4
  )

  private def clearInputs(dut: VecGroupScaler): Unit = {
    dut.io.req.valid.poke(false.B)
    dut.io.req.bits.poke(0.U.asTypeOf(new VecGroupScalarIssueReq(params)))
    dut.io.resp.ready.poke(true.B)
    dut.io.readReq.valid.poke(false.B)
    dut.io.readReq.bits.poke(0.U.asTypeOf(new VecGroupScalarReadReq(params)))
    dut.io.writeReq.valid.poke(false.B)
    dut.io.writeReq.bits.poke(0.U.asTypeOf(new VecGroupScalarWriteReq(params)))
    dut.io.clear.valid.poke(false.B)
    dut.io.clear.bits.poke(0.U)
  }

  private def writeScalar(dut: VecGroupScaler, addr: Int, data: BigInt, thread: Int = 0): Unit = {
    dut.io.writeReq.valid.poke(true.B)
    dut.io.writeReq.bits.threadId.poke(thread.U)
    dut.io.writeReq.bits.addr.poke(addr.U)
    dut.io.writeReq.bits.data.poke(data.U)
    dut.clock.step()
    dut.io.writeReq.valid.poke(false.B)
  }

  private def readScalar(dut: VecGroupScaler, addr: Int, thread: Int = 0): BigInt = {
    dut.io.readReq.valid.poke(true.B)
    dut.io.readReq.bits.threadId.poke(thread.U)
    dut.io.readReq.bits.addr.poke(addr.U)
    dut.io.readReq.bits.secondValid.poke(false.B)
    dut.io.readReq.bits.secondAddr.poke(0.U)
    dut.clock.step()
    dut.io.readReq.valid.poke(false.B)
    dut.io.readResp.valid.expect(true.B)
    dut.io.readResp.bits.data.peek().litValue
  }

  it should "return two vector metadata operands from one auxiliary read" in {
    simulate(new VecGroupScaler(params)) { dut =>
      clearInputs(dut)
      val value = BigInt("12345678", 16)
      val mask = BigInt("a55aa55aa55aa55a", 16)
      writeScalar(dut, addr = 3, data = value, thread = 2)
      writeScalar(dut, addr = 6, data = mask, thread = 2)

      dut.io.readReq.valid.poke(true.B)
      dut.io.readReq.bits.threadId.poke(2.U)
      dut.io.readReq.bits.addr.poke(3.U)
      dut.io.readReq.bits.secondValid.poke(true.B)
      dut.io.readReq.bits.secondAddr.poke(6.U)
      dut.clock.step()
      dut.io.readReq.valid.poke(false.B)

      dut.io.readResp.valid.expect(true.B)
      dut.io.readResp.bits.data.expect(value.U)
      dut.io.readResp.bits.secondData.expect(mask.U)
    }
  }

  private def issue(
      dut: VecGroupScaler,
      op: UInt,
      dst: Int = 0,
      src1: Int = 0,
      src2: Int = 0,
      lut: Int = 0,
      offset: Int = 0,
      pc: Int = 0,
      instCount: Int = 8,
      coord: Int = 0,
      iterValue: BigInt = 0,
      writeImmediate: Boolean = false,
      immediate: BigInt = 0,
      thread: Int = 0): Unit = {
    dut.io.req.valid.poke(true.B)
    dut.io.req.bits.poke(0.U.asTypeOf(new VecGroupScalarIssueReq(params)))
    dut.io.req.bits.threadId.poke(thread.U)
    dut.io.req.bits.pc.poke(pc.U)
    dut.io.req.bits.instCount.poke(instCount.U)
    dut.io.req.bits.op.poke(op)
    dut.io.req.bits.dstAddr.poke(dst.U)
    dut.io.req.bits.src1Addr.poke(src1.U)
    dut.io.req.bits.src2Addr.poke(src2.U)
    dut.io.req.bits.logicLut.poke(lut.U)
    dut.io.req.bits.branchOffset.poke((offset & 0xff).U)
    dut.io.req.bits.coord.poke(coord.U)
    dut.io.req.bits.iterValue.poke(iterValue.U)
    dut.io.req.bits.writeImmediate.poke(writeImmediate.B)
    dut.io.req.bits.immediate.poke(immediate.U)
    dut.io.req.ready.expect(true.B)
    dut.clock.step()
    dut.io.req.valid.poke(false.B)
  }

  private def expectCompletion(
      dut: VecGroupScaler,
      thread: Int = 0,
      taken: Boolean = false,
      exit: Boolean = false,
      target: Int = 0): Unit = {
    // The accepted request occupies stage 0, then stage 1, before reaching the output stage.
    dut.io.resp.valid.expect(false.B)
    dut.clock.step()
    dut.io.resp.valid.expect(false.B)
    dut.clock.step()
    expectResponse(dut, thread, taken, exit, target)
    dut.clock.step()
  }

  private def expectResponse(
      dut: VecGroupScaler,
      thread: Int,
      taken: Boolean = false,
      exit: Boolean = false,
      target: Int = 0): Unit = {
    dut.io.resp.valid.expect(true.B)
    dut.io.resp.bits.threadId.expect(thread.U)
    dut.io.resp.bits.branchTaken.expect(taken.B)
    dut.io.resp.bits.branchExit.expect(exit.B)
    if (taken) dut.io.resp.bits.branchTarget.expect(target.U)
  }

  it should "three-stage scalar arithmetic, hardware iterator, and full-width predicate operations" in {
    simulate(new VecGroupScaler(params)) { dut =>
      clearInputs(dut)

      writeScalar(dut, addr = 1, data = BigInt("80000001", 16))
      writeScalar(dut, addr = 2, data = 1)
      issue(dut, VecGroupScalarOp.add, dst = 3, src1 = 1, src2 = 2)
      expectCompletion(dut)
      assert(readScalar(dut, 3) == BigInt("80000002", 16))

      issue(dut, VecGroupScalarOp.rol, dst = 4, src1 = 1, src2 = 2)
      expectCompletion(dut)
      assert(readScalar(dut, 4) == 3)

      val predicateA = BigInt("f0f00000f0f00000", 16)
      val predicateB = BigInt("aaaa5555aaaa5555", 16)
      writeScalar(dut, addr = 1, data = predicateA)
      writeScalar(dut, addr = 2, data = predicateB)
      issue(dut, VecGroupScalarOp.bitwise, dst = 5, src1 = 1, src2 = 2, lut = 0x6)
      expectCompletion(dut)
      assert(readScalar(dut, 5) == (predicateA ^ predicateB))

      issue(dut, VecGroupScalarOp.getDim, dst = 6, coord = 0x12345)
      expectCompletion(dut)
      assert(readScalar(dut, 6) == 0x12345)

      val iteratorValue = BigInt("100010", 16) + 3 * 7 + 5 * 11
      issue(dut, VecGroupScalarOp.getV, dst = 7, iterValue = iteratorValue)
      expectCompletion(dut)
      assert(readScalar(dut, 7) == iteratorValue)

      val immediate = BigInt("1234567889abcdef", 16)
      issue(dut, VecGroupScalarOp.invalid, dst = 0,
        writeImmediate = true, immediate = immediate)
      expectCompletion(dut)
      assert(readScalar(dut, 0) == immediate)

      dut.io.clear.valid.poke(true.B)
      dut.io.clear.bits.poke(0.U)
      dut.clock.step()
      dut.io.clear.valid.poke(false.B)
      assert(readScalar(dut, 7) == 0, "a reused thread must observe a fresh scalar context")
    }
  }

  it should "preserve consecutive mixed requests under output backpressure" in {
    simulate(new VecGroupScaler(params)) { dut =>
      clearInputs(dut)

      writeScalar(dut, addr = 1, data = 5, thread = 0)
      writeScalar(dut, addr = 2, data = 7, thread = 0)
      writeScalar(dut, addr = 1, data = 5, thread = 2)
      writeScalar(dut, addr = 2, data = 4, thread = 2)

      dut.io.resp.ready.poke(false.B)
      issue(dut, VecGroupScalarOp.add,
        dst = 3, src1 = 1, src2 = 2, thread = 0)
      val iteratorValue = 100 + 3 * 7 + 5 * 11
      issue(dut, VecGroupScalarOp.getV,
        dst = 4, iterValue = iteratorValue, thread = 1)
      issue(dut, VecGroupScalarOp.bge,
        src1 = 1, src2 = 2, offset = 10, pc = 1, instCount = 8, thread = 2)

      dut.io.req.ready.expect(false.B)
      expectResponse(dut, thread = 0)
      assert(readScalar(dut, addr = 3, thread = 0) == 0,
        "a stalled response must not write its scalar destination")
      for (_ <- 0 until 2) {
        expectResponse(dut, thread = 0)
        dut.clock.step()
      }

      dut.io.resp.ready.poke(true.B)
      dut.io.req.ready.expect(true.B)
      expectResponse(dut, thread = 0)
      dut.clock.step()
      expectResponse(dut, thread = 1)
      dut.clock.step()
      expectResponse(dut, thread = 2, exit = true)
      dut.clock.step()
      dut.io.resp.valid.expect(false.B)

      assert(readScalar(dut, addr = 3, thread = 0) == 12)
      assert(readScalar(dut, addr = 4, thread = 1) == iteratorValue)
    }
  }

  it should "handle all branch predicates and full-capacity target bounds" in {
    simulate(new VecGroupScaler(params)) { dut =>
      clearInputs(dut)
      writeScalar(dut, addr = 1, data = 7)
      writeScalar(dut, addr = 2, data = 7)

      issue(dut, VecGroupScalarOp.beq, src1 = 1, src2 = 2,
        offset = -15, pc = 15, instCount = params.maxInstCount)
      expectCompletion(dut, taken = true, target = 0)

      issue(dut, VecGroupScalarOp.bne, src1 = 1, src2 = 2,
        offset = 1, pc = 3, instCount = params.maxInstCount)
      expectCompletion(dut, taken = false)

      writeScalar(dut, addr = 1, data = BigInt("ffffffff", 16))
      writeScalar(dut, addr = 2, data = 1)
      issue(dut, VecGroupScalarOp.blt, src1 = 1, src2 = 2,
        offset = 2, pc = 3, instCount = params.maxInstCount)
      expectCompletion(dut, taken = true, target = 5)

      issue(dut, VecGroupScalarOp.bge, src1 = 2, src2 = 1,
        offset = 2, pc = 3, instCount = params.maxInstCount)
      expectCompletion(dut, taken = true, target = 5)

      issue(dut, VecGroupScalarOp.bne, src1 = 1, src2 = 2,
        offset = -5, pc = 0, instCount = params.maxInstCount)
      expectCompletion(dut, taken = false, exit = true)
    }
  }
}
