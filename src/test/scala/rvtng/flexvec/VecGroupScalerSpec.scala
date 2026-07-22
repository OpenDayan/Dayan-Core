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

  private def scalarRaw(sd: Int, func8: Int, s2: Int, func2: Int, s1: Int): BigInt =
    BigInt(0x3e) << 26 |
      BigInt(sd & 0x7) << 23 |
      BigInt(func8 & 0xff) << 15 |
      BigInt(s2 & 0x7) << 12 |
      BigInt(func2 & 0x3) << 10 |
      BigInt(s1 & 0x7) << 7

  private def branchRaw(func3: Int, offset: Int, s2: Int, func2: Int, s1: Int): BigInt =
    BigInt(0x3f) << 26 |
      BigInt(func3 & 0x7) << 23 |
      BigInt(offset & 0xff) << 15 |
      BigInt(s2 & 0x7) << 12 |
      BigInt(func2 & 0x3) << 10 |
      BigInt(s1 & 0x7) << 7

  private def clearInputs(dut: VecGroupScaler): Unit = {
    dut.io.req.valid.poke(false.B)
    dut.io.req.bits.poke(0.U.asTypeOf(new VecGroupScalarIssueReq(params)))
    dut.io.resp.ready.poke(true.B)
  }

  private def issue(dut: VecGroupScaler, raw: BigInt, thread: Int = 0, d2: Int = 0, d3: Int = 0, pc: Int = 0): Unit = {
    dut.io.req.valid.poke(true.B)
    dut.io.req.bits.poke(0.U.asTypeOf(new VecGroupScalarIssueReq(params)))
    dut.io.req.bits.threadId.poke(thread.U)
    dut.io.req.bits.pc.poke(pc.U)
    dut.io.req.bits.inst.raw.poke(raw.U)
    dut.io.req.bits.task.instCount.poke(8.U)
    dut.io.req.bits.task.coord.d2.poke(d2.U)
    dut.io.req.bits.task.coord.d3.poke(d3.U)
    dut.io.req.ready.expect(true.B)
    dut.clock.step()
    dut.io.req.valid.poke(false.B)
  }

  private def waitScalarWrite(dut: VecGroupScaler): Unit = {
    dut.io.resp.valid.expect(false.B)
    dut.clock.step()
    dut.io.resp.valid.expect(false.B)
    dut.clock.step()
  }

  private def expectBranchResp(dut: VecGroupScaler, thread: Int, taken: Boolean, target: Int): Unit = {
    dut.io.resp.valid.expect(true.B)
    dut.io.resp.bits.threadId.expect(thread.U)
    dut.io.resp.bits.branchTaken.expect(taken.B)
    dut.io.resp.bits.branchTarget.expect(target.U)
  }

  private def stepToBranchResp(dut: VecGroupScaler): Unit = {
    dut.io.resp.valid.expect(false.B)
    dut.clock.step()
  }

  it should "execute pipelined two-cycle scalar writes and return responses only for branches" in {
    simulate(new VecGroupScaler(params)) { dut =>
      clearInputs(dut)

      issue(dut, scalarRaw(sd = 1, func8 = 0x10, s2 = 0, func2 = 0, s1 = 0), d2 = 7)
      issue(dut, scalarRaw(sd = 1, func8 = 0x10, s2 = 0, func2 = 0, s1 = 0), thread = 1, d2 = 11)
      waitScalarWrite(dut)

      issue(dut, scalarRaw(sd = 2, func8 = 0x10, s2 = 0, func2 = 1, s1 = 0), d3 = 5)
      waitScalarWrite(dut)

      issue(dut, scalarRaw(sd = 3, func8 = 0x00, s2 = 2, func2 = 0, s1 = 1))
      waitScalarWrite(dut)

      issue(dut, scalarRaw(sd = 4, func8 = 0x10, s2 = 0, func2 = 0, s1 = 0), d2 = 12)
      waitScalarWrite(dut)

      issue(dut, branchRaw(func3 = 0, offset = 2, s2 = 4, func2 = 0, s1 = 3), pc = 3)
      stepToBranchResp(dut)
      expectBranchResp(dut, thread = 0, taken = true, target = 5)
      dut.clock.step()

      issue(dut, scalarRaw(sd = 5, func8 = 0x02, s2 = 2, func2 = 0, s1 = 1))
      waitScalarWrite(dut)

      issue(dut, scalarRaw(sd = 6, func8 = 0x10, s2 = 0, func2 = 0, s1 = 0), d2 = 35)
      waitScalarWrite(dut)

      issue(dut, branchRaw(func3 = 0, offset = 2, s2 = 6, func2 = 0, s1 = 5), pc = 4)
      stepToBranchResp(dut)
      expectBranchResp(dut, thread = 0, taken = true, target = 6)
    }
  }
}
