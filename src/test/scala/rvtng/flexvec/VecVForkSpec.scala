package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecVForkSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecVFork"

  private val params = VecParams(
    maxInstCount = 16,
    maxInflightBlock = 2,
    maxThreadCount = 4,
    maxVecGroup = 1,
    maxVecSubCore = 4
  )

  private def clearInputs(dut: VecVFork): Unit = {
    dut.io.req.valid.poke(false.B)
    dut.io.req.bits.poke(0.U.asTypeOf(new VecVForkReq(params)))
    dut.io.taskReq.ready.poke(true.B)
    dut.io.taskResp.valid.poke(false.B)
    dut.io.taskResp.bits.poke(0.U.asTypeOf(new VecVForkTaskResp(params)))
    dut.io.commit.ready.poke(true.B)
  }

  private def enqueueBlock(
      dut: VecVFork,
      startSlot: Int,
      instCount: Int,
      dim2: Int,
      dim3: Int,
      dim4: Int = 0,
      dim5: Int = 0,
      s0Base: BigInt = 10,
      s0Dim5Stride: BigInt = 0,
      v0Base: BigInt = 100,
      v0Dim5Stride: BigInt = 0,
      uramLo: Int = 0,
      uramHi: Int = 48): Unit = {
    dut.io.req.valid.poke(true.B)
    dut.io.req.bits.poke(0.U.asTypeOf(new VecVForkReq(params)))
    dut.io.req.bits.startSlot.poke(startSlot.U)
    dut.io.req.bits.instCount.poke(instCount.U)
    dut.io.req.bits.csr.dim2.poke(dim2.U)
    dut.io.req.bits.csr.dim3.poke(dim3.U)
    dut.io.req.bits.csr.dim4.poke(dim4.U)
    dut.io.req.bits.csr.dim5.poke(dim5.U)
    dut.io.req.bits.csr.s(0).base.poke(s0Base.U)
    dut.io.req.bits.csr.s(0).dim2Stride.poke(2.U)
    dut.io.req.bits.csr.s(0).dim3Stride.poke(20.U)
    dut.io.req.bits.csr.s(0).dim5Stride.poke(s0Dim5Stride.U)
    dut.io.req.bits.csr.v(0).base.poke(v0Base.U)
    dut.io.req.bits.csr.v(0).dim2Stride.poke(3.U)
    dut.io.req.bits.csr.v(0).dim3Stride.poke(30.U)
    dut.io.req.bits.csr.v(0).dim5Stride.poke(v0Dim5Stride.U)
    dut.io.req.bits.uramRange.lo.poke(uramLo.U)
    dut.io.req.bits.uramRange.hi.poke(uramHi.U)
    dut.io.req.ready.expect(true.B)
    dut.clock.step()
    dut.io.req.valid.poke(false.B)
  }

  private def expectTask(
      dut: VecVFork,
      slotId: Int,
      d2: Int,
      d3: Int,
      d4: Int,
      d5: Int,
      s0Base: Option[Int] = None,
      v0Base: Option[Int] = None,
      s0TaskBase: Option[BigInt] = None,
      v0TaskBase: Option[BigInt] = None,
      uramRange: Option[(Int, Int)] = None): Unit = {
    dut.io.taskReq.valid.expect(true.B)
    dut.io.taskReq.bits.slotId.expect(slotId.U)
    dut.io.taskReq.bits.coord.d2.expect(d2.U)
    dut.io.taskReq.bits.coord.d3.expect(d3.U)
    dut.io.taskReq.bits.coord.d4.expect(d4.U)
    dut.io.taskReq.bits.coord.d5.expect(d5.U)
    s0Base.foreach(base => dut.io.taskReq.bits.csr.s(0).base.expect(base.U))
    v0Base.foreach(base => dut.io.taskReq.bits.csr.v(0).base.expect(base.U))
    s0TaskBase.foreach(base => dut.io.taskReq.bits.sBase(0).expect(base.U))
    v0TaskBase.foreach(base => dut.io.taskReq.bits.vBase(0).expect(base.U))
    uramRange.foreach { case (lo, hi) =>
      dut.io.taskReq.bits.uramRange.lo.expect(lo.U)
      dut.io.taskReq.bits.uramRange.hi.expect(hi.U)
    }
    dut.clock.step()
  }

  private def finishTask(dut: VecVFork, slotId: Int): Unit = {
    dut.io.taskResp.valid.poke(true.B)
    dut.io.taskResp.bits.slotId.poke(slotId.U)
    dut.io.taskResp.bits.executedInsts.poke(0.U)
    dut.clock.step()
    dut.io.taskResp.valid.poke(false.B)
  }

  it should "dispatch one task for every d2 to d5 coordinate and commit after responses" in {
    simulate(new VecVFork(params)) { dut =>
      clearInputs(dut)

      enqueueBlock(dut, startSlot = 3, instCount = 2, dim2 = 1, dim3 = 1)
      dut.clock.step()

      expectTask(dut, slotId = 0, d2 = 0, d3 = 0, d4 = 0, d5 = 0, s0Base = Some(10), v0Base = Some(100))
      expectTask(dut, slotId = 0, d2 = 1, d3 = 0, d4 = 0, d5 = 0, s0Base = Some(12), v0Base = Some(103))
      expectTask(dut, slotId = 0, d2 = 0, d3 = 1, d4 = 0, d5 = 0, s0Base = Some(30), v0Base = Some(130))
      expectTask(dut, slotId = 0, d2 = 1, d3 = 1, d4 = 0, d5 = 0, s0Base = Some(32), v0Base = Some(133))

      dut.io.commit.valid.expect(false.B)
      finishTask(dut, 0)
      finishTask(dut, 0)
      finishTask(dut, 0)
      finishTask(dut, 0)

      dut.io.commit.valid.expect(true.B)
      dut.io.commit.bits.expect(2.U)
      dut.clock.step()
      dut.io.commit.valid.expect(false.B)
    }
  }

  it should "retire completed blocks in request order" in {
    simulate(new VecVFork(params)) { dut =>
      clearInputs(dut)
      dut.io.taskReq.ready.poke(false.B)

      enqueueBlock(dut, startSlot = 0, instCount = 2, dim2 = 1, dim3 = 0)
      enqueueBlock(dut, startSlot = 2, instCount = 1, dim2 = 0, dim3 = 0)
      dut.io.taskReq.ready.poke(true.B)

      expectTask(dut, slotId = 0, d2 = 0, d3 = 0, d4 = 0, d5 = 0)
      expectTask(dut, slotId = 0, d2 = 1, d3 = 0, d4 = 0, d5 = 0)
      dut.clock.step()
      expectTask(dut, slotId = 1, d2 = 0, d3 = 0, d4 = 0, d5 = 0)

      finishTask(dut, 1)
      dut.io.commit.valid.expect(false.B)
      finishTask(dut, 0)
      dut.io.commit.valid.expect(false.B)
      finishTask(dut, 0)

      dut.io.commit.valid.expect(true.B)
      dut.io.commit.bits.expect(2.U)
      dut.clock.step()
      dut.io.commit.valid.expect(true.B)
      dut.io.commit.bits.expect(1.U)
      dut.clock.step()
      dut.io.commit.valid.expect(false.B)
    }
  }

  it should "retain the URAM range captured with an accepted block" in {
    simulate(new VecVFork(params)) { dut =>
      clearInputs(dut)

      enqueueBlock(
        dut,
        startSlot = 0,
        instCount = 1,
        dim2 = 0,
        dim3 = 0,
        uramLo = 3,
        uramHi = 9
      )
      dut.io.req.bits.uramRange.lo.poke(12.U)
      dut.io.req.bits.uramRange.hi.poke(13.U)
      dut.clock.step()

      expectTask(
        dut,
        slotId = 0,
        d2 = 0,
        d3 = 0,
        d4 = 0,
        d5 = 0,
        uramRange = Some(3 -> 9)
      )
    }
  }

  it should "preserve outer-loop iterator bases beyond the URAM address fields" in {
    simulate(new VecVFork(params)) { dut =>
      clearInputs(dut)

      val s0Base = BigInt("f1234", 16)
      val s0Dim5Stride = BigInt("e4321", 16)
      val v0Base = BigInt("d5678", 16)
      val v0Dim5Stride = BigInt("c8765", 16)
      val baseMask = (BigInt(1) << params.uramAddrBits) - 1

      enqueueBlock(
        dut,
        startSlot = 5,
        instCount = 3,
        dim2 = 0,
        dim3 = 0,
        dim5 = 2,
        s0Base = s0Base,
        s0Dim5Stride = s0Dim5Stride,
        v0Base = v0Base,
        v0Dim5Stride = v0Dim5Stride
      )
      dut.clock.step()

      for (d5 <- 0 to 2) {
        val expectedS0 = s0Base + d5 * s0Dim5Stride
        val expectedV0 = v0Base + d5 * v0Dim5Stride
        expectTask(
          dut,
          slotId = 0,
          d2 = 0,
          d3 = 0,
          d4 = 0,
          d5 = d5,
          s0Base = Some((expectedS0 & baseMask).toInt),
          v0Base = Some((expectedV0 & baseMask).toInt),
          s0TaskBase = Some(expectedS0),
          v0TaskBase = Some(expectedV0)
        )
      }

      finishTask(dut, 0)
      finishTask(dut, 0)
      finishTask(dut, 0)
      dut.io.commit.valid.expect(true.B)
      dut.io.commit.bits.expect(3.U)
    }
  }
}
