package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecInstQueueSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecInstQueue"

  private val threadCount = 4
  private val params = VecParams(
    maxInstCount = 16,
    maxThreadCount = threadCount,
    maxVecGroup = 1,
    maxVecSubCore = 4
  )
  private val bankCount = params.instQueueBank

  private def clearInputs(dut: VecInstQueue): Unit = {
    dut.io.instReq.valid.poke(false.B)
    dut.io.instReq.bits.inst.poke(0.U)
    dut.io.instReq.bits.data.poke(0.U)
    for (i <- 0 until threadCount) {
      dut.io.req(i).valid.poke(false.B)
      dut.io.req(i).bits.ptr.poke(0.U)
    }
  }

  private def writeInst(dut: VecInstQueue, inst: (BigInt, BigInt)): Unit = {
    dut.io.instReq.valid.poke(true.B)
    dut.io.instReq.bits.inst.poke(inst._1.U)
    dut.io.instReq.bits.data.poke(inst._2.U)
    dut.io.instReq.ready.expect(true.B)
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
  }

  private def writeInsts(dut: VecInstQueue, insts: Seq[(BigInt, BigInt)]): Unit = {
    insts.foreach(writeInst(dut, _))
  }

  private def driveReqs(dut: VecInstQueue, requests: Seq[Option[Int]]): Unit = {
    require(requests.length == threadCount)
    requests.zipWithIndex.foreach {
      case (Some(ptr), i) =>
        dut.io.req(i).valid.poke(true.B)
        dut.io.req(i).bits.ptr.poke(ptr.U)
      case (None, i) =>
        dut.io.req(i).valid.poke(false.B)
        dut.io.req(i).bits.ptr.poke(0.U)
    }
  }

  private def expectResponses(
    dut: VecInstQueue,
    inst: (BigInt, BigInt),
    bank: Int,
    sources: Set[Int]
  ): Unit = {
    for (b <- 0 until bankCount) {
      for (i <- 0 until threadCount) {
        dut.io.resp(b).dst(i).expect((b == bank && sources.contains(i)).B)
      }
      if (b == bank) {
        dut.io.resp(b).inst.inst.expect(inst._1.U)
        dut.io.resp(b).inst.data.expect(inst._2.U)
      }
    }
  }

  private def expectNoResponses(dut: VecInstQueue): Unit = {
    for (b <- 0 until bankCount) {
      for (i <- 0 until threadCount) {
        dut.io.resp(b).dst(i).expect(false.B)
      }
    }
  }

  it should "write instructions and serve merged fetch responses" in {
    simulate(new VecInstQueue(params)) { dut =>
      clearInputs(dut)

      val insts = Seq(
        BigInt("11112222", 16) -> BigInt("aaaabbbbccccdddd", 16),
        BigInt("33334444", 16) -> BigInt("1111222233334444", 16),
        BigInt("55556666", 16) -> BigInt("5555666677778888", 16),
        BigInt("77778888", 16) -> BigInt("9999aaaabbbbcccc", 16)
      )
      writeInsts(dut, insts)

      driveReqs(dut, Seq(Some(1), None, Some(1), Some(1)))
      dut.io.req(0).ready.expect(true.B)
      dut.io.req(2).ready.expect(true.B)
      dut.io.req(3).ready.expect(true.B)
      dut.clock.step()
      clearInputs(dut)

      expectNoResponses(dut)
      dut.clock.step()
      expectNoResponses(dut)
      dut.clock.step()

      expectResponses(dut, insts(1), bank = 1, Set(0, 2, 3))
      dut.clock.step()
      expectNoResponses(dut)

      driveReqs(dut, Seq(Some(0), Some(2), None, Some(0)))
      dut.io.req(0).ready.expect(false.B)
      dut.io.req(1).ready.expect(true.B)
      dut.io.req(3).ready.expect(false.B)
      dut.clock.step()
      driveReqs(dut, Seq(Some(0), None, None, Some(0)))
      dut.io.req(0).ready.expect(true.B)
      dut.io.req(3).ready.expect(true.B)

      dut.clock.step()
      clearInputs(dut)
      expectNoResponses(dut)
      dut.clock.step()
      expectResponses(dut, insts(2), bank = 0, Set(1))

      dut.clock.step()
      expectResponses(dut, insts(0), bank = 0, Set(0, 3))

      dut.clock.step()
      expectNoResponses(dut)
    }
  }
}
