package rvtng.neovec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.top.TensorInst

class MacroMulExecutionSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "Macro FP32 Mul execution path"

  private val params = VecParams()
  private val wordMask = (BigInt(1) << 32) - 1

  private def floatBits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value) & 0xffffffffL)

  private def packLanes(lanes: Seq[BigInt]): BigInt = {
    require(lanes.length == params.lane32Count)
    lanes.zipWithIndex.foldLeft(BigInt(0)) { case (packed, (lane, index)) =>
      packed | ((lane & wordMask) << (32 * index))
    }
  }

  private def tcsrWriteInstruction(subAddress: Int, group: Int = 0): BigInt = {
    val address = group * 32 + subAddress
    (BigInt(4) << 23) | (BigInt(address) << 13) | 0x0b
  }

  private def fp32MulInstruction(group: Int = 0): BigInt = {
    val highWord = BigInt(2) << 8
    val lowWord = (BigInt(group) << 12) | 0x3f
    (highWord << 32) | lowWord
  }

  private def issue(
    dut: NeoVecTop,
    instruction: BigInt,
    rs1: BigInt = 0,
    rs2: BigInt = 0,
    rd: BigInt = 0
  ): Unit = {
    dut.io.instReq.bits.instWord.poke(instruction.U)
    dut.io.instReq.bits.rs1Data.poke(rs1.U)
    dut.io.instReq.bits.rs2Data.poke(rs2.U)
    dut.io.instReq.bits.rdData.poke(rd.U)
    dut.io.instReq.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.instReq.ready.peek().litToBoolean) {
      assert(cycles < 20, "Macro instruction request timed out")
      dut.clock.step()
      cycles += 1
    }
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
  }

  it should "load both operands, multiply every lane, and store the result" in {
    simulate(new NeoVecTop(params)) { dut =>
      dut.io.instReq.valid.poke(false.B)
      dut.io.instReq.bits.poke(0.U.asTypeOf(new TensorInst))
      dut.io.instResp.ready.poke(true.B)
      dut.io.sbComp.ready.poke(true.B)
      dut.io.uramIfs.foreach { port =>
        port.a.ready.poke(true.B)
        port.d.valid.poke(false.B)
        if (port.d.bits.id.getWidth > 0) {
          port.d.bits.id.poke(0.U)
        }
        port.d.bits.data.foreach(_.foreach(_.poke(0.U)))
      }
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      for (subAddress <- 0 to 15) {
        issue(
          dut,
          tcsrWriteInstruction(subAddress),
          rd = if (subAddress == 0) 7 else 0
        )
      }
      dut.clock.step(2)

      val baseA = BigInt("100", 16)
      val baseB = BigInt("200", 16)
      val baseC = BigInt("300", 16)
      val operandA = Vector(1.5f, -2.0f, 0.5f, 3.0f, -4.0f, 7.25f, -0.0f, 1024.0f)
      val operandB = Vector(-2.25f, 4.0f, -8.0f, 0.25f, -0.5f, -2.0f, 3.0f, 0.125f)
      val packedOperands = Vector(
        packLanes(operandA.map(floatBits)),
        packLanes(operandB.map(floatBits))
      )
      val expected = packLanes(operandA.zip(operandB).map { case (a, b) => floatBits(a * b) })

      issue(dut, fp32MulInstruction(), rs1 = baseA, rs2 = baseB, rd = baseC)

      val readAddresses = Vector(baseA, baseB)
      val readPending = Array.fill[Option[(BigInt, BigInt)]](2)(None)
      var storePending = Option.empty[BigInt]
      var storedData = Option.empty[BigInt]
      var cycles = 0

      while (cycles < 200 && !(storedData.nonEmpty && storePending.isEmpty)) {
        for (index <- 0 until 2) {
          val port = dut.io.uramIfs(index)
          port.d.valid.poke(readPending(index).nonEmpty.B)
          readPending(index).foreach { case (id, data) =>
            if (port.d.bits.id.getWidth > 0) {
              port.d.bits.id.poke(id.U)
            }
            port.d.bits.data.foreach(_(0).poke(data.U))
          }
        }
        val storePort = dut.io.uramIfs(2)
        storePort.d.valid.poke(storePending.nonEmpty.B)
        storePending.foreach(id => storePort.d.bits.id.poke(id.U))

        val readConsumed = Array.tabulate(2) { index =>
          readPending(index).nonEmpty && dut.io.uramIfs(index).d.ready.peek().litToBoolean
        }
        val readCaptured = Array.fill[Option[(BigInt, BigInt)]](2)(None)
        for (index <- 0 until 2) {
          val port = dut.io.uramIfs(index)
          if (port.a.valid.peek().litToBoolean) {
            port.a.bits.port(0).valid.expect(true.B)
            port.a.bits.port(0).bits.address.expect(readAddresses(index).U)
            port.a.bits.port(0).bits.byteEnable.expect("hffffffff".U)
            val id = if (port.a.bits.id.getWidth > 0) port.a.bits.id.peek().litValue else BigInt(0)
            readCaptured(index) = Some(id -> packedOperands(index))
          }
        }

        val storeConsumed = storePending.nonEmpty && storePort.d.ready.peek().litToBoolean
        var capturedStoreResponse = Option.empty[BigInt]
        if (storePort.a.valid.peek().litToBoolean) {
          storePort.a.bits.port(0).valid.expect(true.B)
          storePort.a.bits.port(0).bits.address.expect(baseC.U)
          storePort.a.bits.port(0).bits.byteEnable.expect("hffffffff".U)
          storePort.a.bits.port(1).valid.expect(false.B)
          val data = storePort.a.bits.port(0).bits.data.get.peek().litValue
          assert(data == expected, f"stored FP32 products mismatch: got 0x$data%x expected 0x$expected%x")
          storedData = Some(data)
          capturedStoreResponse = Some(storePort.a.bits.id.peek().litValue)
        }

        dut.clock.step()

        for (index <- 0 until 2) {
          readPending(index) = readCaptured(index).orElse {
            if (readConsumed(index)) None else readPending(index)
          }
        }
        storePending = capturedStoreResponse.orElse {
          if (storeConsumed) None else storePending
        }
        cycles += 1
      }

      assert(storedData.contains(expected), "Macro Mul result was not written back")
      assert(cycles < 200, "Macro Mul execution timed out")
    }
  }
}
