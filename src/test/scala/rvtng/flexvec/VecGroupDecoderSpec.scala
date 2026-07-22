package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecGroupDecoderSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecGroupDecoder"

  private val params = VecParams(
    maxInstCount = 16,
    maxInflightBlock = 2,
    maxThreadCount = 4,
    maxVecGroup = 1,
    maxVecSubCore = 4,
    vecShuffleLatency = 4,
    vecIntLatency = 3,
    vecFpLatency = 5,
    vecMuxLatency = 2,
    vecCmpLatency = 1
  )

  private def raw(op6: Int, body: BigInt = 0): BigInt =
    (BigInt(op6 & 0x3f) << 26) | body

  it should "map vector instructions to ALU groups, sub-ops, and group latencies" in {
    simulate(new VecGroupDecoder(params)) { dut =>
      dut.io.inst.poke(0.U.asTypeOf(new VecInst))

      dut.io.inst.raw.poke(raw(0x10).U)
      dut.io.decoded.unit.expect(VecGroupIssueUnit.lsu)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.lsu)
      dut.io.decoded.subOp.expect(VecGroupSubOp.lsuRegularLoad)
      dut.io.decoded.writesVec.expect(true.B)
      dut.io.decoded.variableLatency.expect(true.B)
      dut.io.decoded.fixedLatency.expect(0.U)

      dut.io.inst.raw.poke(raw(0x1f, BigInt(2) << 12).U)
      dut.io.decoded.unit.expect(VecGroupIssueUnit.shuffle)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.shuffle)
      dut.io.decoded.subOp.expect((32 + 2).U)
      dut.io.decoded.variableLatency.expect(false.B)
      dut.io.decoded.fixedLatency.expect(4.U)

      dut.io.inst.raw.poke(raw(0x21, BigInt(0x04) << 7).U)
      dut.io.decoded.unit.expect(VecGroupIssueUnit.subCore)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.int)
      dut.io.decoded.subOp.expect((16 + 4).U)
      dut.io.decoded.aluOp.expect(IntegerGroupOp.VvAdd)
      dut.io.decoded.fixedLatency.expect(3.U)

      dut.io.inst.raw.poke(raw(0x21, (BigInt(0x16) << 7)).U)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.multiply)
      dut.io.decoded.aluOp.expect(MultiplyGroupOp.UIntMul24)
      dut.io.decoded.fixedLatency.expect(5.U)

      dut.io.inst.raw.poke(raw(0x20, (BigInt(1) << 20) | (BigInt(3) << 17) | (BigInt(4) << 12)).U)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.int)
      dut.io.decoded.aluOp.expect(IntegerGroupOp.VSrl)
      dut.io.decoded.fixedLatency.expect(3.U)

      dut.io.inst.raw.poke(raw(0x22, BigInt(0x10) << 7).U)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.fp)
      dut.io.decoded.subOp.expect((24 + 2).U)
      dut.io.decoded.aluOp.expect(MultiplyGroupOp.FP32Mul)
      dut.io.decoded.fixedLatency.expect(5.U)

      dut.io.inst.raw.poke(raw(0x23, (BigInt(2) << 20) | (BigInt(1) << 15)).U)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.mux)
      dut.io.decoded.subOp.expect((40 + 0).U)
      dut.io.decoded.aluOp.expect(MuxMinMaxCompareOp.Mux2)
      dut.io.decoded.src1.expect(1.U)
      dut.io.decoded.src2.expect(2.U)
      dut.io.decoded.fixedLatency.expect(2.U)
    }
  }
}
