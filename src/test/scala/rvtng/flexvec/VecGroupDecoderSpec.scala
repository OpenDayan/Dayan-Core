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
    maxVecSubCore = 4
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

      // __tx_vec_lsu_u2v<vb=1, sel=2>: sel occupies raw[16:15] and must not
      // alias the distinct global-to-scalar encoding at raw[17].
      dut.io.inst.raw.poke(raw(0x10, (BigInt(1) << 25) | (BigInt(2) << 15)).U)
      dut.io.decoded.writesVec.expect(true.B)
      dut.io.decoded.writeQueue.expect(1.U)
      dut.io.decoded.variableLatency.expect(true.B)

      // __tx_vec_lsu_g2s<sd=0, rd=x13>: rd is payload, not part of func11.
      dut.io.inst.raw.poke(raw(0x10, (BigInt(1) << 17) | (BigInt(13) << 7)).U)
      dut.io.decoded.isScalar.expect(true.B)
      dut.io.decoded.unit.expect(VecGroupIssueUnit.subCore)
      dut.io.decoded.writesVec.expect(false.B)
      dut.io.decoded.writesScalar.expect(true.B)
      dut.io.decoded.variableLatency.expect(false.B)

      // Keep scalar-destination decoding authoritative when sd contributes
      // non-zero bits to raw[24:20].
      dut.io.inst.raw.poke(raw(0x10, (BigInt(1) << 23) | (BigInt(6) << 12)).U)
      dut.io.decoded.writesVec.expect(false.B)
      dut.io.decoded.writesScalar.expect(true.B)
      dut.io.decoded.variableLatency.expect(false.B)
      dut.io.inst.raw.poke(raw(0x10, (BigInt(1) << 23) | (BigInt(1) << 17)).U)
      dut.io.decoded.writesVec.expect(false.B)
      dut.io.decoded.writesScalar.expect(true.B)
      dut.io.decoded.variableLatency.expect(false.B)

      dut.io.inst.raw.poke(raw(0x1f, BigInt(2) << 12).U)
      dut.io.decoded.unit.expect(VecGroupIssueUnit.shuffle)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.shuffle)
      dut.io.decoded.subOp.expect((32 + 2).U)
      dut.io.decoded.variableLatency.expect(false.B)
      dut.io.decoded.fixedLatency.expect(params.vecShuffleLatency.U)

      for (subfunc <- Seq(6, 7)) {
        dut.io.inst.raw.poke(raw(0x1f, BigInt(subfunc) << 12).U)
        dut.io.decoded.unit.expect(VecGroupIssueUnit.shuffle)
        dut.io.decoded.subOp.expect((32 + subfunc).U)
        dut.io.decoded.src1Valid.expect(true.B)
        dut.io.decoded.writesVec.expect(true.B)
        dut.io.decoded.fixedLatency.expect(params.vecShuffleLatency.U)
      }

      dut.io.inst.raw.poke(raw(0x21, BigInt(0x04) << 7).U)
      dut.io.decoded.unit.expect(VecGroupIssueUnit.subCore)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.int)
      dut.io.decoded.subOp.expect((16 + 4).U)
      dut.io.decoded.aluOp.expect(IntegerGroupOp.VvAdd)
      dut.io.decoded.fixedLatency.expect(params.vecIntLatency.U)

      dut.io.inst.raw.poke(raw(0x21, (BigInt(0x06) << 7)).U)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.multiply)
      dut.io.decoded.aluOp.expect(MultiplyGroupOp.UIntMul24)
      dut.io.decoded.fixedLatency.expect(params.vecMultiplyLatency.U)

      dut.io.inst.raw.poke(raw(0x21, (BigInt(0x07) << 7)).U)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.multiply)
      dut.io.decoded.aluOp.expect(MultiplyGroupOp.IntMul24)
      dut.io.decoded.fixedLatency.expect(params.vecMultiplyLatency.U)

      for (func8 <- 0x08 to 0x0b) {
        dut.io.inst.raw.poke(raw(0x21, BigInt(func8) << 7).U)
        dut.io.decoded.aluGroup.expect(VecGroupAluGroup.muxMinMaxCompare)
        dut.io.decoded.subOp.expect((16 + func8).U)
        dut.io.decoded.aluOp.expect(
          if (func8 < 0x0a) MuxMinMaxCompareOp.UIntMaxMin
          else MuxMinMaxCompareOp.IntMaxMin)
        dut.io.decoded.fixedLatency.expect(params.vecMuxLatency.U)
      }

      // __tx_vec_v_int32_srl<vb=0, sft=27, vrs1=0>
      dut.io.inst.raw.poke(BigInt("8017b00b", 16).U)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.int)
      dut.io.decoded.aluOp.expect(IntegerGroupOp.VSrl)
      dut.io.decoded.fixedLatency.expect(params.vecIntLatency.U)

      // __tx_vec_v_float32_sfu<vb=0, op=exp2, vrs1=0>
      dut.io.inst.raw.poke(BigInt("8020100b", 16).U)
      dut.io.decoded.unit.expect(VecGroupIssueUnit.subCore)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.sfu)
      dut.io.decoded.subOp.expect((56 + 1).U)
      dut.io.decoded.aluOp.expect(SFUGroupOp.Exp2)
      dut.io.decoded.src1Valid.expect(true.B)
      dut.io.decoded.src1.expect(0.U)
      dut.io.decoded.src2Valid.expect(false.B)
      dut.io.decoded.writesVec.expect(true.B)
      dut.io.decoded.fixedLatency.expect(FlexVecTiming.sfuResultLatency(params.sfuRatio).U)

      // __tx_vec_v_float32_sfu<vb=1, op=recip, vrs1=16>
      dut.io.inst.raw.poke(BigInt("8220580b", 16).U)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.sfu)
      dut.io.decoded.subOp.expect((56 + 5).U)
      dut.io.decoded.aluOp.expect(SFUGroupOp.Rcp)
      dut.io.decoded.src1.expect(16.U)
      dut.io.decoded.src2Valid.expect(false.B)
      dut.io.decoded.writeQueue.expect(1.U)
      dut.io.decoded.fixedLatency.expect(FlexVecTiming.sfuResultLatency(params.sfuRatio).U)

      // precision=1 selects the fast ERU encoding: op 0=exp2, op 1=recip.
      dut.io.inst.raw.poke(raw(0x20,
        (BigInt(2) << 20) | (BigInt(1) << 17) | (BigInt(3) << 7)).U)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.eru)
      dut.io.decoded.subOp.expect(VecGroupSubOp.eruBase)
      dut.io.decoded.aluOp.expect(ERUGroupOp.Exp2)
      dut.io.decoded.src1.expect(3.U)
      dut.io.decoded.fixedLatency.expect(FlexVecTiming.eruResultLatency(params.eruRatio).U)

      dut.io.inst.raw.poke(raw(0x20,
        (BigInt(1) << 25) | (BigInt(2) << 20) | (BigInt(1) << 17) |
          (BigInt(1) << 12) | (BigInt(4) << 7)).U)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.eru)
      dut.io.decoded.subOp.expect((56 + 1).U)
      dut.io.decoded.aluOp.expect(ERUGroupOp.Rcp)
      dut.io.decoded.src1.expect(4.U)
      dut.io.decoded.writeQueue.expect(1.U)
      dut.io.decoded.fixedLatency.expect(FlexVecTiming.eruResultLatency(params.eruRatio).U)

      // SFU opcode 6 is TANH and remains within the six-bit sub-op namespace.
      dut.io.inst.raw.poke(raw(0x20, (BigInt(2) << 20) | (BigInt(6) << 12)).U)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.sfu)
      dut.io.decoded.subOp.expect((56 + 6).U)
      dut.io.decoded.aluOp.expect(SFUGroupOp.Tanh)
      dut.io.decoded.fixedLatency.expect(FlexVecTiming.sfuResultLatency(params.sfuRatio).U)

      // SFU opcode 7 is SQRT and occupies the final three-bit SFU encoding.
      dut.io.inst.raw.poke(raw(0x20, (BigInt(2) << 20) | (BigInt(7) << 12)).U)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.sfu)
      dut.io.decoded.subOp.expect((56 + 7).U)
      dut.io.decoded.aluOp.expect(SFUGroupOp.Sqrt)
      dut.io.decoded.fixedLatency.expect(FlexVecTiming.sfuResultLatency(params.sfuRatio).U)

      dut.io.inst.raw.poke(raw(0x22, BigInt(0x10) << 7).U)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.fp)
      dut.io.decoded.subOp.expect((24 + 2).U)
      dut.io.decoded.aluOp.expect(MultiplyGroupOp.FP32Mul)
      dut.io.decoded.fixedLatency.expect(params.vecMultiplyLatency.U)

      dut.io.inst.raw.poke(raw(0x23, (BigInt(2) << 20) | (BigInt(1) << 15)).U)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.mux)
      dut.io.decoded.subOp.expect((40 + 0).U)
      dut.io.decoded.aluOp.expect(MuxMinMaxCompareOp.Mux2)
      dut.io.decoded.src1.expect(1.U)
      dut.io.decoded.src2.expect(2.U)
      dut.io.decoded.fixedLatency.expect(params.vecMuxLatency.U)
    }
  }

  it should "route local broadcast32 loads through Shuffle" in {
    simulate(new VecGroupDecoder(params)) { dut =>
      dut.io.inst.poke(0.U.asTypeOf(new VecInst))

      for (subfunc <- Seq(2, 3)) {
        dut.io.inst.raw.poke(raw(0x10,
          (BigInt(1) << 25) | (BigInt(2) << 15) | (BigInt(subfunc) << 12)).U)
        dut.io.decoded.unit.expect(VecGroupIssueUnit.lsu)
        dut.io.decoded.subOp.expect(VecGroupSubOp.lsuRegularLoad)
        dut.io.decoded.src1Valid.expect(false.B)
        dut.io.decoded.writesVec.expect(true.B)
        dut.io.decoded.writeQueue.expect(1.U)
        dut.io.decoded.variableLatency.expect(true.B)
      }

      for (subfunc <- Seq(4, 5)) {
        dut.io.inst.raw.poke(raw(0x10,
          (BigInt(1) << 25) | (BigInt(2) << 15) | (BigInt(subfunc) << 12)).U)
        dut.io.decoded.unit.expect(VecGroupIssueUnit.shuffle)
        dut.io.decoded.subOp.expect(36.U)
        dut.io.decoded.src1Valid.expect(false.B)
        dut.io.decoded.writesVec.expect(true.B)
        dut.io.decoded.writeQueue.expect(1.U)
        dut.io.decoded.variableLatency.expect(false.B)
        dut.io.decoded.fixedLatency.expect(params.vecShuffleLatency.U)
      }

      val fallback = 17
      for (subfunc <- Seq(5, 7); maskReg <- Seq(2, 6, 7)) {
        dut.io.inst.raw.poke(raw(0x10,
          (BigInt(subfunc) << 20) | (BigInt(fallback) << 15) |
            (BigInt(maskReg) << 12) | (BigInt(3) << 7)).U)
        dut.io.decoded.unit.expect(VecGroupIssueUnit.lsu)
        dut.io.decoded.subOp.expect(VecGroupSubOp.lsuRegularLoad)
        dut.io.decoded.src1Valid.expect(true.B)
        dut.io.decoded.src1.expect(fallback.U)
        dut.io.decoded.writesVec.expect(true.B)
        dut.io.decoded.variableLatency.expect(true.B)
      }

      for (subfunc <- Seq(9, 10); maskReg <- Seq(2, 6, 7)) {
        dut.io.inst.raw.poke(raw(0x10,
          (BigInt(subfunc) << 20) | (BigInt(fallback) << 15) |
            (BigInt(maskReg) << 12) | (BigInt(3) << 7)).U)
        dut.io.decoded.unit.expect(VecGroupIssueUnit.shuffle)
        dut.io.decoded.subOp.expect(36.U)
        dut.io.decoded.src1Valid.expect(true.B)
        dut.io.decoded.src1.expect(fallback.U)
        dut.io.decoded.writesVec.expect(true.B)
        dut.io.decoded.variableLatency.expect(false.B)
        dut.io.decoded.fixedLatency.expect(params.vecShuffleLatency.U)
      }

      // Bit 21 stays set for the scalar masked-broadcast encoding, so low
      // fallback registers combined with s6/s7 cannot alias u2s/sm2s.
      for (fallback <- 0 until 4; maskReg <- Seq(6, 7)) {
        dut.io.inst.raw.poke(raw(0x10,
          (BigInt(10) << 20) | (BigInt(fallback) << 15) |
            (BigInt(maskReg) << 12) | (BigInt(3) << 7)).U)
        dut.io.decoded.src1Valid.expect(true.B)
        dut.io.decoded.src1.expect(fallback.U)
        dut.io.decoded.writesVec.expect(true.B)
        dut.io.decoded.writesScalar.expect(false.B)
      }
    }
  }

  it should "decode vector, scalar, sparse, and masked regular stores from complete fields" in {
    simulate(new VecGroupDecoder(params)) { dut =>
      dut.io.inst.poke(0.U.asTypeOf(new VecInst))

      for ((subfunc, readsVector) <- Seq(0 -> true, 1 -> true, 2 -> false, 3 -> false)) {
        dut.io.inst.raw.poke(raw(0x11,
          (BigInt(2) << 20) | (BigInt(5) << 15) | (BigInt(subfunc) << 12)).U)
        dut.io.decoded.unit.expect(VecGroupIssueUnit.lsu)
        dut.io.decoded.subOp.expect(VecGroupSubOp.lsuRegularStore)
        dut.io.decoded.src1Valid.expect(readsVector.B)
        dut.io.decoded.writesVec.expect(false.B)
        dut.io.decoded.writesScalar.expect(false.B)
      }

      for (subfunc4 <- Seq(1, 2); maskReg <- Seq(0, 6, 7)) {
        dut.io.inst.raw.poke(raw(0x11,
          (BigInt(subfunc4) << 22) | (BigInt(2) << 20) |
            (BigInt(17) << 15) | (BigInt(maskReg) << 12)).U)
        dut.io.decoded.src1Valid.expect(true.B)
        dut.io.decoded.src1.expect(17.U)
        dut.io.decoded.writesVec.expect(false.B)
      }
    }
  }

  it should "decode sparse atomics as no-writeback completions" in {
    simulate(new VecGroupDecoder(params)) { dut =>
      dut.io.inst.poke(0.U.asTypeOf(new VecInst))

      for (op6 <- 0x14 to 0x17) {
        dut.io.inst.raw.poke(raw(op6,
          (BigInt(9) << 20) | (BigInt(7) << 15) | (BigInt(3) << 12)).U)
        dut.io.decoded.unit.expect(VecGroupIssueUnit.lsu)
        dut.io.decoded.subOp.expect(VecGroupSubOp.lsuSparseIndexed)
        dut.io.decoded.src1Valid.expect(true.B)
        dut.io.decoded.src2Valid.expect(true.B)
        dut.io.decoded.writesVec.expect(false.B)
        dut.io.decoded.writesScalar.expect(false.B)
        dut.io.decoded.variableLatency.expect(false.B)
      }

      val dynamicAtomics = Seq(
        0x18 -> 2,
        0x18 -> 3,
        0x19 -> 0,
        0x19 -> 1
      )
      dynamicAtomics.foreach { case (op6, function) =>
        dut.io.inst.raw.poke(raw(op6,
          (BigInt(9) << 20) | (BigInt(7) << 15) |
            (BigInt(3) << 12) | (BigInt(function) << 10) | (BigInt(2) << 7)).U)
        dut.io.decoded.subOp.expect(VecGroupSubOp.lsuSparseDyn)
        dut.io.decoded.writesVec.expect(false.B)
        dut.io.decoded.variableLatency.expect(false.B)
      }
    }
  }

  it should "decode raw vector ALU words emitted by npu-kernels" in {
    simulate(new VecGroupDecoder(params)) { dut =>
      dut.io.inst.poke(0.U.asTypeOf(new VecInst))

      def expectAlu(rawWord: String, group: UInt, subOp: UInt, aluOp: UInt, latency: Int): Unit = {
        dut.io.inst.raw.poke(BigInt(rawWord, 16).U)
        dut.io.decoded.unit.expect(VecGroupIssueUnit.subCore)
        dut.io.decoded.aluGroup.expect(group)
        dut.io.decoded.subOp.expect(subOp)
        dut.io.decoded.aluOp.expect(aluOp)
        dut.io.decoded.src1Valid.expect(true.B)
        dut.io.decoded.src1.expect(1.U)
        dut.io.decoded.src2Valid.expect(true.B)
        dut.io.decoded.src2.expect(2.U)
        dut.io.decoded.writesVec.expect(true.B)
        dut.io.decoded.variableLatency.expect(false.B)
        dut.io.decoded.fixedLatency.expect(latency.U)
      }

      // __tx_vec_vv_int32_{add,mulu24,mul24,maxu,minu,max,min,bitwise}<vb=0, vrs2=2, vrs1=1>
      expectAlu("8420820b", VecGroupAluGroup.integer, 20.U, IntegerGroupOp.VvAdd, params.vecIntLatency)
      expectAlu("8420830b", VecGroupAluGroup.multiply, 22.U, MultiplyGroupOp.UIntMul24, params.vecMultiplyLatency)
      expectAlu("8420838b", VecGroupAluGroup.multiply, 23.U, MultiplyGroupOp.IntMul24, params.vecMultiplyLatency)
      expectAlu("8420840b", VecGroupAluGroup.muxMinMaxCompare, 24.U,
        MuxMinMaxCompareOp.UIntMaxMin, params.vecMuxLatency)
      expectAlu("8420848b", VecGroupAluGroup.muxMinMaxCompare, 25.U,
        MuxMinMaxCompareOp.UIntMaxMin, params.vecMuxLatency)
      expectAlu("8420850b", VecGroupAluGroup.muxMinMaxCompare, 26.U,
        MuxMinMaxCompareOp.IntMaxMin, params.vecMuxLatency)
      expectAlu("8420858b", VecGroupAluGroup.muxMinMaxCompare, 27.U,
        MuxMinMaxCompareOp.IntMaxMin, params.vecMuxLatency)
      // LUT=6 has the same low func8 nibble as mul24, but is still an integer bitwise op.
      expectAlu("84208b0b", VecGroupAluGroup.integer, 22.U, IntegerGroupOp.VvBitwise, params.vecIntLatency)

      // __tx_vec_vv_fp32_{add,sub,mul,max,min}<vb=0, vrs2=2, vrs1=1, rm=3>
      expectAlu("8820818b", VecGroupAluGroup.fpAddSub, 24.U, FPAddSubGroupOp.Add, params.vecFpLatency)
      expectAlu("8820858b", VecGroupAluGroup.fpAddSub, 25.U, FPAddSubGroupOp.Sub, params.vecFpLatency)
      expectAlu("8820898b", VecGroupAluGroup.multiply, 26.U, MultiplyGroupOp.FP32Mul, params.vecMultiplyLatency)
      expectAlu("8820918b", VecGroupAluGroup.muxMinMaxCompare, 28.U,
        MuxMinMaxCompareOp.FloatMaxMin, params.vecMuxLatency)
      expectAlu("8820958b", VecGroupAluGroup.muxMinMaxCompare, 29.U,
        MuxMinMaxCompareOp.FloatMaxMin, params.vecMuxLatency)

      // Adjacent unassigned FP32 func5 encodings remain illegal.
      for (func5 <- Seq(3, 6, 7, 31)) {
        dut.io.inst.raw.poke(raw(0x22,
          (BigInt(2) << 20) | (BigInt(1) << 15) |
            (BigInt(func5) << 10) | (BigInt(3) << 7)).U)
        dut.io.decoded.aluGroup.expect(VecGroupAluGroup.none)
        dut.io.decoded.src1Valid.expect(false.B)
        dut.io.decoded.src2Valid.expect(false.B)
        dut.io.decoded.writesVec.expect(false.B)
        dut.io.decoded.fixedLatency.expect(0.U)
      }

      // Shuffle is a distinct raw[31:26]=011111 class, not a unary/SFU word.
      dut.io.inst.raw.poke(BigInt("7c00000b", 16).U)
      dut.io.decoded.unit.expect(VecGroupIssueUnit.shuffle)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.shuffle)
    }
  }

  it should "decode every SFU op without accepting adjacent unary encodings" in {
    simulate(new VecGroupDecoder(params)) { dut =>
      dut.io.inst.poke(0.U.asTypeOf(new VecInst))

      for (op <- 0 to 7) {
        val sfuRaw =
          (BigInt("100000", 2) << 26) |
          (BigInt("00010", 2) << 20) |
          (BigInt(op) << 12) |
          (BigInt(1) << 7) |
          0x0b
        dut.io.inst.raw.poke(sfuRaw.U)
        dut.io.decoded.aluGroup.expect(VecGroupAluGroup.sfu)
        dut.io.decoded.aluOp.expect(op.U)
        dut.io.decoded.src1Valid.expect(true.B)
        dut.io.decoded.src1.expect(1.U)
        dut.io.decoded.src2Valid.expect(false.B)
        dut.io.decoded.writesVec.expect(true.B)
      }

      for (op <- 0 to 1) {
        val fastSfuRaw =
          (BigInt("100000", 2) << 26) |
          (BigInt("00010", 2) << 20) |
          (BigInt(1) << 17) |
          (BigInt(op) << 12) |
          (BigInt(1) << 7) |
          0x0b
        dut.io.inst.raw.poke(fastSfuRaw.U)
        dut.io.decoded.aluGroup.expect(VecGroupAluGroup.eru)
        dut.io.decoded.aluOp.expect(op.U)
        dut.io.decoded.src1Valid.expect(true.B)
        dut.io.decoded.writesVec.expect(true.B)
      }

      val reservedFastSfuRaw =
        (BigInt("100000", 2) << 26) |
        (BigInt("00010", 2) << 20) |
        (BigInt(1) << 17) |
        (BigInt(2) << 12) |
        0x0b
      dut.io.inst.raw.poke(reservedFastSfuRaw.U)
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.none)
      dut.io.decoded.src1Valid.expect(false.B)
      dut.io.decoded.writesVec.expect(false.B)
      dut.io.decoded.fixedLatency.expect(0.U)

      Seq(
        BigInt("8020808b", 16), // reserved SFU op 8
        BigInt("8011b00b", 16)  // obsolete overlapping shift encoding
      ).foreach { rejectedRaw =>
        dut.io.inst.raw.poke(rejectedRaw.U)
        dut.io.decoded.aluGroup.expect(VecGroupAluGroup.none)
        dut.io.decoded.src1Valid.expect(false.B)
        dut.io.decoded.writesVec.expect(false.B)
        dut.io.decoded.fixedLatency.expect(0.U)
      }
    }
  }

  it should "decode the seven specified Convert operations and reject reserved modes and MXFP4" in {
    simulate(new VecGroupDecoder(params)) { dut =>
      dut.io.inst.poke(0.U.asTypeOf(new VecInst))

      for (op <- 0 to 6; rm <- 0 to 4) {
        val convertRaw =
          BigInt("8024000b", 16) |
          (BigInt(op) << 15) |
          (BigInt(rm) << 12) |
          (BigInt(1) << 7)
        dut.io.inst.raw.poke(convertRaw.U)
        dut.io.decoded.unit.expect(VecGroupIssueUnit.subCore)
        dut.io.decoded.aluGroup.expect(VecGroupAluGroup.convert)
        dut.io.decoded.subOp.expect((56 + op).U)
        dut.io.decoded.aluOp.expect(op.U)
        dut.io.decoded.src1Valid.expect(true.B)
        dut.io.decoded.src1.expect(1.U)
        dut.io.decoded.src2Valid.expect(false.B)
        dut.io.decoded.writesVec.expect(true.B)
        dut.io.decoded.fixedLatency.expect(FlexVecTiming.convertResultLatency(params.convertRatio).U)
      }

      Seq(
        BigInt("8024500b", 16), // reserved rm=5
        BigInt("8027800b", 16)  // MXFP4: quantization semantics not specified
      ).foreach { rejectedRaw =>
        dut.io.inst.raw.poke(rejectedRaw.U)
        dut.io.decoded.aluGroup.expect(VecGroupAluGroup.none)
        dut.io.decoded.src1Valid.expect(false.B)
        dut.io.decoded.writesVec.expect(false.B)
        dut.io.decoded.fixedLatency.expect(0.U)
      }
    }
  }

  it should "preserve the three-bit shift op and five-bit immediate layout" in {
    simulate(new VecGroupDecoder(params)) { dut =>
      dut.io.inst.poke(0.U.asTypeOf(new VecInst))
      Seq(
        ("8013f08b", IntegerGroupOp.VSll, 1),
        ("8015108b", IntegerGroupOp.VSra, 1),
        ("8017b00b", IntegerGroupOp.VSrl, 0)
      ).foreach { case (rawWord, op, source) =>
        dut.io.inst.raw.poke(BigInt(rawWord, 16).U)
        dut.io.decoded.aluGroup.expect(VecGroupAluGroup.integer)
        dut.io.decoded.aluOp.expect(op)
        dut.io.decoded.src1Valid.expect(true.B)
        dut.io.decoded.src1.expect(source.U)
        dut.io.decoded.writesVec.expect(true.B)
      }
    }
  }
}
