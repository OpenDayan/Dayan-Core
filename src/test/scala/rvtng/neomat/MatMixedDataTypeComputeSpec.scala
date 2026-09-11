/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: paired A/B datatype decode, operand packing, wide storage, and DPUnit arithmetic.
 * Notes: Uses one active logical lane so format conversion errors remain easy to localize.
 */
package rvtng.neomat

import chisel3._
import chisel3.util.{log2Ceil, RegEnable}
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.fpmath.DPArray.{DPUnit, DPUnitOperand}

class MatMixedDataTypeComputeHarness extends Module {
  private val nPairs = 8
  private val fracWidth = 32
  private val sumWidth = fracWidth + log2Ceil(nPairs * 2)

  val io = IO(new Bundle {
    val valid = Input(Bool())
    val dataType = Input(UInt(NeoMatDataType.width.W))
    val rawA0 = Input(Vec(32, UInt(8.W)))
    val rawA1 = Input(Vec(32, UInt(8.W)))
    val rawB0 = Input(Vec(32, UInt(8.W)))
    val rawB1 = Input(Vec(32, UInt(8.W)))
    val outValid = Output(Bool())
    val outExp = Output(SInt(10.W))
    val outFrac = Output(SInt(sumWidth.W))
  })

  private def storageBytes(raw0: Vec[UInt], raw1: Vec[UInt],
                           operandB: Boolean): Vec[UInt] = {
    val packed0 = MatOperandPacker.packStorageBytes(raw0, io.dataType, operandB)
    val packed1 = MatOperandPacker.packStorageBytes(raw1, io.dataType, operandB)
    val operandType = if (operandB) NeoMatDataType.bType(io.dataType)
      else NeoMatDataType.aType(io.dataType)
    val usesSecondRawRow = NeoMatDataType.is4BitClass(operandType) ||
      NeoMatDataType.needsDoubleStorageRead(operandType)
    val result = Wire(Vec(64, UInt(8.W)))
    for (i <- 0 until 32) {
      result(i) := packed0(i)
      result(32 + i) := Mux(usesSecondRawRow, packed1(i), packed0(32 + i))
    }
    result
  }

  val aType = NeoMatDataType.aType(io.dataType)
  val bType = NeoMatDataType.bType(io.dataType)
  val aWords = MatOperandPacker.wordsFromStorageBytes(
    storageBytes(io.rawA0, io.rawA1, operandB = false), nPairs)
  val bWords = MatOperandPacker.wordsFromStorageBytes(
    storageBytes(io.rawB0, io.rawB1, operandB = true), nPairs)
  val aLanes = VecInit.tabulate(nPairs * 2)(lane => aWords(lane / 2)(lane % 2))
  val bLanes = VecInit.tabulate(nPairs * 2)(lane => bWords(lane / 2)(lane % 2))

  val unit = Module(new DPUnit(fracWidth))
  unit.io.s0_valid := io.valid
  unit.io.s0_mode_tf32 := NeoMatDataType.is16BitClass(aType)
  unit.io.s0_mode_fp14 := NeoMatDataType.is8BitClass(aType)
  unit.io.s0_mode_4bit := NeoMatDataType.is4BitClass(aType)
  unit.io.s0_mode_a_is_fp4 := NeoMatDataType.isFP4(aType)
  unit.io.s0_mode_b_is_fp4 := NeoMatDataType.isFP4(bType)
  unit.io.s0_mode_a_is_s4 := NeoMatDataType.isSInt4(aType)
  unit.io.s0_mode_b_is_s4 := NeoMatDataType.isSInt4(bType)
  unit.io.s0_acc_idx := 0.U
  unit.io.s0_acc_clear := true.B
  unit.io.s0_a := aLanes
  unit.io.s0_b := bLanes
  unit.io.s1_mul_a := RegEnable(DPUnitOperand.selectMultiplierOperand(
    aLanes,
    unit.io.s0_mode_tf32,
    unit.io.s0_mode_fp14,
    unit.io.s0_mode_a_is_fp4,
    unit.io.s0_mode_a_is_s4,
    leftOperand = true), io.valid)
  unit.io.s1_mul_b := RegEnable(DPUnitOperand.selectMultiplierOperand(
    bLanes,
    unit.io.s0_mode_tf32,
    unit.io.s0_mode_fp14,
    unit.io.s0_mode_b_is_fp4,
    unit.io.s0_mode_b_is_s4,
    leftOperand = false), io.valid)
  for (pair <- 0 until nPairs) {
    unit.io.s0_u4_scale_a(pair) := 0.S
    unit.io.s0_u4_scale_b(pair) := 0.S
  }
  unit.io.s4_u8_scale_a := 0.S
  unit.io.s4_u8_scale_b := 0.S

  io.outValid := unit.io.s7_valid
  io.outExp := unit.io.s7_exp
  io.outFrac := unit.io.s7_frac
}

class MatMixedDataTypeComputeSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoMat paired datatype compute path"

  private val latency = 7
  private val sumWidth = 32 + log2Ceil(16)

  private def paired(aBase: Int, bBase: Int): BigInt =
    BigInt(0x8000) | (BigInt(bBase) << 6) | BigInt(aBase)

  private def clearInputs(dut: MatMixedDataTypeComputeHarness): Unit = {
    dut.io.valid.poke(false.B)
    dut.io.dataType.poke(NeoMatDataType.bf16)
    Seq(dut.io.rawA0, dut.io.rawA1, dut.io.rawB0, dut.io.rawB1).foreach { row =>
      row.foreach(_.poke(0.U))
    }
  }

  private def runOnce(dut: MatMixedDataTypeComputeHarness,
                      dataType: BigInt, expected: Double): Unit = {
    dut.io.dataType.poke(dataType.U)
    dut.io.valid.poke(true.B)
    dut.clock.step()
    dut.io.valid.poke(false.B)
    dut.clock.step(latency - 1)
    dut.io.outValid.expect(true.B)
    val value = dut.io.outFrac.peekValue().asBigInt.toDouble *
      Math.pow(2.0, dut.io.outExp.peekValue().asBigInt.toDouble - (sumWidth - 2))
    assert(Math.abs(value - expected) < 1e-6,
      s"paired datatype result expected $expected, got $value")
  }

  it should "compute BF16 A times FP16 B" in {
    simulate(new MatMixedDataTypeComputeHarness) { dut =>
      clearInputs(dut)
      dut.io.rawA0(0).poke(0x80.U)
      dut.io.rawA0(1).poke(0x3f.U) // BF16 1.0
      dut.io.rawB0(0).poke(0x00.U)
      dut.io.rawB0(1).poke(0x40.U) // FP16 2.0
      runOnce(dut, paired(aBase = 0x12, bBase = 0x11), expected = 2.0)
    }
  }

  it should "compute signed INT8 A times unsigned INT8 B" in {
    simulate(new MatMixedDataTypeComputeHarness) { dut =>
      clearInputs(dut)
      dut.io.rawA0(0).poke(0xfe.U) // S8 -2
      dut.io.rawB0(0).poke(0x80.U) // U8 128
      runOnce(dut, paired(aBase = 0x08, bBase = 0x09), expected = -256.0)
    }
  }

  it should "compute TF16 A second-row data times E4M3 B" in {
    simulate(new MatMixedDataTypeComputeHarness) { dut =>
      clearInputs(dut)
      dut.io.rawA1(0).poke(0x00.U)
      dut.io.rawA1(1).poke(0x3c.U) // TF16/FP16 container 1.0, element 16
      dut.io.rawB0(16).poke(0x40.U) // E4M3 2.0, element 16
      runOnce(dut, paired(aBase = 0x0a, bBase = 0x04), expected = 2.0)
    }
  }

  it should "compute E2M1 A times signed INT4 B" in {
    simulate(new MatMixedDataTypeComputeHarness) { dut =>
      clearInputs(dut)
      dut.io.rawA0(0).poke(0x03.U) // E2M1 +1.5
      dut.io.rawB0(0).poke(0x0e.U) // S4 -2
      runOnce(dut, paired(aBase = 0x18, bBase = 0x19), expected = -3.0)
    }
  }

  it should "compute legacy SINT4 as equal signed INT4 operands" in {
    simulate(new MatMixedDataTypeComputeHarness) { dut =>
      clearInputs(dut)
      dut.io.rawA0(0).poke(0x0e.U) // S4 -2
      dut.io.rawB0(0).poke(0x03.U) // S4 +3
      runOnce(dut, NeoMatDataType.sint4.litValue, expected = -6.0)
    }
  }
}
