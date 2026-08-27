/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: MatOperandPacker storage-word encoding for MXFP8 and BF16 operands.
 * Notes: Add datatype cases only when the storage format is part of the current specification.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatOperandPackerHarness extends Module {
  val io = IO(new Bundle {
    val raw = Input(Vec(32, UInt(8.W)))
    val dataType = Input(UInt(NeoMatDataType.width.W))
    val storageWord0 = Output(UInt(32.W))
    val storageWord0B = Output(UInt(32.W))
  })

  val storageBytesA = MatOperandPacker.packStorageBytes(io.raw, io.dataType)
  val storageBytesB = MatOperandPacker.packStorageBytes(io.raw, io.dataType, operandB = true)
  val storageWordsA = MatOperandPacker.wordsFromStorageBytes(storageBytesA, dpPairs = 8)
  val storageWordsB = MatOperandPacker.wordsFromStorageBytes(storageBytesB, dpPairs = 8)

  io.storageWord0 := storageWordsA(0)(0)
  io.storageWord0B := storageWordsB(0)(0)
}

class MatOperandPackerSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "MatOperandPacker"

  private def clearRaw(dut: MatOperandPackerHarness): Unit = {
    dut.io.raw.foreach(_.poke(0.U))
    dut.io.dataType.poke(NeoMatDataType.bf16)
  }

  it should "store MXFP8 as unscaled FP14 words" in {
    simulate(new MatOperandPackerHarness) { dut =>
      clearRaw(dut)
      dut.io.raw(0).poke(0x38.U) // E4M3 +1.0, exponent 0 after bias removal.
      dut.io.raw(1).poke(0x40.U) // E4M3 +2.0, exponent 1 after bias removal.
      dut.io.dataType.poke(NeoMatDataType.mxfp8E4M3)

      dut.io.storageWord0.expect("h00408080".U)
    }
  }

  it should "expand BF16 raw bytes into TF32 storage words" in {
    simulate(new MatOperandPackerHarness) { dut =>
      clearRaw(dut)
      for (i <- 0 until 16) {
        dut.io.raw(i * 2).poke(0x80.U)
        dut.io.raw(i * 2 + 1).poke(0x3f.U)
      }
      dut.io.dataType.poke(NeoMatDataType.bf16)

      dut.io.storageWord0.expect("h00000400".U)
    }
  }

  it should "unpack paired S8 and U8 operands independently without precision loss" in {
    simulate(new MatOperandPackerHarness) { dut =>
      clearRaw(dut)
      dut.io.raw(0).poke(0x80.U)
      dut.io.raw(1).poke(0x80.U)
      val pairedS8U8 = 0x8000 | (0x09 << 6) | 0x08
      dut.io.dataType.poke(pairedS8U8.U)

      dut.io.storageWord0.expect("hc1c78080".U)
      dut.io.storageWord0B.expect("h01c78080".U)
    }
  }

  it should "decode paired BF16 and truncated FP16 operands independently" in {
    simulate(new MatOperandPackerHarness) { dut =>
      clearRaw(dut)
      // The same 0x3f80 container is BF16 1.0 and FP16 1.875.
      dut.io.raw(0).poke(0x80.U)
      dut.io.raw(1).poke(0x3f.U)
      val pairedBF16FP16 = 0x8000 | (0x11 << 6) | 0x12
      dut.io.dataType.poke(pairedBF16FP16.U)

      dut.io.storageWord0.expect("h00000400".U)
      dut.io.storageWord0B.expect("h00000780".U)
    }
  }

  it should "pack TF16 containers into two FP14 lanes per word" in {
    simulate(new MatOperandPackerHarness) { dut =>
      clearRaw(dut)
      // TF16 keeps the FP16 container: 0x3c00=1.0, 0x4000=2.0.
      dut.io.raw(0).poke(0x00.U)
      dut.io.raw(1).poke(0x3c.U)
      dut.io.raw(2).poke(0x00.U)
      dut.io.raw(3).poke(0x40.U)
      val pairedTF16E4M3 = 0x8000 | (0x04 << 6) | 0x0a
      dut.io.dataType.poke(pairedTF16E4M3.U)

      dut.io.storageWord0.expect("h00408080".U)
    }
  }
}
