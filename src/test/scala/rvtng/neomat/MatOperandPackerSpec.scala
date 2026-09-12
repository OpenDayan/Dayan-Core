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

class MatTf32PackerHarness extends Module {
  val io = IO(new Bundle {
    val raw = Input(Vec(8, UInt(32.W)))
    val words = Output(Vec(16, UInt(32.W)))
  })
  val dataType = NeoMatDataType.pairedBases(NeoMatDataType.tf32Base, NeoMatDataType.tf32Base)
  io.words := MatOperandPacker.packStorageBytes(
    io.raw.asUInt.asTypeOf(Vec(32, UInt(8.W))), dataType).asUInt.asTypeOf(io.words)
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

  it should "preserve finite TF32 values and truncate only extra FP32 fraction bits" in {
    simulate(new MatTf32PackerHarness) { dut =>
      // Sweep every ten-bit fraction, both signs, and exponent boundaries.
      // The numerical oracle decodes IEEE Float and the internal format independently.
      val tf32Words = for {
        sign <- Seq(0L, 1L)
        exp <- Seq(0, 1, 63, 126, 127, 190, 253, 254)
        frac <- 0 until 1024
      } yield (sign << 31) | (exp.toLong << 23) | (frac.toLong << 13)
      val random = new scala.util.Random(0x32)
      val fp32Words = tf32Words.map(word => word | (1 + random.nextInt(8191)))
      var checked = 0
      for (words <- Seq(tf32Words, fp32Words); batch <- words.grouped(8)) {
        dut.io.raw.zip(batch).foreach { case (port, word) => port.poke(BigInt(word).U) }
        dut.clock.step()
        dut.io.words.take(8).zip(batch).foreach { case (port, raw) =>
          val packed = port.peek().litValue.toLong
          val expBits = ((packed >>> 16) & 511).toInt
          val exp = if (expBits >= 256) expBits - 512 else expBits
          val frac = (packed & 2047).toDouble
          val actual = (if ((packed & 0x80000000L) != 0) -1 else 1) *
            Math.scalb(frac / 1024.0, exp)
          val expected = java.lang.Float.intBitsToFloat((raw & 0xffffe000L).toInt).toDouble
          assert(actual == expected, s"raw=0x${raw.toHexString}: got $actual expected $expected")
          assert((packed & 0x80000000L) == (raw & 0x80000000L), "sign changed")
          assert((packed & 0x7e00f800L) == 0, "reserved internal bits must be zero")
          checked += 1
        }
        dut.io.words.drop(8).foreach(_.expect(0.U))
      }
      assert(checked == 32768)
      println(s"TF32_PACKER finite_values_checked=$checked")
    }
  }
}
