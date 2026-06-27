package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MatOperandPackerHarness extends Module {
  val io = IO(new Bundle {
    val raw = Input(Vec(32, UInt(8.W)))
    val dataType = Input(UInt(NeoMatDataType.width.W))
    val scaleExp = Input(SInt(9.W))
    val scaleEnable = Input(Bool())
    val storageWord0 = Output(UInt(32.W))
    val scaledWord0 = Output(UInt(32.W))
  })

  val storageBytes = MatOperandPacker.packStorageBytes(io.raw, io.dataType)
  val storageWords = MatOperandPacker.wordsFromStorageBytes(storageBytes, dpPairs = 8)
  val scaledWords = MatOperandPacker.applyMXFP8Scale(storageWords, io.scaleExp, io.scaleEnable)

  io.storageWord0 := storageWords(0)(0)
  io.scaledWord0 := scaledWords(0)(0)
}

class MatOperandPackerSpec extends AnyFlatSpec with ChiselSim {
  behavior of "MatOperandPacker"

  private def clearRaw(dut: MatOperandPackerHarness): Unit = {
    dut.io.raw.foreach(_.poke(0.U))
    dut.io.dataType.poke(NeoMatDataType.bf16)
    dut.io.scaleExp.poke(0.S)
    dut.io.scaleEnable.poke(false.B)
  }

  it should "store MXFP8 as unscaled FP14 and add scale only on calc-side words" in {
    simulate(new MatOperandPackerHarness) { dut =>
      clearRaw(dut)
      dut.io.raw(0).poke(0x38.U) // E4M3 +1.0, exponent 0 after bias removal.
      dut.io.raw(1).poke(0x40.U) // E4M3 +2.0, exponent 1 after bias removal.
      dut.io.dataType.poke(NeoMatDataType.mxfp8E4M3)
      dut.io.scaleExp.poke(3.S)
      dut.io.scaleEnable.poke(false.B)

      dut.io.storageWord0.expect("h00408080".U)
      dut.io.scaledWord0.expect("h00408080".U)

      dut.io.scaleEnable.poke(true.B)
      dut.io.scaledWord0.expect("h01038080".U)
    }
  }

  it should "not scale canonical FP14 zero exponents" in {
    simulate(new MatOperandPackerHarness) { dut =>
      clearRaw(dut)
      dut.io.dataType.poke(NeoMatDataType.mxfp8E4M3)
      dut.io.scaleExp.poke(3.S)
      dut.io.scaleEnable.poke(true.B)

      dut.io.storageWord0.expect("h08200000".U)
      dut.io.scaledWord0.expect("h08200000".U)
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
}
