package rvtng.neomat

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

class MatLoopBoundsHarness(p: MatTaskConfig) extends Module {
  val io = IO(new Bundle {
    val dataType = Input(UInt(16.W))
    val ci = Input(UInt(p.MNKWidth.W))
    val co = Input(UInt(p.MNKWidth.W))
    val wo = Input(UInt(p.MNKWidth.W))
    val ciOrdinal = Input(UInt(p.MNKWidth.W))
    val coOrdinal = Input(UInt(p.MNKWidth.W))
    val wOrdinal = Input(UInt(p.MNKWidth.W))
    val subCiOrdinal = Input(UInt(p.MNKWidth.W))
    val ciGroupLast = Output(UInt(p.MNKWidth.W))
    val ciTileLast = Output(UInt(p.MNKWidth.W))
    val subCiLast = Output(UInt(p.MNKWidth.W))
    val coTileLast = Output(UInt(p.MNKWidth.W))
    val wTileLast = Output(UInt(p.MNKWidth.W))
    val activeCo = Output(UInt((p.MNKWidth + 1).W))
    val activeW = Output(UInt((p.MNKWidth + 1).W))
    val ciValue = Output(UInt(p.MNKWidth.W))
    val subCiValue = Output(UInt(p.MNKWidth.W))
  })
  val bounds = MatLoopBounds(p, io.dataType, io.ci, io.co, io.wo)
  io.ciGroupLast := bounds.ciGroupLast
  io.ciTileLast := bounds.ciTileLast
  io.subCiLast := bounds.subCiLast(io.ciOrdinal)
  io.coTileLast := bounds.coTileLast
  io.wTileLast := bounds.wTileLast
  io.activeCo := bounds.activeCoBlock(io.coOrdinal)
  io.activeW := bounds.activeWBlock(io.wOrdinal)
  io.ciValue := bounds.ciTileValue(io.ciOrdinal)
  io.subCiValue := bounds.subCiValue(io.subCiOrdinal)
}

class MatLoopBoundsSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "MAT logical terminal-index geometry"

  it should "preserve unit, full, partial and maximum dimensions for every K class" in {
    val p = MatTaskParams(addrWidth = 21, cM = 16, cN = 8, cK = 32, sK = 2)
    simulate(new MatLoopBoundsHarness(p)) { dut =>
      // Expected geometry follows the operation class, including mixed storage containers.
      val formats = Seq(0x02 -> 16, 0x03 -> 16, 0x04 -> 32, 0x06 -> 32,
        0x08 -> 128, 0x09 -> 128, 0x18 -> 128,
        (0x8000 | (0x12 << 6) | 0x10) -> 16,
        (0x8000 | (0x04 << 6) | 0x0a) -> 32)
      val maxCount = 1 << 20
      for {
        (format, kGroup) <- formats
        k <- Seq(1, kGroup, kGroup + 1, kGroup * 2, kGroup * 2 + 1, maxCount)
        m <- Seq(1, 16, 17, 32, 33, maxCount)
        n <- Seq(1, 8, 9, 16, 17, maxCount)
      } {
        val ciTile = (k - 1) / (kGroup * 2)
        val coTile = (n - 1) / 16
        val wTile = (m - 1) / 32
        val subCi = ((k - 1) / kGroup) % 2
        dut.io.dataType.poke(format.U)
        dut.io.ci.poke((k - 1).U)
        dut.io.co.poke((n - 1).U)
        dut.io.wo.poke((m - 1).U)
        dut.io.ciOrdinal.poke(ciTile.U)
        dut.io.coOrdinal.poke(coTile.U)
        dut.io.wOrdinal.poke(wTile.U)
        dut.io.subCiOrdinal.poke(subCi.U)
        withClue(s"format=$format M=$m N=$n K=$k: ") {
          dut.io.ciGroupLast.expect(((k - 1) / kGroup).U)
          dut.io.ciTileLast.expect(ciTile.U)
          dut.io.subCiLast.expect(subCi.U)
          dut.io.coTileLast.expect(coTile.U)
          dut.io.wTileLast.expect(wTile.U)
          dut.io.activeCo.expect(((n - 1) % 16 + 1).U)
          dut.io.activeW.expect(((m - 1) % 32 + 1).U)
          dut.io.ciValue.expect((ciTile * kGroup * 2).U)
          dut.io.subCiValue.expect((subCi * kGroup).U)
        }
        if (ciTile > 0) {
          dut.io.ciOrdinal.poke(0.U)
          dut.io.subCiLast.expect(1.U)
        }
        if (coTile > 0) {
          dut.io.coOrdinal.poke(0.U)
          dut.io.activeCo.expect(16.U)
        }
        if (wTile > 0) {
          dut.io.wOrdinal.poke(0.U)
          dut.io.activeW.expect(32.U)
        }
      }
    }
  }
}
