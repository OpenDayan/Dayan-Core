/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: complete-array parameter contracts, resource budgets, and local leaf configurations.
 * Notes: Expected resource values are independent snapshots of the supported shapes.
 */
package rvtng.neomat

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import rvtng.neouram.URAMParms

class MatParametersSpec extends AnyFlatSpec with Matchers {
  private val uramParams = URAMParms()

  private def params(cM: Int, cN: Int): MatParams = MatParams(
    cM = cM,
    cN = cN,
    cK = 32,
    uramParms = uramParams
  )

  behavior of "NeoMat parameters"

  it should "keep architectural TCSR widths independent of memory and local shapes" in {
    val p = MatParams()
    p.MNKWidth shouldBe 20
    p.tcsr shouldBe MatTcsrParams(20, 20, 8)
    p.addrWidth shouldBe 21
    p.copy(uramParms = URAMParms(uramBank = 16)).tcsr shouldBe p.tcsr
    val local = MatTaskParams(addrWidth = 8, tcsr = MatTcsrParams(mnkWidth = 12))
    local.MNKWidth shouldBe 12
    local.tcsr.strideWidth shouldBe 20
    local.tcsr.convCtrlWidth shouldBe 8
    intercept[IllegalArgumentException] { MatTcsrParams(mnkWidth = 0) }
    intercept[IllegalArgumentException] { MatTcsrParams(strideWidth = 33) }
    intercept[IllegalArgumentException] { MatTcsrParams(convCtrlWidth = 0) }
  }
  it should "change fill bandwidth without changing payload capacity" in {
    val p = params(4, 8).copy(aReadPorts = Some(4), bReadPorts = Some(4))
    p.a.baseTransactionCount shouldBe 1
    p.a.storageBankCount shouldBe 8
    p.b.baseTransactionCount shouldBe 2
    p.b.storageBankCount shouldBe 16
    intercept[IllegalArgumentException] { MatOperandParams(4, 32, 8, 32) }
    intercept[IllegalArgumentException] { MatOperandParams(6, 32, 4, 32) }
    intercept[IllegalArgumentException] { params(12, 8) }
    intercept[IllegalArgumentException] { params(4, 8).copy(aReadPorts = Some(3)) }
  }

  it should "derive exact ports, transactions, and tile banks for supported shapes" in {
    val expected = Seq(
      (16, 8, 8, 8, 32, 16),
      (8, 8, 4, 8, 16, 16),
      (4, 8, 2, 8, 8, 16)
    )

    expected.foreach { case (cM, cN, aPorts, bPorts, aBanks, bBanks) =>
      val p = params(cM, cN)
      val a = p.a
      val b = p.b

      p.cK shouldBe 32
      a.portCount shouldBe aPorts
      a.baseTransactionCount shouldBe 2
      a.maxTransactionCount shouldBe 4
      a.positionWidth shouldBe 2
      a.storageBankCount shouldBe aBanks

      b.portCount shouldBe bPorts
      b.baseTransactionCount shouldBe 1
      b.maxTransactionCount shouldBe 2
      b.positionWidth shouldBe 1
      b.storageBankCount shouldBe bBanks
    }
  }

  it should "preserve scale, C packing, and collector resource budgets" in {
    // cM, cN, A scale words, C row bytes, blocks/tile, C read entries,
    // result blocks buffered, arithmetic lanes, collector drain, column alignment.
    val expected = Seq(
      (16, 8, 2, 32, 4, 16, 32, 32, 12, 1),
      (8, 8, 1, 32, 2, 8, 16, 32, 4, 1),
      (4, 8, 1, 32, 1, 4, 8, 32, 0, 1)
    )
    expected.foreach { case (m, n, scaleWords, rowBytes, blocks,
        cReads, resultDepth, arithmeticLanes, collectorDrain, alignment) =>
      val p = params(m, n)
      p.a.slotCount shouldBe 32
      p.b.slotCount shouldBe 32
      p.aScale.ownerCount shouldBe 32
      p.bScale.ownerCount shouldBe 32
      p.aScale.wordCount shouldBe scaleWords
      p.bScale.wordCount shouldBe 1
      p.aScale.ownerBytes shouldBe scaleWords * 32
      p.c.rowBytes shouldBe rowBytes
      p.c.blocksPerTile shouldBe blocks
      p.c.readTransactionCount shouldBe cReads
      p.c.resultQueueDepth shouldBe resultDepth
      p.c.arithmeticLaneCount shouldBe arithmeticLanes
      p.collectorDrainCycles shouldBe collectorDrain
      (p.dpa.tileCols - 1) shouldBe alignment
      p.bufferedResultTiles shouldBe 8
    }
  }

  it should "derive the physical address width from the supplied URAM" in {
    val memory = URAMParms(uramBank = 16, uramBankSize = 1024 * 32)
    val p = MatParams(uramParms = memory)
    p.addrWidth shouldBe 19
    p.channelWidth shouldBe 32
    p.copy(uramParms = URAMParms()).addrWidth shouldBe 21
  }

  it should "reject invalid complete configurations immediately" in {
    intercept[IllegalArgumentException] { MatParams(cK = 16) }
    intercept[IllegalArgumentException] { MatParams().copy(cK = 64) }
    intercept[IllegalArgumentException] { MatParams(sM = 1, sN = 1) }
    intercept[IllegalArgumentException] { MatParams(sK = 3) }
    intercept[IllegalArgumentException] { MatParams(cN = 2) }
    intercept[IllegalArgumentException] { MatParams(cM = 8, cN = 4) }
    intercept[IllegalArgumentException] { MatResultParams(8, 4, 4, 32, 8, 4) }
    intercept[IllegalArgumentException] { MatParams(bReadPorts = Some(0)) }
    intercept[IllegalArgumentException] { MatParams(uramParms = URAMParms(uramWord = 16)) }
    intercept[IllegalArgumentException] { MatParams(wF = 26) }
    intercept[IllegalArgumentException] { MatParams(tcsrBanks = 4) }
    intercept[IllegalArgumentException] { MatParams(tcsrBanks = 12) }
    intercept[IllegalArgumentException] { MatParams(uramParms = URAMParms(uramBank = 1, uramBankSize = 32)) }
  }

  it should "allow explicit local shapes without pretending they are executable arrays" in {
    val local = MatTaskParams(addrWidth = 8, sM = 1, sN = 1, sK = 1,
      cM = 1, cN = 1, cK = 1, channelWidth = 1)
    local.countATile shouldBe 1
    val payload = MatOperandParams(lanes = 1, slotCount = 2, portCount = 1, portBytes = 1)
    payload.storageBankCount shouldBe 2
    payload.maxTransactionCount shouldBe 2
    // The generic scale reader can exercise four-position sidebands independently
    // of the array's one/two-word scale storage implementation.
    MatScaleParams(lanes = 32, ownerCount = 8).positionWidth shouldBe 2
  }
}
