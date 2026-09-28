/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: real MatTop Conv/ConvA last-index packing and CSR-write non-interference.
 */
package rvtng.neomat

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

class MatTopConvPackSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = NeoMatTestSupport.smallMatTopParams
  private lazy val compiled = compileCached(
    cacheKey = "neomat-mat-top-mat-command",
    module = new MatTopMatCommandHarness(params)
  )

  private def init(dut: MatTopMatCommandHarness): Unit = {
    dut.io.instReq.valid.poke(false.B)
    dut.io.instReq.bits.instWord.poke(0.U)
    dut.io.instReq.bits.rs1Data.poke(0.U)
    dut.io.instReq.bits.rs2Data.poke(0.U)
    dut.io.instReq.bits.rdData.poke(0.U)
    dut.io.instResp.ready.poke(true.B)
    dut.io.sbComp.ready.poke(true.B)
    dut.io.uramIfs.foreach { ch =>
      ch.a.ready.poke(true.B)
      ch.d.valid.poke(false.B)
      ch.d.bits.id.poke(0.U)
      ch.d.bits.data.foreach(_.foreach(_.poke(0.U)))
    }
  }

  private def write(dut: MatTopMatCommandHarness, offset: Int, value: BigInt): Unit = {
    dut.io.instReq.bits.instWord.poke(NeoMatTestSupport.matCsrInstWord(0, offset).U)
    dut.io.instReq.bits.rdData.poke(value.U)
    dut.io.instReq.valid.poke(true.B)
    dut.io.instReq.ready.expect(true.B)
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
    dut.taskGenCmdValid.expect(false.B)
    dut.clock.step()
  }

  behavior of "MatTop Conv command packing"

  it should "preserve Conv and ConvA terminal indices from unit through maximum shapes" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    val scenarios = for {
      (format, kGroup) <- Seq(NeoMatDataType.bf16.litValue -> 16,
        NeoMatDataType.fp8E4M3.litValue -> 32, NeoMatDataType.fp4.litValue -> 128)
      accumulate <- Seq(false, true)
      // Raw CSR last indices in offset order C, Wi, Hi, Wo, Ho, Wk, Hk, Co.
      (shape, indices) <- Seq(
        "unit" -> Seq.fill(8)(0),
        "two-elements" -> Seq.fill(8)(1),
        "mixed" -> Seq(15, 16, 4, 8, 2, 1, 1, 7),
        "full-group" -> Seq(kGroup - 1, params.cM - 1, 0, params.cM - 1,
          0, 0, 0, params.cN - 1),
        "group-tail" -> Seq(kGroup, params.cM, 1, params.cM, 1, 1, 1, params.cN),
        "full-tile" -> Seq(kGroup * params.sK - 1, params.cM * params.sM - 1,
          0, params.cM * params.sM - 1, 0, 0, 0, params.cN * params.sN - 1),
        "tile-tail" -> Seq(kGroup * params.sK, params.cM * params.sM,
          1, params.cM * params.sM, 1, 1, 1, params.cN * params.sN),
        "maximum" -> Seq.fill(8)(0xfffff))
    } yield s"$shape format=$format accumulate=$accumulate" -> { dut: MatTopMatCommandHarness =>
      init(dut)
      indices.zipWithIndex.foreach { case (last, offset) => write(dut, offset, last) }
      for ((offset, value) <- Seq(8 -> 32, 9 -> 544, 10 -> 32, 11 -> 64,
          12 -> 128, 13 -> 64, 14 -> 576, 24 -> 0, 25 -> 0, 26 -> 1,
          27 -> 1, 28 -> 1, 29 -> 1, 30 -> 32, 31 -> 544)) write(dut, offset, value)
      write(dut, 18, format)
      dut.io.instReq.bits.instWord.poke(NeoMatTestSupport.convTaskInstWord(0, accumulate).U)
      dut.io.instReq.bits.rs1Data.poke(0x10.U)
      dut.io.instReq.bits.rs2Data.poke(0x1000.U)
      dut.io.instReq.bits.rdData.poke(0x2000.U)
      dut.io.instReq.valid.poke(true.B)
      dut.io.instReq.ready.expect(true.B)
      dut.clock.step()
      dut.io.instReq.valid.poke(false.B)
      dut.taskGenCmdValid.expect(true.B)
      dut.taskGenCmdReady.expect(true.B)
      val dimensions = Seq(dut.taskGenTaskCi, dut.taskGenTaskWi, dut.taskGenTaskHi,
        dut.taskGenTaskWo, dut.taskGenTaskHo, dut.taskGenTaskWk, dut.taskGenTaskHk,
        dut.taskGenTaskCo)
      dimensions.zip(indices).foreach { case (field, last) => field.expect(last.U) }
      dut.taskGenMMA.expect(accumulate.B)
      dut.taskGenDataType.expect(format.U)
      dut.taskGenABase.expect(0x10.U)
      dut.taskGenBBase.expect(0x1000.U)
      dut.taskGenCBase.expect(0x2000.U)
      dut.taskGenWiStride.expect(32.U)
      dut.taskGenHiStride.expect(544.U)
      dut.taskGenWkStride.expect(32.U)
      dut.taskGenHkStride.expect(64.U)
      dut.taskGenCoStride.expect(128.U)
      dut.taskGenWoStride.expect(64.U)
      dut.taskGenHoStride.expect(576.U)
      dut.taskGenStrideH.expect(1.U)
      dut.taskGenStrideW.expect(1.U)
      dut.taskGenDilationH.expect(1.U)
      dut.taskGenDilationW.expect(1.U)
      dut.taskGenPadU.expect(0.U)
      dut.taskGenPadL.expect(0.U)
      // Every shape enters the normal task path, including all-zero encodings.
      dut.io.finish.expect(false.B)
      dut.clock.step()
      dut.io.finish.expect(false.B)
    }
    compiled.runParallel(scenarios: _*)
  }
}
