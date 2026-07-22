/*
 * NeoMat Chisel test metadata
 * Tier: Regression
 * Covers: MatExec writeback pairing with MatPostProcess stores for a four-result script.
 * Notes: Keep as a minimal integration guard until a broader execution/writeback scenario owns this path.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MatExecPostProcessPairProbeSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim with Matchers {
  private val params = MatParams(
    addrWidth = 20,
    MNKWidth = 16,
    sM = 2,
    sN = 2,
    sK = 16,
    cM = 8,
    cN = 8,
    cK = 32
  )

  private val fp32One = BigInt("3f800000", 16)
  private val fp32Two = BigInt("40000000", 16)
  private val fp32Four = BigInt("40800000", 16)
  private val fp32Eight = BigInt("41000000", 16)

  private def captureWrites(dut: MatExecPostProcessPairProbe): Seq[(BigInt, BigInt)] = {
    dut.io.busWFire.zipWithIndex.flatMap {
      case (fire, idx) if fire.peek().litToBoolean =>
        val baseAddr = dut.io.busWAddr(idx).peek().litValue
        val data = dut.io.busWData(idx).peek().litValue
        (0 until (params.channelWidth / 4)).flatMap { wordIdx =>
          val word = (data >> (wordIdx * 32)) & BigInt("ffffffff", 16)
          Option.when(word != 0)(baseAddr + wordIdx * 4, word)
        }
      case _ => Seq.empty
    }
  }

  behavior of "MatExecPostProcessPairProbe"

  it should "pair four MatExec writebacks with four postprocess stores" in {
    NeomatSramTestUtils.resetSramProtoDefinitions()
    simulate(new MatExecPostProcessPairProbe(params)) { dut =>
      dut.io.start.poke(false.B)
      dut.clock.step(2)

      dut.io.start.poke(true.B)
      val writesPerPpCmd = (params.cM * params.cN * 4) / params.channelWidth
      val expectedWriteFires = writesPerPpCmd * 4
      var writeFires = 0
      var nonZeros = Vector.empty[(BigInt, BigInt)]
      var cycles = 0
      while ((!dut.io.done.peek().litToBoolean || writeFires < expectedWriteFires) && cycles < 300) {
        nonZeros ++= captureWrites(dut)
        writeFires += dut.io.busWFire.count(_.peek().litToBoolean)
        dut.clock.step()
        cycles += 1
      }
      cycles should be < 300

      writeFires shouldBe expectedWriteFires
      nonZeros should contain theSameElementsAs Seq(
        (BigInt("20dc", 16), fp32One),
        (BigInt("20fc", 16), fp32Four),
        (BigInt("22dc", 16), fp32Two),
        (BigInt("22fc", 16), fp32Eight)
      )
    }
  }
}
