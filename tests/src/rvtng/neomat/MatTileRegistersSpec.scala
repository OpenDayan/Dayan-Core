package rvtng.neomat

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

class MatTileRegistersSpec extends AnyFlatSpec with ChiselScalatestTester {
  private val params = MatParams(
    addrWidth = 8,
    MNKWidth = 8,
    sM = 1,
    sN = 1,
    sK = 1,
    cM = 16,
    cN = 1,
    cK = 1,
    busChannel = 8,
    channelWidth = 1
  )

  behavior of "MatTileRegisters"

  it should "apply wiValidMask to the upper transaction lanes as well" in {
    test(new MatTileRegisters(params, log2CountXTile = 1, dataWidth = 16))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.re.poke(false.B)
      dut.io.regId.poke(0.U)
      dut.io.cmdIn.valid.poke(false.B)
      dut.io.busReq.ready.poke(true.B)
      dut.io.busResp.foreach { resp =>
        resp.valid.poke(false.B)
        resp.regId.poke(0.U)
        resp.position.poke(0.U)
        resp.data.foreach(_.poke(0.U))
      }

      dut.io.cmdIn.bits.regId.poke(0.U)
      dut.io.cmdIn.bits.addr.poke(0.U)
      dut.io.cmdIn.bits.stride.poke(1.U)
      dut.io.cmdIn.bits.swizzle.poke(0.U)
      dut.io.cmdIn.bits.zeroPad.hiValid.poke(true.B)
      dut.io.cmdIn.bits.zeroPad.wiValidMask.poke("h00ff".U)

      dut.io.cmdIn.valid.poke(true.B)
      while (!dut.io.cmdIn.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.cmdIn.valid.poke(false.B)

      for (c <- 0 until params.busChannel) {
        dut.io.busResp(c).valid.poke(true.B)
        dut.io.busResp(c).regId.poke(0.U)
        dut.io.busResp(c).position.poke(0.U)
        dut.io.busResp(c).data(0).poke((c + 1).U)
      }
      dut.clock.step()

      for (c <- 0 until params.busChannel) {
        dut.io.busResp(c).valid.poke(true.B)
        dut.io.busResp(c).regId.poke(0.U)
        dut.io.busResp(c).position.poke(1.U)
        dut.io.busResp(c).data(0).poke((c + 17).U)
      }
      dut.clock.step()

      dut.io.busResp.foreach(_.valid.poke(false.B))

      dut.io.re.poke(true.B)
      dut.io.regId.poke(0.U)
      dut.clock.step()

      for (idx <- 0 until 8) {
        dut.io.data(idx).expect((idx + 1).U)
      }
      for (idx <- 8 until 16) {
        dut.io.data(idx).expect(0.U)
      }
    }
  }
}
