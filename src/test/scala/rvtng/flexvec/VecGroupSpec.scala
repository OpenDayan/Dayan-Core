package rvtng.flexvec

import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class VecGroupSpec extends AnyFlatSpec with ChiselSim {
  behavior of "VecGroup"

  it should "elaborate with four sub-cores" in {
    simulate(new VecGroup(VecParams(
      maxInstCount = 16,
      maxInflightBlock = 2,
      maxThreadCount = 4,
      maxVecSubCore = 4
    ), groupId = 0)) { _ => }
  }
}
