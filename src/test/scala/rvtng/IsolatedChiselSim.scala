package rvtng

import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.{BeforeAndAfterEach, TestSuite}

/** Isolates XS-Utils' process-global SRAM/MBIST elaboration registries between tests. */
trait IsolatedChiselSim extends ChiselSim with BeforeAndAfterEach { this: TestSuite =>
  override protected def beforeEach(): Unit = {
    neomat.NeomatSramTestUtils.resetSramProtoDefinitions()
    super.beforeEach()
  }
}
