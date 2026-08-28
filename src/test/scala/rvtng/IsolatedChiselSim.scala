package rvtng

import org.scalatest.TestSuite

/** Compatibility name for tests written before [[ParallelChiselSim]]. */
trait IsolatedChiselSim extends ParallelChiselSim { this: TestSuite => }
