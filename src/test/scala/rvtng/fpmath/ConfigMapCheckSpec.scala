package rvtng.debug

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class ConfigMapCheckSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "ConfigMapCheck"

  it should "show what's in configMap" in {
    println(s"=== ConfigMap keys: ${configMap.keys.mkString(", ")} ===")
    println(s"=== emitVcd: ${configMap.getOptional[String]("emitVcd")} ===")
    println(s"=== foo: ${configMap.getOptional[String]("foo")} ===")
    // Create a minimal module just to trigger settings evaluation
    simulate(new Module {
      val io = IO(new Bundle {})
    }) { dut => }
  }
}
