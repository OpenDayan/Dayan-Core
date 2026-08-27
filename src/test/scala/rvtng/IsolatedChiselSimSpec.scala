package rvtng

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.utils.SramQueueV3

import scala.collection.mutable

class IsolatedChiselSimSpec extends AnyFlatSpec with IsolatedChiselSim {
  behavior of "IsolatedChiselSim"

  private def field(owner: AnyRef, suffix: String) = {
    val result = owner.getClass.getDeclaredFields
      .find(_.getName.endsWith(suffix))
      .getOrElse(throw new NoSuchFieldException(s"${owner.getClass.getName} $suffix"))
    result.setAccessible(true)
    result
  }

  private def mbistNodeCount: Int =
    field(xs.utils.mbist.Mbist, "globalNodes")
      .get(xs.utils.mbist.Mbist)
      .asInstanceOf[Seq[_]]
      .size

  private def sramDefinitionCount: Int =
    field(xs.utils.sram.SramProto, "defMap")
      .get(xs.utils.sram.SramProto)
      .asInstanceOf[mutable.Map[_, _]]
      .size

  it should "release module-holding registries after every simulation" in {
    for (_ <- 0 until 2) {
      simulate(new SramQueueV3(UInt(8.W), entries = 4, hasMbist = true, suffix = "_isolation")) { dut =>
        assert(mbistNodeCount > 0)
        assert(sramDefinitionCount > 0)
        xs.utils.FileRegisters.add("isolation-probe.txt", dut.toString)
        assert(xs.utils.FileRegisters.files.nonEmpty)
      }

      assert(mbistNodeCount == 0)
      assert(sramDefinitionCount == 0)
      assert(xs.utils.FileRegisters.files.isEmpty)
    }
  }
}
