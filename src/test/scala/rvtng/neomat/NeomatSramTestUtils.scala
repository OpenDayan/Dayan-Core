/*
 * NeoMat Chisel test metadata
 * Tier: Support harness
 * Covers: process-global XS-Utils SRAM/MBIST registry reset between ChiselSim elaborations.
 * Notes: Keep registry reflection centralized here and pair it with rvtng.ParallelChiselSim.
 */
package rvtng.neomat

import scala.collection.mutable

object NeomatSramTestUtils {
  private def field(owner: AnyRef, suffix: String) = {
    val result = owner.getClass.getDeclaredFields
      .find(_.getName.endsWith(suffix))
      .getOrElse(throw new NoSuchFieldException(s"${owner.getClass.getName} $suffix"))
    result.setAccessible(true)
    result
  }

  private def clearMutableField(owner: AnyRef, suffix: String): Unit = {
    field(owner, suffix).get(owner) match {
      case collection: mutable.Clearable => collection.clear()
      case value =>
        throw new IllegalStateException(
          s"${owner.getClass.getName} $suffix is not clearable: ${value.getClass.getName}"
        )
    }
  }

  private def setField(owner: AnyRef, suffix: String, value: Any): Unit =
    field(owner, suffix).set(owner, value)

  private def optionalScalaObject(className: String): Option[AnyRef] =
    try {
      val cls = Class.forName(className)
      Some(cls.getField("MODULE$").get(null).asInstanceOf[AnyRef])
    } catch {
      case _: ClassNotFoundException => None
    }

  private def clearOptionalMutableField(className: String, suffix: String): Unit =
    optionalScalaObject(className).foreach(clearMutableField(_, suffix))

  def resetElaborationState(): Unit = {
    clearMutableField(xs.utils.sram.SramProto, "defMap")

    setField(xs.utils.mbist.Mbist, "globalNodes", Seq.empty)
    setField(xs.utils.mbist.MbistPipeline, "uniqueId", 0)

    xs.utils.FileRegisters.files = Nil

    clearOptionalMutableField("xs.utils.verilog.ClockGate$", "teBoringQueue")
    clearOptionalMutableField("xs.utils.verilog.ClockGate$", "hashModulesHasCgen")
    clearOptionalMutableField("DebugSignals$", "globalSignalMap")
    clearOptionalMutableField("xs.utils.ChiselDB$", "table_map")
    clearOptionalMutableField("xs.utils.Constantin$", "initMap")
    optionalScalaObject("xs.utils.debug.HardwareAssertion$").foreach { owner =>
      setField(owner, "hwaSeq", Seq.empty)
      setField(owner, "gid", 0)
      clearMutableField(owner, "hashToCountMap")
    }

    xs.utils.sram.SramHelper.restartIndexing()
    xs.utils.sram.SramHelper.sramCtrlQueue.clear()
    rvtng.utils.RVTIntPlacer.clear()
    rvtng.utils.RVTPerfPlacer.clear()
    clearMutableField(rvtng.utils.ClockGate, "teQueue")
  }

  def resetSramProtoDefinitions(): Unit = resetElaborationState()
}
