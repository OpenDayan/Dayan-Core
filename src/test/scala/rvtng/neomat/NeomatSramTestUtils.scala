/*
 * NeoMat Chisel test metadata
 * Tier: Support harness
 * Covers: process-global XS-Utils SRAM/MBIST registry reset between ChiselSim elaborations.
 * Notes: Keep registry reflection centralized here and pair it with rvtng.IsolatedChiselSim.
 */
package rvtng.neomat

import scala.collection.mutable

object NeomatSramTestUtils {
  def resetSramProtoDefinitions(): Unit = {
    val field = xs.utils.sram.SramProto.getClass.getDeclaredFields
      .find(_.getName.endsWith("defMap"))
      .getOrElse(throw new NoSuchFieldException("SramProto defMap"))
    field.setAccessible(true)
    field.get(xs.utils.sram.SramProto).asInstanceOf[mutable.Map[_, _]].clear()

    // XS-Utils keeps MBIST elaboration nodes globally so that pipeline levels
    // can collect SRAMs created below them. ChiselSim elaborates several DUTs
    // in one JVM, where nodes left by a standalone MatExec/MatTop probe would
    // otherwise be bored into the next, unrelated DUT.
    val mbistNodes = xs.utils.mbist.Mbist.getClass.getDeclaredFields
      .find(_.getName.endsWith("globalNodes"))
      .getOrElse(throw new NoSuchFieldException("Mbist globalNodes"))
    mbistNodes.setAccessible(true)
    mbistNodes.set(xs.utils.mbist.Mbist, Seq.empty)

    xs.utils.sram.SramHelper.restartIndexing()
    xs.utils.sram.SramHelper.sramCtrlQueue.clear()
  }
}
