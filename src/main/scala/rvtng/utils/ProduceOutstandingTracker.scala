package rvtng.utils

import chisel3._
import chisel3.util._

object ProduceOutstandingTracker {
  val UnitCount = 4
  val Mat = 0
  val FlexVec = 1
  val Dma = 2
  val Macro = 3
}

class ProduceOutstandingStatus extends Bundle {
  val mat = UInt(8.W)
  val vec = UInt(8.W)
  val dma = UInt(8.W)
  val macroUnit = UInt(8.W)
  val total = UInt(8.W)
}

/** Counts accepted produce instructions until their unit completion response. */
class ProduceOutstandingTracker extends Module {
  import ProduceOutstandingTracker._

  val io = IO(new Bundle {
    val issue = Input(Vec(UnitCount, Bool()))
    val response = Input(Vec(UnitCount, Bool()))
    val status = Output(new ProduceOutstandingStatus)
  })

  private val counts = RegInit(VecInit(Seq.fill(UnitCount)(0.U(8.W))))

  for (unit <- 0 until UnitCount) {
    when(io.issue(unit) && !io.response(unit)) {
      assert(counts(unit) =/= 255.U,
        "Produce outstanding count overflowed its 8-bit status field")
      when(counts(unit) =/= 255.U) {
        counts(unit) := counts(unit) + 1.U
      }
    }.elsewhen(io.response(unit) && !io.issue(unit)) {
      assert(counts(unit) =/= 0.U,
        "Produce completion arrived without an outstanding produce instruction")
      when(counts(unit) =/= 0.U) {
        counts(unit) := counts(unit) - 1.U
      }
    }
  }

  private val totalWide = counts.map(_.pad(10)).reduce(_ + _)
  assert(totalWide <= 255.U,
    "Total produce outstanding count overflowed its 8-bit status field")

  io.status.mat := counts(Mat)
  io.status.vec := counts(FlexVec)
  io.status.dma := counts(Dma)
  io.status.macroUnit := counts(Macro)
  io.status.total := totalWide(7, 0)
}
