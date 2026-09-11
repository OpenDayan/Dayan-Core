package rvtng.neomat

import chisel3._
import chisel3.util._

/** Calc fields needed by the physical C-slot scheduler. Operand ownership and
  * the remaining compute control stay with the command in MatExec.
  */
class MatCalcIssueReq(matParams: MatParams) extends Bundle {
  val regC = UInt(matParams.log2CountCTile.W)
  val cSlotMask = UInt(matParams.countCTile.W)
  val writeback = Bool()
}

/** Turns Calc requests into physical C0..C3 phases without buffering commands.
  * A calc handshake launches the caller's operand read on the same cycle.
  * Dummy tokens and cohort descriptors are also emitted at the issue boundary;
  * the caller aligns dummyWriteback with its SRAM response before MatDpa.
  */
class MatCalcTaskIssue(matParams: MatParams) extends Module {
  val io = IO(new Bundle {
    val calc = Flipped(Decoupled(new MatCalcIssueReq(matParams)))
    val dummyWriteback = Output(Bool())
    val cohort = Decoupled(new MatDpaCohort(matParams))
  })

  private val collectorDrainCycles = matParams.collectorDrainCycles

  // -------------------------------------------------------------------------
  // Four-phase C-slot framer
  // -------------------------------------------------------------------------
  // Every reduction cohort occupies physical phases C0..C3.  Real phases
  // consume Calc commands; tail phases are local bubbles.  On the final round
  // those bubbles become dummy collector tokens without touching Tile/Scale
  // registers, producer credits, ppAlloc, or matExecEvent.
  val slotPhase = RegInit(0.U(matParams.log2CountCTile.W))
  val cohortActive = RegInit(false.B)
  val cohortMaskReg = RegInit(0.U(matParams.countCTile.W))
  val cohortWritebackReg = RegInit(false.B)

  val activeCohortMask = Mux(cohortActive, cohortMaskReg, io.calc.bits.cSlotMask)
  val activeCohortWriteback = Mux(cohortActive, cohortWritebackReg, io.calc.bits.writeback)
  val phaseIsReal = activeCohortMask(slotPhase)

  // DPTile consumes four collector tokens in S0..S3, then drains through the
  // remaining states.  A later writeback cohort may not reach the collector
  // during this fixed tail; ordinary reduction work may continue.
  val collectorCooldown = RegInit(0.U(math.max(1, log2Ceil(collectorDrainCycles + 1)).W))

  val canStartCohort = !activeCohortWriteback ||
    (collectorCooldown === 0.U && io.cohort.ready)
  val realPhaseAdvance = phaseIsReal && io.calc.valid && (cohortActive || canStartCohort)
  val dummyPhaseAdvance = !phaseIsReal &&
    Mux(cohortActive, true.B, io.calc.valid && canStartCohort)
  val slotAdvance = realPhaseAdvance || dummyPhaseAdvance

  io.calc.ready := phaseIsReal && (cohortActive || canStartCohort)

  when(!cohortActive && io.calc.valid) {
    chisel3.assert(io.calc.bits.cSlotMask.orR,
      "A systolic C-slot cohort must contain at least one real slot.")
  }
  when(io.calc.fire) {
    chisel3.assert(io.calc.bits.cSlotMask === activeCohortMask,
      "All real Calc commands in a cohort must carry the same cSlotMask.")
    chisel3.assert(io.calc.bits.writeback === activeCohortWriteback,
      "All real Calc commands in a cohort must agree on writeback phase.")
    chisel3.assert(io.calc.bits.regC === slotPhase,
      "Real Calc command arrived out of fixed C0..C3 phase order.")
    chisel3.assert(phaseIsReal, "A real Calc fired in a masked-off C phase.")
  }

  when(!cohortActive && slotAdvance) {
    cohortMaskReg := io.calc.bits.cSlotMask
    cohortWritebackReg := io.calc.bits.writeback
  }
  when(slotAdvance) {
    when(slotPhase === (matParams.countCTile - 1).U) {
      slotPhase := 0.U
      cohortActive := false.B
    }.otherwise {
      slotPhase := slotPhase + 1.U
      cohortActive := true.B
    }
  }

  // Publish metadata at the first physical phase.  The four tokens may be
  // separated by arbitrary real-command stalls and the first output can drain
  // before phase 3 is admitted.
  val finalCohortStart = !cohortActive && slotAdvance && activeCohortWriteback
  val finalCohortEnd = slotAdvance &&
    slotPhase === (matParams.countCTile - 1).U && activeCohortWriteback
  io.cohort.valid := finalCohortStart
  io.cohort.bits.cSlotMask := activeCohortMask
  chisel3.assert(!(finalCohortStart && collectorCooldown =/= 0.U),
    "A new collector cohort started during the previous drain window.")

  when(finalCohortEnd) {
    collectorCooldown := collectorDrainCycles.U
  }.elsewhen(collectorCooldown =/= 0.U) {
    collectorCooldown := collectorCooldown - 1.U
  }

  val collectorTokenCount = RegInit(0.U(log2Ceil(matParams.countCTile + 1).W))
  when(slotAdvance && activeCohortWriteback) {
    when(slotPhase === (matParams.countCTile - 1).U) {
      chisel3.assert(collectorTokenCount === (matParams.countCTile - 1).U,
        "A writeback cohort must contain exactly four collector tokens.")
      collectorTokenCount := 0.U
    }.otherwise {
      collectorTokenCount := collectorTokenCount + 1.U
    }
  }

  // Observe recurrence independently of admission control. The fixed C-slot
  // phases provide the spacing; history advances through stalls and dummy phases.
  class CFireHistory extends Bundle {
    val valid = Bool()
    val regC = UInt(matParams.log2CountCTile.W)
  }
  private val accHistoryCycles = DpaContract.supportedAccIssueInterval - 1
  require(accHistoryCycles > 0)
  val cFireHistory = RegInit(VecInit(Seq.fill(accHistoryCycles)(0.U.asTypeOf(new CFireHistory))))
  for (idx <- cFireHistory.indices.reverse) {
    if (idx == 0) {
      cFireHistory(idx).valid := io.calc.fire
      cFireHistory(idx).regC := io.calc.bits.regC
    } else {
      cFireHistory(idx) := cFireHistory(idx - 1)
    }
  }
  val cBankConflict = VecInit(cFireHistory.map { old =>
    old.valid && old.regC === io.calc.bits.regC
  }).asUInt.orR

  chisel3.assert(!(io.calc.fire && cBankConflict),
    "A C bank was reused before the DPA issue interval elapsed.")

  io.dummyWriteback := dummyPhaseAdvance && activeCohortWriteback
}
