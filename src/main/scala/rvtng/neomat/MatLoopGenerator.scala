package rvtng.neomat

import chisel3._
import chisel3.util._

/** Ordered nested-loop core.
  *
  * Callers choose the number, meaning, and order of dimensions. Dimension zero
  * is the innermost loop. `limits` returns each dimension's inclusive last
  * ordinal and may depend on any current counter, which supports tail-dependent
  * inner bounds without baking convolution dimensions into the loop engine.
  *
  * Each iterator keeps one base per loop level, following neovec.LoopGenerator.
  * When an outer dimension advances, its next base is published directly to
  * every inner level, so the leaf iterator is a register rather than an address
  * adder tree.
  */
object MatLoopGenerator {
  final case class Result(
      counters: Seq[UInt],
      iterators: Seq[UInt],
      lasts: Seq[Bool],
      last: Bool
  )

  def apply(
      start: Bool,
      advance: Bool,
      numDims: Int,
      counterWidth: Int,
      inits: Seq[UInt],
      strides: Seq[Seq[UInt]]
  )(
      limits: Seq[UInt] => Seq[UInt]
  ): Result = {
    require(numDims > 0)
    require(counterWidth > 0)
    require(strides.length == numDims)
    strides.foreach(row => require(row.length == inits.length))

    val counterRegs = Reg(Vec(numDims, UInt(counterWidth.W)))
    val counters = (0 until numDims).map(counterRegs(_))
    val dimLimits = limits(counters)
    require(dimLimits.length == numDims)

    val lasts = counters.zip(dimLimits).map { case (counter, limit) =>
      counter === limit
    }
    val carryInto = Wire(Vec(numDims, Bool()))
    carryInto(0) := advance
    for (dim <- 1 until numDims) {
      carryInto(dim) := carryInto(dim - 1) && lasts(dim - 1)
    }
    val advanceDim = (0 until numDims).map { dim =>
      carryInto(dim) && !lasts(dim)
    }

    when(start) {
      counterRegs.foreach(_ := 0.U)
    }.elsewhen(advance) {
      for (dim <- 0 until numDims) {
        when(carryInto(dim)) {
          counterRegs(dim) := Mux(lasts(dim), 0.U, counterRegs(dim) + 1.U)
        }
      }
    }

    val iteratorOutputs = inits.indices.map { base =>
      val levels = Reg(Vec(numDims, inits(base).cloneType))
      val nextAtDim = Wire(Vec(numDims, inits(base).cloneType))
      for (dim <- 0 until numDims) {
        nextAtDim(dim) := levels(dim) + strides(dim)(base)
      }

      when(start) {
        levels.foreach(_ := inits(base))
      }.otherwise {
        for (level <- 0 until numDims) {
          val selects = advanceDim.slice(level, numDims)
          when(VecInit(selects).asUInt.orR) {
            levels(level) := Mux1H(selects.zip(
              (level until numDims).map(nextAtDim(_))
            ))
          }
        }
      }
      levels(0)
    }

    Result(counters, iteratorOutputs, lasts, VecInit(lasts).asUInt.andR)
  }
}

/** Shared power-of-two task geometry, independent of loop ordering.
  * All task dimensions are inclusive logical last indices.
  */
final class MatLoopBounds(
    matParams: MatTaskConfig,
    dataType: UInt,
    taskCi: UInt,
    taskCo: UInt,
    taskWo: UInt
) {
  private def scaled(value: UInt, shift: Int): UInt =
    (value << shift)(matParams.MNKWidth - 1, 0)

  private val operandType = NeoMatDataType.aType(dataType)
  private val wideK = NeoMatDataType.is4BitClass(operandType)
  private val halfK = NeoMatDataType.is16BitClass(operandType)
  // cK describes base bytes: 16-bit, 8-bit and 4-bit compute groups cover
  // cK/2, cK and 4*cK logical elements. Storage-container width is separate.

  val ciGroupLast: UInt = Mux(wideK,
    taskCi >> (matParams.log2CK + 2),
    Mux(halfK, taskCi >> (matParams.log2CK - 1), taskCi >> matParams.log2CK))
  val ciTileLast: UInt = ciGroupLast >> matParams.log2SK
  val ciTailSubLast: UInt = ciGroupLast & (matParams.sK - 1).U

  val wGroupLast: UInt = taskWo >> matParams.log2CM
  val wTileLast: UInt = wGroupLast >> matParams.log2SM
  val wTailSubLast: UInt = wGroupLast & (matParams.sM - 1).U

  val coGroupLast: UInt = taskCo >> matParams.log2CN
  val coTileLast: UInt = coGroupLast >> matParams.log2SN
  val coTailSubLast: UInt = coGroupLast & (matParams.sN - 1).U

  def subCiLast(ciTileOrdinal: UInt): UInt =
    Mux(ciTileOrdinal === ciTileLast, ciTailSubLast, (matParams.sK - 1).U)

  def subWLast(wTileOrdinal: UInt): UInt =
    Mux(wTileOrdinal === wTileLast, wTailSubLast, (matParams.sM - 1).U)

  def subCoLast(coTileOrdinal: UInt): UInt =
    Mux(coTileOrdinal === coTileLast, coTailSubLast, (matParams.sN - 1).U)

  def ciTileValue(ordinal: UInt): UInt = Mux(wideK,
    scaled(ordinal, matParams.log2SK + matParams.log2CK + 2),
    Mux(halfK,
      scaled(ordinal, matParams.log2SK + matParams.log2CK - 1),
      scaled(ordinal, matParams.log2SK + matParams.log2CK)))

  def subCiValue(ordinal: UInt): UInt = Mux(wideK,
    scaled(ordinal, matParams.log2CK + 2),
    Mux(halfK,
      scaled(ordinal, matParams.log2CK - 1),
      scaled(ordinal, matParams.log2CK)))

  def wTileValue(ordinal: UInt): UInt =
    scaled(ordinal, matParams.log2SM + matParams.log2CM)

  def coTileValue(ordinal: UInt): UInt =
    scaled(ordinal, matParams.log2SN + matParams.log2CN)

  def activeWBlock(wTileOrdinal: UInt): UInt = {
    val wBlock = matParams.sM * matParams.cM
    Mux(wTileOrdinal === wTileLast,
      (taskWo & (wBlock - 1).U) +& 1.U,
      wBlock.U)
  }

  def activeCoBlock(coTileOrdinal: UInt): UInt = {
    val coBlock = matParams.sN * matParams.cN
    Mux(coTileOrdinal === coTileLast,
      (taskCo & (coBlock - 1).U) +& 1.U,
      coBlock.U)
  }
}

object MatLoopBounds {
  private def isPow2(value: Int): Boolean =
    value > 0 && (value & (value - 1)) == 0

  def apply(
      matParams: MatTaskConfig,
      dataType: UInt,
      taskCi: UInt,
      taskCo: UInt,
      taskWo: UInt
  ): MatLoopBounds = {
    require(isPow2(matParams.sM) && isPow2(matParams.sN) && isPow2(matParams.sK))
    require(matParams.cK >= 2, "K groups must contain a complete 16-bit element.")
    require(isPow2(matParams.cM) && isPow2(matParams.cN) && isPow2(matParams.cK))
    new MatLoopBounds(matParams, dataType, taskCi, taskCo, taskWo)
  }
}
