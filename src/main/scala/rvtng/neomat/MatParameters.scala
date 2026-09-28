package rvtng.neomat

import chisel3.util.log2Ceil
import rvtng.neouram.URAMParms
import rvtng.utils.Context

/** Storage/protocol formats, independent of the DPArray pipeline. */
object MatProtocol {
  // Base K payload accepted by the current MAT packer, measured in bytes.
  final val BaseKBytes = 32
  final val ResultElementBytes = 4
  final val ScaleGroupsPerWord = 4
  final val ScaleLanesPerWord = 8
  final val ScaleWordBytes = 32
  final val ScaleReadPorts = 1
}

/** Arguments that actually select hardware in the existing DPArrayTop API.
  * cK is retained for API compatibility; its implementation is still fixed.
  * This descriptor does not claim that arbitrary argument combinations work.
  */
case class DpaHardwareParams(
  cM: Int, cN: Int, cK: Int,
  bM: Int = 4, bN: Int = 4, fracWidth: Int = 32, numRegs: Int = 4
) {
  require(Seq(cM, cN, cK, bM, bN, fracWidth, numRegs).forall(_ > 0))
  require(cM % bM == 0 && cN % bN == 0)
  val tileRows: Int = cM / bM
  val tileCols: Int = cN / bN
}

/** Observed interface contract of the current, unchanged DPA implementation.
  * These values describe hardware, not knobs that retime it. DpaContractSpec
  * checks real data, input phases, recurrence and collector events against them.
  * The four-cycle issue interval is the supported MAT schedule, not a claim
  * that shorter recurrence is impossible in the underlying accumulator.
  */
object DpaContract {
  final val resultLatency = 7
  final val u8ScaleOffset = 4
  final val u4ScaleOffset = 0
  final val rowHopCycles = 1
  final val columnHopCycles = 1
  final val accumulatorCount = 4
  final val supportedAccIssueInterval = 4
  final val collectorSlots = 4

  val accumulatorIndexBits: Int = log2Ceil(accumulatorCount)
  def aInputOffset(row: Int, hw: DpaHardwareParams): Int = row / hw.bM * rowHopCycles
  def bInputOffset(col: Int, hw: DpaHardwareParams): Int = col / hw.bN * columnHopCycles
  def columnOutputOffset(col: Int): Int = col * columnHopCycles
  def columnAlignmentCycles(col: Int, hw: DpaHardwareParams): Int =
    columnOutputOffset(hw.tileCols - 1) - columnOutputOffset(col)
  def collectorTailCycles(hw: DpaHardwareParams): Int = (hw.tileRows - 1) * collectorSlots
  def collectorBlocks(hw: DpaHardwareParams): Int = hw.tileRows * collectorSlots
}

/** Architectural TCSR widths, independent of the physical URAM address bus. */
case class MatTcsrParams(
  mnkWidth: Int = 20,
  strideWidth: Int = 20,
  convCtrlWidth: Int = 8
) {
  require(Seq(mnkWidth, strideWidth, convCtrlWidth).forall(w => w > 0 && w <= 32))
}

/** Command shapes and interface widths shared by task generators and leaves.
  * This interface does not imply that a complete DPArray can execute the shape.
  */
trait MatTaskConfig {
  def addrWidth: Int
  def tcsr: MatTcsrParams
  final def MNKWidth: Int = tcsr.mnkWidth
  def sM: Int
  def sN: Int
  def sK: Int
  def cM: Int
  def cN: Int
  def cK: Int
  def wE: Int
  def wF: Int
  def channelWidth: Int // Bytes, including in standalone leaf configurations.
  def tcsrBanks: Int
  def uramParms: URAMParms
  def aScale: MatScaleParams
  def bScale: MatScaleParams
  def resultRowsPerBlock: Int

  final def log2SM: Int = log2Ceil(sM)
  final def log2SN: Int = log2Ceil(sN)
  final def log2SK: Int = log2Ceil(sK)
  final def log2CM: Int = log2Ceil(cM)
  final def log2CN: Int = log2Ceil(cN)
  final def log2CK: Int = log2Ceil(cK)
  final def countATile: Int = sM * sK
  final def countBTile: Int = sN * sK
  final def countCTile: Int = sM * sN
  final def log2CountATile: Int = log2Ceil(countATile)
  final def log2CountBTile: Int = log2Ceil(countBTile)
  final def log2CountCTile: Int = log2Ceil(countCTile)
  final def scaleEntryWidth: Int = math.max(1, math.max(log2CountATile, log2CountBTile))
}

/** Explicit local shape for independently instantiated task generators/leaves.
  * Complete arrays use MatParams, which additionally validates the execution contract.
  */
case class MatTaskParams(
  addrWidth: Int = 20, tcsr: MatTcsrParams = MatTcsrParams(),
  sM: Int = 2, sN: Int = 2, sK: Int = 16,
  cM: Int = 16, cN: Int = 8, cK: Int = MatProtocol.BaseKBytes,
  wE: Int = 9, wF: Int = 25,
  channelWidth: Int = 32, tcsrBanks: Int = 16,
  uramParms: URAMParms = URAMParms(),
  resultRowsPerBlock: Int = 4
) extends MatTaskConfig {
  require(Seq(addrWidth, MNKWidth, sM, sN, sK, cM, cN, cK,
    wE, wF, channelWidth, tcsrBanks, resultRowsPerBlock).forall(_ > 0))
  val aScale: MatScaleParams = MatScaleParams(cM, countATile)
  val bScale: MatScaleParams = MatScaleParams(cN, countBTile)
}

/** One operand's storage and load interface. Capacity is independent of bandwidth. */
case class MatOperandParams(lanes: Int, slotCount: Int, portCount: Int, portBytes: Int) {
  require(Seq(lanes, slotCount, portCount, portBytes).forall(_ > 0))
  require(lanes % portCount == 0,
    "Payload read ports must divide the physical lane count.")
  require((slotCount & (slotCount - 1)) == 0, "Operand slot count must be a power of two.")
  val slotIdWidth: Int = log2Ceil(slotCount)
  val tileBytes: Int = lanes * portBytes
  val beatBytes: Int = portCount * portBytes
  val baseTransactionCount: Int = lanes / portCount
  val maxTransactionCount: Int = 2 * baseTransactionCount
  val positionWidth: Int = math.max(1, log2Ceil(maxTransactionCount))
  // Narrow/wide storage has two banks per physical lane.
  val storageBankCount: Int = 2 * lanes
}

/** Packed scales bound to payload slots; four K groups share each owner. */
case class MatScaleParams(lanes: Int, ownerCount: Int) {
  import MatProtocol._
  require(lanes > 0)
  require(ownerCount > 0 && (ownerCount & (ownerCount - 1)) == 0)
  val ownerIdWidth: Int = math.max(1, log2Ceil(ownerCount))
  val wordCount: Int = (lanes + ScaleLanesPerWord - 1) / ScaleLanesPerWord
  val positionWidth: Int = math.max(1, log2Ceil(wordCount))
  val trackPosition: Boolean = wordCount > 1
  val ownerBytes: Int = wordCount * ScaleWordBytes
  val refCountWidth: Int = log2Ceil(ScaleGroupsPerWord + 1)
  val wordOffsetBits: Int = log2Ceil(ScaleWordBytes)
}

/** Shared C memory packing, collector units and post-process storage capacity. */
case class MatResultParams(
  rows: Int, cols: Int, slotCount: Int, wordBytes: Int, bufferedTiles: Int,
  rowsPerBlock: Int
) {
  import MatProtocol._
  require(Seq(rows, cols, slotCount, wordBytes, bufferedTiles).forall(_ > 0))
  require(rowsPerBlock > 0 && (rowsPerBlock & (rowsPerBlock - 1)) == 0)
  require(rows % rowsPerBlock == 0, "Collector results require complete row blocks.")
  val rowBytes: Int = cols * ResultElementBytes
  require((wordBytes & (wordBytes - 1)) == 0 && (rowBytes & (rowBytes - 1)) == 0)
  require(rowBytes == wordBytes,
    "Each FP32 C row must occupy one complete URAM word.")
  val blocksPerTile: Int = rows / rowsPerBlock
  val tileBytes: Int = rows * rowBytes
  val wordOffsetBits: Int = log2Ceil(wordBytes)
  val readTransactionCount: Int = blocksPerTile * slotCount
  val readPositionWidth: Int = math.max(1, log2Ceil(readTransactionCount))
  val writeTransactionCount: Int = blocksPerTile
  val blockPositionWidth: Int = math.max(1, log2Ceil(blocksPerTile))
  val resultQueueDepth: Int = bufferedTiles * blocksPerTile
  val arithmeticLaneCount: Int = rowsPerBlock * cols
}

/** Complete NeoMat configuration. All derived configurations are validated eagerly. */
case class MatParams(
  tcsr: MatTcsrParams = MatTcsrParams(),
  sM: Int = 2, sN: Int = 2, sK: Int = 16,
  cM: Int = 16, cN: Int = 8, cK: Int = MatProtocol.BaseKBytes,
  wE: Int = 9, wF: Int = 25,
  aReadPorts: Option[Int] = None,
  bReadPorts: Option[Int] = None,
  tcsrBanks: Int = 16,
  uramParms: URAMParms = URAMParms(),
  implTarget: String = "ASIC" // ASIC / FPGA / EMU / FASTSIM
) extends MatTaskConfig {
  import MatProtocol._
  val addrWidth: Int = uramParms.addrWidth
  val channelWidth: Int = uramParms.uramWord
  val dpa: DpaHardwareParams = DpaHardwareParams(cM, cN, cK)
  override val resultRowsPerBlock: Int = dpa.bM
  // Keep the K configuration entry while explicitly checking the current datapath limit.
  require(cK == BaseKBytes,
    "NeoMat currently supports only cK=32; configurable K packing and DPUnit lanes are not implemented yet.")
  require(Seq(MNKWidth, sM, sN, sK, wE, wF, tcsrBanks).forall(_ > 0))
  require(Seq(sM, sN, sK).forall(n => (n & (n - 1)) == 0),
    "Tile slot addressing requires power-of-two residency dimensions.")
  require(Set(4, 8, 16).contains(cM) && cN == 8,
    "NeoMat supports cM=4,8,16 and cN=8.")
  require(countCTile == DpaContract.collectorSlots &&
    countCTile == DpaContract.accumulatorCount && dpa.numRegs == DpaContract.collectorSlots,
    "MAT C slots must match the current DPA accumulator and collector interface.")
  // Every C slot occupies a physical phase, including masked slots.
  require(countCTile >= DpaContract.supportedAccIssueInterval,
    "The fixed C-slot schedule must satisfy the supported DPA accumulator issue interval.")
  require(tcsrBanks >= Context.logicalTcsrGroups && tcsrBanks <= 64 &&
    (tcsrBanks & (tcsrBanks - 1)) == 0,
    "NeoMat TCSR banks must be a power of two between the logical group count and 64.")
  require(channelWidth == BaseKBytes && channelWidth == ScaleWordBytes,
    "NeoMat payload and packed-scale interfaces require 32-byte URAM words.")
  private val alignedHalfBlockBits: Int = dpa.bM * dpa.bN * (wE + wF)
  require(alignedHalfBlockBits <= 68 * 8,
    "Column alignment must fit one converted 4x4 half-block.")

  // A is reused across N tiles. Workloads with little N reuse can select more ports.
  val a: MatOperandParams = MatOperandParams(cM, countATile, aReadPorts.getOrElse(cM / 2), channelWidth)
  val b: MatOperandParams = MatOperandParams(cN, countBTile, bReadPorts.getOrElse(cN), channelWidth)
  val aScale: MatScaleParams = MatScaleParams(a.lanes, a.slotCount)
  val bScale: MatScaleParams = MatScaleParams(b.lanes, b.slotCount)
  // Buffer two cohorts of C tiles, independent of the physical DPTile count.
  val bufferedResultTiles: Int = 2 * countCTile
  val c: MatResultParams = MatResultParams(cM, cN, countCTile, channelWidth,
    bufferedResultTiles, resultRowsPerBlock)
  require(addrWidth > c.wordOffsetBits, "C hazard tags must retain at least one address bit.")
  val collectorDrainCycles: Int = DpaContract.collectorTailCycles(dpa)
}
