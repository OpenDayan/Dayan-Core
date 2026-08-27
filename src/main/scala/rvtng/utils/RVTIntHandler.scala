package rvtng.utils

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import rvtng.top.{TensorInst, TensorResp}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable

class RVTIntRequest extends Bundle {
  val valid = Bool()
  val info = UInt(RVTIntHandler.InfoWidth.W)
}

class RVTComplexIntRequest(val reasonCount: Int) extends Bundle {
  require(reasonCount > 0, s"RVT interrupt reason count must be positive, got $reasonCount")

  val valid = Vec(reasonCount, Bool())
  val info = UInt(RVTIntHandler.InfoWidth.W)
}

object RVTIntPlacer {
  val SourceRegisterStages = 1

  private case class PlacedInt(name: String, valid: Bool, info: UInt)

  private val intList = mutable.ListBuffer.empty[PlacedInt]

  def apply(name: String, valid: Bool, info: UInt): Unit =
    place(Seq(name), Seq(valid), info)

  def apply(name: String, valids: Seq[Bool], info: UInt): Unit = {
    require(valids.nonEmpty, s"RVT interrupt source '$name' must have at least one reason")
    apply(valids.indices.map(index => s"${name}_$index"), valids, info)
  }

  def apply(names: Seq[String], valids: Seq[Bool], info: UInt): Unit = {
    require(names.nonEmpty, "RVT complex interrupt source must have at least one reason")
    require(
      names.size == valids.size,
      s"RVT interrupt source has ${names.size} names but ${valids.size} valid signals"
    )
    place(names, valids, info)
  }

  def apply(name: String, request: RVTIntRequest): Unit =
    apply(name, request.valid, request.info)

  def apply(name: String, request: RVTComplexIntRequest): Unit =
    apply(name, request.valid.toSeq, request.info)

  def apply(names: Seq[String], request: RVTComplexIntRequest): Unit =
    apply(names, request.valid.toSeq, request.info)

  def Apply(name: String, valid: Bool, info: UInt): Unit =
    apply(name, valid, info)

  def Apply(name: String, valids: Seq[Bool], info: UInt): Unit =
    apply(name, valids, info)

  def Apply(names: Seq[String], valids: Seq[Bool], info: UInt): Unit =
    apply(names, valids, info)

  def Apply(name: String, request: RVTIntRequest): Unit =
    apply(name, request)

  def Apply(name: String, request: RVTComplexIntRequest): Unit =
    apply(name, request)

  def Apply(names: Seq[String], request: RVTComplexIntRequest): Unit =
    apply(names, request)

  private def place(names: Seq[String], valids: Seq[Bool], info: UInt): Unit = synchronized {
    require(
      names.forall(_.nonEmpty),
      "RVT interrupt source name must not be empty"
    )
    require(
      names.distinct.size == names.size,
      s"RVT interrupt source names must be unique: ${names.mkString(", ")}"
    )
    names.foreach { name =>
      require(
        !intList.exists(_.name == name),
        s"RVT interrupt source '$name' has already been registered"
      )
    }
    require(
      info.getWidth <= RVTIntHandler.InfoWidth,
      s"RVT interrupt source '${names.head}' info must be at most ${RVTIntHandler.InfoWidth} bits, got ${info.getWidth}"
    )
    require(
      intList.size + names.size <= (1 << RVTIntHandler.SourceIdWidth),
      s"RVT interrupt source count exceeds ${1 << RVTIntHandler.SourceIdWidth}"
    )

    // Capture at the source before crossing hierarchy through BoringUtils.
    // Multiple reasons from one placement share the info snapshot taken with
    // their valid vector, preserving the original atomic request semantics.
    val registeredValids = valids.map(valid => RegNext(valid, false.B))
    val registeredInfo = RegEnable(
      info.pad(RVTIntHandler.InfoWidth),
      0.U(RVTIntHandler.InfoWidth.W),
      valids.reduce(_ || _)
    )

    names.zip(registeredValids).foreach { case (name, valid) =>
      intList += PlacedInt(name, valid, registeredInfo)
    }
  }

  def clear(): Unit = synchronized {
    intList.clear()
  }

  def placed: Seq[String] = synchronized {
    intList.map(_.name).toSeq
  }

  def sourceMap: Seq[(Int, String)] =
    placed.zipWithIndex.map { case (name, sourceId) => sourceId -> name }

  def exportCsv(path: Path): Unit =
    RVTIntHandler.writeSourceMapCsv(path, sourceMap)

  def exportCsv(path: String): Unit = exportCsv(Paths.get(path))

  def writeCsv(path: Path): Unit = exportCsv(path)

  def writeCsv(path: String): Unit = exportCsv(path)

  private[utils] def snapshot: Seq[(String, Bool, UInt)] = synchronized {
    intList.map(source => (source.name, source.valid, source.info)).toSeq
  }
}

object RVTIntHandler {
  val InfoWidth = 32
  val SourceIdWidth = 16
  val RecordWidth = SourceIdWidth + InfoWidth
  val RecordCount = 16
  val DefaultPipelineStages = 3
  val UnitId = 5

  val ControlAddress = 0
  val EarliestBaseAddress = 1
  val RecentBaseAddress = EarliestBaseAddress + RecordCount
  val LastRecordAddress = RecentBaseAddress + RecordCount - 1
  val InterruptCountAddress = LastRecordAddress + 1
  val LastAddress = InterruptCountAddress

  val ClearPendingBit = 0

  def apply(name: String, valid: Bool, info: UInt): Unit =
    RVTIntPlacer(name, valid, info)

  def apply(name: String, valids: Seq[Bool], info: UInt): Unit =
    RVTIntPlacer(name, valids, info)

  def apply(names: Seq[String], valids: Seq[Bool], info: UInt): Unit =
    RVTIntPlacer(names, valids, info)

  def apply(name: String, request: RVTIntRequest): Unit =
    RVTIntPlacer(name, request)

  def apply(name: String, request: RVTComplexIntRequest): Unit =
    RVTIntPlacer(name, request)

  def apply(names: Seq[String], request: RVTComplexIntRequest): Unit =
    RVTIntPlacer(names, request)

  def clearSources(): Unit = RVTIntPlacer.clear()

  def exportCsv(path: Path): Unit = RVTIntPlacer.exportCsv(path)

  def exportCsv(path: String): Unit = RVTIntPlacer.exportCsv(path)

  private[utils] def writeSourceMapCsv(
      path: Path,
      sourceMap: Seq[(Int, String)]
  ): Unit = {
    Option(path.getParent).foreach(Files.createDirectories(_))
    val rows = sourceMap.map { case (sourceId, name) =>
      s"$sourceId,${escapeCsv(name)}"
    }
    val csv = ("source_id,source_name" +: rows).mkString("", "\n", "\n")
    Files.writeString(path, csv, StandardCharsets.UTF_8)
  }

  private def escapeCsv(value: String): String = {
    val escaped = value.replace("\"", "\"\"")
    if (value.exists(ch => ch == ',' || ch == '\"' || ch == '\n' || ch == '\r'))
      s"\"$escaped\""
    else
      escaped
  }
}

object RVTGlobalControlStatusRegisters {
  val UnitId = RVTIntHandler.UnitId
  val ControlAddress = RVTIntHandler.ControlAddress
  val EarliestBaseAddress = RVTIntHandler.EarliestBaseAddress
  val RecentBaseAddress = RVTIntHandler.RecentBaseAddress
  val LastRecordAddress = RVTIntHandler.LastRecordAddress
  val InterruptCountAddress = RVTIntHandler.InterruptCountAddress
  val ProduceOutstandingAddress = InterruptCountAddress + 1
  val LastAddress = ProduceOutstandingAddress
}

/**
  * Provides global status together with pulse interrupts from [[RVTIntPlacer]].
  *
  * Register address 0 is control/status. Writing bit 0 clears pending; a
  * concurrently accepted interrupt takes precedence. Addresses 1 through 16
  * contain the first 16 accepted interrupts. Addresses 17 through 32 contain
  * the latest 16 accepted interrupts in chronological order. Address 33 is a
  * read-only 48-bit count of all source pulses, including requests discarded
  * by same-cycle arbitration. Address 34 reports per-unit and total outstanding
  * produce instruction counts.
  *
  * Every registered valid/info pair is captured by a source-local register
  * before crossing hierarchy through BoringUtils. `pipelineStages` adds
  * handler-local stages after that boundary; the default is three.
  *
  * Status layout:
  *   - bit 0: pending
  *   - bits 8:4: earliest record count
  *   - bits 13:9: recent record count
  *   - bits 17:14: recent physical write pointer
  */
class RVTGlobalControlStatusRegisters(
    val pipelineStages: Int = RVTIntHandler.DefaultPipelineStages)
    extends Module {
  import RVTIntHandler._

  require(pipelineStages >= 0, s"RVT interrupt pipeline stages must be non-negative, got $pipelineStages")

  val totalPipelineStages: Int = RVTIntPlacer.SourceRegisterStages + pipelineStages

  private val sources = RVTIntPlacer.snapshot

  val sourceNames: Seq[String] = sources.map(_._1)
  val sourceMap: Seq[(Int, String)] =
    sourceNames.zipWithIndex.map { case (name, sourceId) => sourceId -> name }

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val interrupt = IO(Output(Bool()))
  val produceOutstanding = IO(Input(new ProduceOutstandingStatus))

  private val sourceValids = sources.map { case (_, valid, _) =>
    val source = BoringUtils.bore(valid)
    if (pipelineStages == 0) source
    else ShiftRegister(source, pipelineStages, false.B, true.B)
  }
  private val sourceInfos = sources.map { case (_, _, info) =>
    val source = BoringUtils.bore(info)
    if (pipelineStages == 0) source
    else ShiftRegister(source, pipelineStages, 0.U(InfoWidth.W), true.B)
  }

  private val accepted = sourceValids.reduceOption(_ || _).getOrElse(false.B)
  private val acceptedRecord = WireDefault(0.U(RecordWidth.W))

  if (sources.nonEmpty) {
    val selectedOH = PriorityEncoderOH(VecInit(sourceValids).asUInt)
    val selectedInfo = Mux1H(selectedOH.asBools.zip(sourceInfos))
    val selectedId = Wire(UInt(SourceIdWidth.W))
    selectedId := OHToUInt(selectedOH)
    acceptedRecord := Cat(selectedId, selectedInfo)
  }

  private val earliestRecords = RegInit(
    VecInit(Seq.fill(RecordCount)(0.U(RecordWidth.W)))
  )
  private val recentRecords = RegInit(
    VecInit(Seq.fill(RecordCount)(0.U(RecordWidth.W)))
  )
  private val earliestCount = RegInit(0.U(log2Ceil(RecordCount + 1).W))
  private val recentCount = RegInit(0.U(log2Ceil(RecordCount + 1).W))
  private val recentWritePtr = RegInit(0.U(log2Ceil(RecordCount).W))
  private val pending = RegInit(false.B)
  private val interruptCount = RegInit(0.U(48.W))

  private val validCount =
    if (sourceValids.nonEmpty) PopCount(VecInit(sourceValids)) else 0.U(1.W)

  private val response = Wire(Decoupled(new TensorResp))
  instResp <> Queue(response, entries = 2, pipe = false, flow = false)

  private val requestAddress = instReq.bits.instWord(22, 13)
  private val requestIsRead = instReq.bits.instWord(12)
  private val clearPending =
    instReq.fire && !requestIsRead && requestAddress === ControlAddress.U &&
      instReq.bits.rdData(ClearPendingBit)

  instReq.ready := !requestIsRead || response.ready
  response.valid := instReq.valid && requestIsRead
  response.bits.rd := instReq.bits.instWord(11, 7)
  response.bits.data := 0.U

  private val status = Cat(
    0.U(46.W),
    recentWritePtr,
    recentCount,
    earliestCount,
    0.U(3.W),
    pending
  )

  when(requestAddress === ControlAddress.U) {
    response.bits.data := status
  }

  for (index <- 0 until RecordCount) {
    when(requestAddress === (EarliestBaseAddress + index).U) {
      response.bits.data := earliestRecords(index)
    }
  }

  private val recentReadIndex =
    (requestAddress - RecentBaseAddress.U)(log2Ceil(RecordCount) - 1, 0)
  private val recentOldest = Mux(recentCount === RecordCount.U, recentWritePtr, 0.U)
  private val recentPhysicalIndex =
    (recentOldest + recentReadIndex)(log2Ceil(RecordCount) - 1, 0)

  when(
    requestAddress >= RecentBaseAddress.U && requestAddress <= LastRecordAddress.U
  ) {
    response.bits.data := recentRecords(recentPhysicalIndex)
  }

  when(requestAddress === InterruptCountAddress.U) {
    response.bits.data := interruptCount
  }

  when(requestAddress === RVTGlobalControlStatusRegisters.ProduceOutstandingAddress.U) {
    response.bits.data := Cat(
      0.U(24.W),
      produceOutstanding.total,
      produceOutstanding.macroUnit,
      produceOutstanding.dma,
      produceOutstanding.vec,
      produceOutstanding.mat
    )
  }

  when(clearPending) {
    pending := false.B
  }

  when(accepted) {
    pending := true.B

    when(earliestCount < RecordCount.U) {
      earliestRecords(earliestCount(log2Ceil(RecordCount) - 1, 0)) := acceptedRecord
      earliestCount := earliestCount + 1.U
    }

    recentRecords(recentWritePtr) := acceptedRecord
    recentWritePtr := recentWritePtr + 1.U
    when(recentCount < RecordCount.U) {
      recentCount := recentCount + 1.U
    }
  }

  when(validCount.orR) {
    interruptCount := interruptCount + validCount
  }

  interrupt := pending

  def exportCsv(path: Path): Unit =
    RVTIntHandler.writeSourceMapCsv(path, sourceMap)

  def exportCsv(path: String): Unit = exportCsv(Paths.get(path))

  def writeCsv(path: Path): Unit = exportCsv(path)

  def writeCsv(path: String): Unit = exportCsv(path)
}

/** Compatibility wrapper for users that only need interrupt registers. */
class RVTIntHandler(val pipelineStages: Int = RVTIntHandler.DefaultPipelineStages)
    extends Module {
  private val globalCsr = Module(new RVTGlobalControlStatusRegisters(pipelineStages))

  val totalPipelineStages: Int = globalCsr.totalPipelineStages
  val sourceNames: Seq[String] = globalCsr.sourceNames
  val sourceMap: Seq[(Int, String)] = globalCsr.sourceMap

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val interrupt = IO(Output(Bool()))

  globalCsr.instReq <> instReq
  globalCsr.instResp <> instResp
  globalCsr.produceOutstanding := 0.U.asTypeOf(globalCsr.produceOutstanding)
  interrupt := globalCsr.interrupt

  def exportCsv(path: Path): Unit = globalCsr.exportCsv(path)

  def exportCsv(path: String): Unit = globalCsr.exportCsv(path)

  def writeCsv(path: Path): Unit = globalCsr.writeCsv(path)

  def writeCsv(path: String): Unit = globalCsr.writeCsv(path)
}
