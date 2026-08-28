package rvtng.utils

import chisel3._
import chisel3.util.experimental.BoringUtils

import scala.collection.mutable

class RVTPerfEvent extends Bundle {
  val matExecEvent = Bool()

  val memoryReadEvent  = Bool()
  val memoryWriteEvent = Bool()

  val vecGroup0Issue = Bool()
  val vecGroup0Idle = Bool()
  val vecGroup0FetchWait = Bool()
  val vecGroup0SourceDependency = Bool()
  val vecGroup0DestinationQueue = Bool()
  val vecGroup0VariableId = Bool()
  val vecGroup0RfWait = Bool()
  val vecGroup0AluConflict = Bool()
  val vecGroup0LsuCredit = Bool()
  val vecGroup0LsuData = Bool()
  val vecGroup0ShuffleData = Bool()
  val vecGroup0Scalar = Bool()
  val vecGroup0Writeback = Bool()
  val vecGroup0Other = Bool()
  val vecGroup0AluConflictMuxMinMax = Bool()
  val vecGroup0AluConflictFpAddSub = Bool()
  val vecGroup0AluConflictMultiply = Bool()
  val vecGroup0AluConflictInteger = Bool()
  val vecGroup0AluConflictSfu = Bool()
  val vecGroup0AluConflictConvert = Bool()
  val vecGroup0AluConflictEru = Bool()

  val vecGroup1Issue = Bool()
  val vecGroup1Idle = Bool()
  val vecGroup1FetchWait = Bool()
  val vecGroup1SourceDependency = Bool()
  val vecGroup1DestinationQueue = Bool()
  val vecGroup1VariableId = Bool()
  val vecGroup1RfWait = Bool()
  val vecGroup1AluConflict = Bool()
  val vecGroup1LsuCredit = Bool()
  val vecGroup1LsuData = Bool()
  val vecGroup1ShuffleData = Bool()
  val vecGroup1Scalar = Bool()
  val vecGroup1Writeback = Bool()
  val vecGroup1Other = Bool()
  val vecGroup1AluConflictMuxMinMax = Bool()
  val vecGroup1AluConflictFpAddSub = Bool()
  val vecGroup1AluConflictMultiply = Bool()
  val vecGroup1AluConflictInteger = Bool()
  val vecGroup1AluConflictSfu = Bool()
  val vecGroup1AluConflictConvert = Bool()
  val vecGroup1AluConflictEru = Bool()

  val uramBankRd0  = Bool()
  val uramBankRd1  = Bool()
  val uramBankRd2  = Bool()
  val uramBankRd3  = Bool()
  val uramBankRd4  = Bool()
  val uramBankRd5  = Bool()
  val uramBankRd6  = Bool()
  val uramBankRd7  = Bool()
  val uramBankRd8  = Bool()
  val uramBankRd9  = Bool()
  val uramBankRd10 = Bool()
  val uramBankRd11 = Bool()
  val uramBankRd12 = Bool()
  val uramBankRd13 = Bool()
  val uramBankRd14 = Bool()
  val uramBankRd15 = Bool()
  val uramBankRd16 = Bool()
  val uramBankRd17 = Bool()
  val uramBankRd18 = Bool()
  val uramBankRd19 = Bool()
  val uramBankRd20 = Bool()
  val uramBankRd21 = Bool()
  val uramBankRd22 = Bool()
  val uramBankRd23 = Bool()
  val uramBankRd24 = Bool()
  val uramBankRd25 = Bool()
  val uramBankRd26 = Bool()
  val uramBankRd27 = Bool()
  val uramBankRd28 = Bool()
  val uramBankRd29 = Bool()
  val uramBankRd30 = Bool()
  val uramBankRd31 = Bool()

  val uramBankWr0  = Bool()
  val uramBankWr1  = Bool()
  val uramBankWr2  = Bool()
  val uramBankWr3  = Bool()
  val uramBankWr4  = Bool()
  val uramBankWr5  = Bool()
  val uramBankWr6  = Bool()
  val uramBankWr7  = Bool()
  val uramBankWr8  = Bool()
  val uramBankWr9  = Bool()
  val uramBankWr10 = Bool()
  val uramBankWr11 = Bool()
  val uramBankWr12 = Bool()
  val uramBankWr13 = Bool()
  val uramBankWr14 = Bool()
  val uramBankWr15 = Bool()
  val uramBankWr16 = Bool()
  val uramBankWr17 = Bool()
  val uramBankWr18 = Bool()
  val uramBankWr19 = Bool()
  val uramBankWr20 = Bool()
  val uramBankWr21 = Bool()
  val uramBankWr22 = Bool()
  val uramBankWr23 = Bool()
  val uramBankWr24 = Bool()
  val uramBankWr25 = Bool()
  val uramBankWr26 = Bool()
  val uramBankWr27 = Bool()
  val uramBankWr28 = Bool()
  val uramBankWr29 = Bool()
  val uramBankWr30 = Bool()
  val uramBankWr31 = Bool()
}

object RVTPerfEvent {
  val VecGroupCount = 2
  val VecGroupScheduleSuffixes = Seq(
    "Issue",
    "Idle",
    "FetchWait",
    "SourceDependency",
    "DestinationQueue",
    "VariableId",
    "RfWait",
    "AluConflict",
    "LsuCredit",
    "LsuData",
    "ShuffleData",
    "Scalar",
    "Writeback",
    "Other"
  )
  val VecGroupAluConflictSuffixes = Seq(
    "AluConflictMuxMinMax",
    "AluConflictFpAddSub",
    "AluConflictMultiply",
    "AluConflictInteger",
    "AluConflictSfu",
    "AluConflictConvert",
    "AluConflictEru"
  )

  def vecGroupScheduleName(groupId: Int, suffix: String): String = {
    require(groupId >= 0 && groupId < VecGroupCount,
      s"VecGroup PMU group ID must be in [0, $VecGroupCount), got $groupId")
    require(VecGroupScheduleSuffixes.contains(suffix),
      s"Unknown VecGroup PMU event suffix '$suffix'")
    s"vecGroup$groupId$suffix"
  }

  def vecGroupScheduleNames: Seq[String] =
    (0 until VecGroupCount).flatMap { groupId =>
      VecGroupScheduleSuffixes.map(vecGroupScheduleName(groupId, _))
    }

  def vecGroupAluConflictName(groupId: Int, suffix: String): String = {
    require(groupId >= 0 && groupId < VecGroupCount,
      s"VecGroup PMU group ID must be in [0, $VecGroupCount), got $groupId")
    require(VecGroupAluConflictSuffixes.contains(suffix),
      s"Unknown VecGroup ALU conflict PMU event suffix '$suffix'")
    s"vecGroup$groupId$suffix"
  }

  def vecGroupPerfNames: Seq[String] =
    (0 until VecGroupCount).flatMap { groupId =>
      VecGroupScheduleSuffixes.map(vecGroupScheduleName(groupId, _)) ++
        VecGroupAluConflictSuffixes.map(vecGroupAluConflictName(groupId, _))
    }

  private lazy val prototype = new RVTPerfEvent

  def fieldNames: Seq[String] = prototype.elements.keys.toSeq

  def fieldType(name: String): Data = {
    prototype.elements.getOrElse(
      name,
      throw new IllegalArgumentException(
        s"Unknown RVTPerfEvent field '$name'. Valid fields: ${fieldNames.mkString(", ")}"
      )
    )
  }

  def contains(name: String): Boolean = prototype.elements.contains(name)
}

object RVTPerfPlacer {
  private case class PlacedPerfEvent(name: String, signal: Data)

  private val eventList = mutable.ListBuffer.empty[PlacedPerfEvent]

  def apply(name: String, signal: Bool): Unit = place(name, signal)
  def apply(name: String, signal: UInt): Unit = place(name, signal)
  def Apply(name: String, signal: Bool): Unit = apply(name, signal)
  def Apply(name: String, signal: UInt): Unit = apply(name, signal)

  def clear(): Unit = eventList.clear()

  def placed: Seq[String] = eventList.map(_.name).toSeq

  def gen(out: RVTPerfEvent): RVTPerfEvent = {
    out := 0.U.asTypeOf(out)

    eventList.foreach { event =>
      val sink = out.elements(event.name)
      sink := BoringUtils.bore(event.signal)
    }

    out
  }

  def gen(): RVTPerfEvent = {
    val out = Wire(new RVTPerfEvent)
    gen(out)
  }

  private def place(name: String, signal: Data): Unit = {
    val field = RVTPerfEvent.fieldType(name)

    checkSignal(name, signal, field)
    // eventList.foreach { event =>
    //   require(
    //     event.name != name,
    //     s"RVTPerfEvent field '$name' has already been placed. Each field can be placed only once."
    //   )
    // }

    eventList += PlacedPerfEvent(name, signal)
  }

  private def checkSignal(name: String, signal: Data, field: Data): Unit = {
    require(
      (signal.isInstanceOf[Bool] && field.isInstanceOf[Bool]) ||
        (signal.isInstanceOf[UInt] && field.isInstanceOf[UInt]),
      s"RVTPerfEvent '$name' expects ${field.getClass.getSimpleName}, got ${signal.getClass.getSimpleName}"
    )
    require(
      signal.getWidth == field.getWidth,
      s"RVTPerfEvent '$name' expects width ${field.getWidth}, got ${signal.getWidth}"
    )
  }
}
