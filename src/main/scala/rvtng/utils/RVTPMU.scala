package rvtng.utils

import chisel3._
import chisel3.util.experimental.BoringUtils

import scala.collection.mutable

class RVTPerfEvent extends Bundle {
  val matExecEvent = Bool()

  val memoryReadEvent  = Bool()
  val memoryWriteEvent = Bool()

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
      sink := BoringUtils.tapAndRead(event.signal).asTypeOf(sink)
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
