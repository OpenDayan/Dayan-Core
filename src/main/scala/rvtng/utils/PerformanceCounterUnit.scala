package rvtng.utils

import chisel3._
import chisel3.util._
import freechips.rocketchip.amba.apb.{APBBundle, APBBundleParameters}

object PerformanceCounterUnit {
  val EventsPerCore = 1024
  val CounterWidth = 64
  val IncrementWidth = 8
  val UramBankCount = 32

  def address(coreId: Int, eventId: Int): Int = {
    require(coreId >= 0, s"coreId must be non-negative, got $coreId")
    require(
      eventId >= 0 && eventId < EventsPerCore,
      s"eventId must be in [0, $EventsPerCore), got $eventId"
    )
    coreId * EventsPerCore + eventId
  }

  private def rvtPerfEventLeaves(event: RVTPerfEvent): Seq[(String, UInt)] =
    Seq(
      "matExecEvent" -> event.matExecEvent.asUInt,
      "memoryReadEvent" -> event.memoryReadEvent.asUInt,
      "memoryWriteEvent" -> event.memoryWriteEvent.asUInt,
    ) ++ RVTPerfEvent.vecGroupScheduleNames.map { name =>
      name -> event.elements(name).asUInt
    } ++
      (0 until UramBankCount).map { bank =>
        s"uramBankRd$bank" -> event.elements(s"uramBankRd$bank").asUInt
      } ++
      (0 until UramBankCount).map { bank =>
        s"uramBankWr$bank" -> event.elements(s"uramBankWr$bank").asUInt
      }

  private def rvtngPerformanceEventLeaves(
      event: RVTNGPerformanceEvent
  ): Seq[(String, UInt)] =
    rvtPerfEventLeaves(event.core).map { case (name, value) =>
      s"core_$name" -> value
    } ++ Seq(
      "axiSlave_readBeat" -> event.axiSlave.read.asUInt,
      "axiSlave_writeBeat" -> event.axiSlave.write.asUInt
    )

  private[rvtng] def eventLeaves(data: Data): Seq[(String, UInt)] =
    eventLeaves(data, Seq.empty)

  private[rvtng] def eventLeafNames(data: Data): Seq[String] =
    eventLeafNames(data, Seq.empty)

  private def eventLeaves(data: Data, path: Seq[String]): Seq[(String, UInt)] =
    data match {
      case event: RVTNGPerformanceEvent if path.isEmpty =>
        rvtngPerformanceEventLeaves(event)

      case event: RVTPerfEvent if path.isEmpty =>
        rvtPerfEventLeaves(event)

      case bool: Bool =>
        Seq(path.mkString("_") -> Mux(bool, 1.U(1.W), 0.U(1.W)))

      case uint: UInt =>
        Seq(path.mkString("_") -> uint)

      case record: Record =>
        record.elements.toSeq.reverse.flatMap { case (name, element) =>
          eventLeaves(element, path :+ name)
        }

      case vec: Vec[_] =>
        vec.zipWithIndex.flatMap { case (element, index) =>
          eventLeaves(element, path :+ index.toString)
        }

      case other =>
        val field = if (path.isEmpty) "<root>" else path.mkString(".")
        throw new IllegalArgumentException(
          s"PMU event field $field must be Bool or UInt, got ${other.getClass.getSimpleName}"
        )
    }

  private def eventLeafNames(data: Data, path: Seq[String]): Seq[String] =
    data match {
      case _: RVTNGPerformanceEvent if path.isEmpty =>
        rvtngPerformanceEventLeaves(data.asInstanceOf[RVTNGPerformanceEvent])
          .map(_._1)

      case _: RVTPerfEvent if path.isEmpty =>
        rvtPerfEventLeaves(data.asInstanceOf[RVTPerfEvent]).map(_._1)

      case _: Bool =>
        Seq(path.mkString("_"))

      case _: UInt =>
        Seq(path.mkString("_"))

      case record: Record =>
        record.elements.toSeq.reverse.flatMap { case (name, element) =>
          eventLeafNames(element, path :+ name)
        }

      case vec: Vec[_] =>
        vec.zipWithIndex.flatMap { case (element, index) =>
          eventLeafNames(element, path :+ index.toString)
        }

      case other =>
        val field = if (path.isEmpty) "<root>" else path.mkString(".")
        throw new IllegalArgumentException(
          s"PMU event field $field must be Bool or UInt, got ${other.getClass.getSimpleName}"
        )
    }
}

class AxiBeatEvent extends Bundle {
  val read = Bool()
  val write = Bool()
}

class RVTNGPerformanceEvent extends Bundle {
  val core = new RVTPerfEvent
  val axiSlave = new AxiBeatEvent
}

class PmuDpiEmitter(nCores: Int, eventCount: Int)
    extends BlackBox
    with HasBlackBoxInline {
  require(nCores > 0, s"nCores must be positive, got $nCores")
  require(eventCount > 0, s"eventCount must be positive, got $eventCount")

  private val totalEvents = nCores * eventCount
  private val totalBits = totalEvents * PerformanceCounterUnit.IncrementWidth
  private val moduleName = s"PmuDpiEmitter_${nCores}_${eventCount}"

  override def desiredName: String = moduleName

  val io = IO(new Bundle {
    val clock = Input(Clock())
    val reset = Input(Bool())
    val increments = Input(UInt(totalBits.W))
  })

  setInline(
    s"${moduleName}.sv",
    s"""
       |module ${moduleName} (
       |  input  logic clock,
       |  input  logic reset,
       |  input  logic [${totalBits - 1}:0] increments
       |);
       |`ifdef SYNTHESIS
       |`else
       |  import "DPI-C" function void npu_pmu_event(
       |    input int core_id,
       |    input int event_id,
       |    input byte increment
       |  );
       |  import "DPI-C" function void npu_pmu_reset();
       |
       |  always_ff @(posedge clock) begin
       |    if (reset) begin
       |      npu_pmu_reset();
       |    end else begin
       |      for (int core = 0; core < ${nCores}; core = core + 1) begin
       |        for (int evt = 0; evt < ${eventCount}; evt = evt + 1) begin
       |          byte inc;
       |          inc = increments[(core * ${eventCount} + evt) * ${PerformanceCounterUnit.IncrementWidth} +: ${PerformanceCounterUnit.IncrementWidth}];
       |          if (inc != 0) begin
       |            npu_pmu_event(core, evt, inc);
       |          end
       |        end
       |      end
       |    end
       |  end
       |`endif
       |endmodule
       |""".stripMargin
  )
}

class PerformanceCounterUnit[T <: Bundle](
    nCores: Int,
    eventType: T,
    apbParams: APBBundleParameters)
    extends Module {
  import PerformanceCounterUnit._

  require(nCores > 0, s"nCores must be positive, got $nCores")
  require(
    apbParams.dataBits > 0 && apbParams.dataBits <= CounterWidth,
    s"PMU APB data width must be in (0, $CounterWidth], got ${apbParams.dataBits}"
  )
  require(
    CounterWidth % apbParams.dataBits == 0,
    s"PMU counter width $CounterWidth must be divisible by APB data width ${apbParams.dataBits}"
  )
  require(
    apbParams.dataBits % 8 == 0,
    s"PMU APB data width must be byte aligned, got ${apbParams.dataBits}"
  )

  val eventNames: Seq[String] = eventLeafNames(eventType)
  val eventCount: Int = eventNames.length

  require(
    eventCount > 0,
    "PMU event bundle must contain at least one Bool or UInt"
  )
  require(
    eventCount <= EventsPerCore,
    s"PMU event bundle has $eventCount event fields, but only $EventsPerCore event slots are available per core"
  )

  private val counterBytes = CounterWidth / 8
  private val apbBytes = apbParams.dataBits / 8
  require(
    counterBytes % apbBytes == 0,
    s"PMU counter byte width $counterBytes must be divisible by APB byte width $apbBytes"
  )

  private val addressSlots = nCores * EventsPerCore
  private val slotBits = log2Ceil(addressSlots).max(1)
  private val counterByteOffsetBits = log2Ceil(counterBytes)
  private val apbByteOffsetBits = log2Ceil(apbBytes)
  private val apbOffsetBits = log2Ceil(addressSlots * counterBytes).max(1)
  private val apbWordsPerCounter = counterBytes / apbBytes
  private val apbWordIndexBits = log2Ceil(apbWordsPerCounter).max(1)

  require(
    apbParams.addrBits >= apbOffsetBits,
    s"PMU APB address width ${apbParams.addrBits} is too small for $nCores cores and $EventsPerCore event slots"
  )

  private val eventIdBits = log2Ceil(EventsPerCore)
  private val coreIdBits = log2Ceil(nCores).max(1)

  val io = IO(new Bundle {
    val events = Input(Vec(nCores, eventType))
    val apb = Flipped(new APBBundle(apbParams))
  })

  private def fitIncrement(value: UInt): UInt = {
    if (value.getWidth < IncrementWidth) {
      Cat(0.U((IncrementWidth - value.getWidth).W), value)
    } else if (value.getWidth == IncrementWidth) {
      value
    } else {
      val maxIncrement = ((BigInt(1) << IncrementWidth) - 1).U
      Mux(
        value > maxIncrement,
        maxIncrement(IncrementWidth - 1, 0),
        value(IncrementWidth - 1, 0)
      )
    }
  }

  val increments = Wire(Vec(nCores, Vec(eventCount, UInt(IncrementWidth.W))))
  increments := 0.U.asTypeOf(increments)

  for (core <- 0 until nCores) {
    val events = eventLeaves(io.events(core)).map(_._2)
    require(
      events.length == eventCount,
      s"PMU event bundle shape changed after IO construction: expected $eventCount event fields, got ${events.length}"
    )

    for ((increment, eventId) <- events.zipWithIndex) {
      increments(core)(eventId) := fitIncrement(increment)
    }
  }

  val dpi = Module(new PmuDpiEmitter(nCores, eventCount))
  dpi.io.clock := clock
  dpi.io.reset := reset.asBool
  dpi.io.increments := Cat(
    (0 until nCores).reverse.flatMap { core =>
      (0 until eventCount).reverse.map { event =>
        increments(core)(event)
      }
    }
  )

  val counters = RegInit(
    VecInit(
      Seq.fill(nCores)(
        VecInit(Seq.fill(eventCount)(0.U(CounterWidth.W)))
      )
    )
  )

  val localAddress = io.apb.paddr(apbOffsetBits - 1, 0)
  val apbSlot = localAddress(apbOffsetBits - 1, counterByteOffsetBits)
  val apbEvent = apbSlot(eventIdBits - 1, 0)
  val apbCore =
    if (nCores == 1) 0.U(coreIdBits.W)
    else apbSlot(slotBits - 1, eventIdBits)
  val apbWord =
    if (apbWordsPerCounter == 1) 0.U(apbWordIndexBits.W)
    else localAddress(counterByteOffsetBits - 1, apbByteOffsetBits)
  val apbWrite = io.apb.psel && io.apb.penable && io.apb.pwrite

  def mergeApbWrite(counter: UInt): UInt = {
    val writeMask = Cat(io.apb.pstrb.asBools.reverse.map(Fill(8, _)))
    val writeData = io.apb.pwdata
    val segments = Wire(Vec(apbWordsPerCounter, UInt(apbParams.dataBits.W)))

    for (word <- 0 until apbWordsPerCounter) {
      val hi = (word + 1) * apbParams.dataBits - 1
      val lo = word * apbParams.dataBits
      val oldData = counter(hi, lo)
      val merged = (writeData & writeMask) | (oldData & ~writeMask)
      segments(word) := oldData
      when(apbWord === word.U(apbWordIndexBits.W)) {
        segments(word) := merged
      }
    }

    Cat(segments.reverse)
  }

  for (core <- 0 until nCores) {
    for (event <- 0 until eventCount) {
      val increment64 = increments(core)(event).pad(CounterWidth)
      val incremented = counters(core)(event) + increment64
      val writeThis =
        apbWrite && apbCore === core.U(coreIdBits.W) &&
          apbEvent === event.U(eventIdBits.W)

      when(writeThis) {
        counters(core)(event) := mergeApbWrite(incremented)
      }.elsewhen(increment64.orR) {
        counters(core)(event) := incremented
      }
    }
  }

  val readCounter = WireDefault(0.U(CounterWidth.W))
  for (core <- 0 until nCores) {
    for (event <- 0 until eventCount) {
      when(apbCore === core.U(coreIdBits.W) && apbEvent === event.U) {
        readCounter := counters(core)(event)
      }
    }
  }

  val readWords = Wire(Vec(apbWordsPerCounter, UInt(apbParams.dataBits.W)))
  for (word <- 0 until apbWordsPerCounter) {
    val hi = (word + 1) * apbParams.dataBits - 1
    val lo = word * apbParams.dataBits
    readWords(word) := readCounter(hi, lo)
  }

  io.apb.pready := true.B
  io.apb.pslverr := false.B
  io.apb.prdata := Mux1H(
    (0 until apbWordsPerCounter).map { word =>
      (apbWord === word.U(apbWordIndexBits.W)) -> readWords(word)
    }
  )
  io.apb.pduser := DontCare
  when(!io.apb.psel) {
    io.apb.prdata := 0.U
  }
}
