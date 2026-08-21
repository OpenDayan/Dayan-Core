package rvtng.utils

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util._
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.file.Files

class RVTIntHandlerHarness(
    sourceNames: Seq[String],
    sharedInfoBaseName: Option[String] = None,
    pipelineStages: Int = RVTIntHandler.DefaultPipelineStages
) extends Module {
  RVTIntPlacer.clear()

  val sourceValid = IO(Input(Vec(sourceNames.length, Bool())))
  val sourceInfo = IO(Input(Vec(sourceNames.length, UInt(RVTIntHandler.InfoWidth.W))))
  val instReq = IO(Flipped(Decoupled(new rvtng.top.TensorInst)))
  val instResp = IO(Decoupled(new rvtng.top.TensorResp))
  val interrupt = IO(Output(Bool()))

  sharedInfoBaseName match {
    case Some(baseName) =>
      RVTIntPlacer(baseName, sourceValid.toSeq, sourceInfo(0))
    case None =>
      sourceNames.zipWithIndex.foreach { case (name, index) =>
        RVTIntPlacer(name, sourceValid(index), sourceInfo(index))
      }
  }

  val handler = Module(new RVTIntHandler(pipelineStages))
  handler.instReq <> instReq
  handler.instResp <> instResp
  interrupt := handler.interrupt
}

class RVTIntNarrowInfoHarness(infoWidth: Int) extends Module {
  require(infoWidth > 0 && infoWidth < RVTIntHandler.InfoWidth)
  RVTIntPlacer.clear()

  val sourceValid = IO(Input(Bool()))
  val sourceInfo = IO(Input(UInt(infoWidth.W)))
  val instReq = IO(Flipped(Decoupled(new rvtng.top.TensorInst)))
  val instResp = IO(Decoupled(new rvtng.top.TensorResp))

  RVTIntPlacer("narrow_info", sourceValid, sourceInfo)

  val handler = Module(new RVTIntHandler(pipelineStages = 0))
  handler.instReq <> instReq
  handler.instResp <> instResp
}

class RVTIntHandlerSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val names = Seq("mat_fault", "dma,timeout", "vec_\"illegal\"")

  private def instWord(address: Int, read: Boolean, rd: Int = 0): BigInt =
    (BigInt(address) << 13) |
      (if (read) BigInt(1) << 12 else BigInt(0)) |
      (BigInt(rd) << 7)

  private def initialize(dut: RVTIntHandlerHarness): Unit = {
    dut.sourceValid.foreach(_.poke(false.B))
    dut.sourceInfo.foreach(_.poke(0.U))
    dut.instReq.valid.poke(false.B)
    dut.instReq.bits.instWord.poke(0.U)
    dut.instReq.bits.rs1Data.poke(0.U)
    dut.instReq.bits.rs2Data.poke(0.U)
    dut.instReq.bits.rdData.poke(0.U)
    dut.instResp.ready.poke(true.B)
    dut.clock.step()
  }

  private def pulse(
      dut: RVTIntHandlerHarness,
      requests: (Int, BigInt)*
  ): Unit = {
    dut.sourceValid.foreach(_.poke(false.B))
    requests.foreach { case (source, info) =>
      dut.sourceInfo(source).poke(info.U)
      dut.sourceValid(source).poke(true.B)
    }
    dut.clock.step()
    dut.sourceValid.foreach(_.poke(false.B))
    dut.clock.step(dut.handler.totalPipelineStages)
  }

  private def write(
      dut: RVTIntHandlerHarness,
      address: Int,
      data: BigInt
  ): Unit = {
    dut.instReq.bits.instWord.poke(instWord(address, read = false).U)
    dut.instReq.bits.rdData.poke(data.U)
    dut.instReq.valid.poke(true.B)
    while (!dut.instReq.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.instReq.valid.poke(false.B)
  }

  private def read(
      dut: RVTIntHandlerHarness,
      address: Int,
      rd: Int = 0
  ): BigInt = {
    dut.instReq.bits.instWord.poke(instWord(address, read = true, rd = rd).U)
    dut.instReq.bits.rdData.poke(0.U)
    dut.instReq.valid.poke(true.B)
    while (!dut.instReq.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.instReq.valid.poke(false.B)
    while (!dut.instResp.valid.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.instResp.bits.rd.expect(rd.U)
    val data = dut.instResp.bits.data.peek().litValue
    dut.clock.step()
    data
  }

  private def read(
      dut: RVTIntNarrowInfoHarness,
      address: Int
  ): BigInt = {
    dut.instReq.bits.instWord.poke(instWord(address, read = true).U)
    dut.instReq.bits.rdData.poke(0.U)
    dut.instReq.valid.poke(true.B)
    while (!dut.instReq.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.instReq.valid.poke(false.B)
    while (!dut.instResp.valid.peek().litToBoolean) {
      dut.clock.step()
    }
    val data = dut.instResp.bits.data.peek().litValue
    dut.clock.step()
    data
  }

  private def record(sourceId: Int, info: BigInt): BigInt =
    (BigInt(sourceId) << RVTIntHandler.InfoWidth) | info

  behavior of "RVTIntHandler"

  it should "zero-extend interrupt info narrower than 32 bits" in {
    simulate(new RVTIntNarrowInfoHarness(infoWidth = 21)) { dut =>
      val info = BigInt("1abcde", 16)

      dut.sourceValid.poke(false.B)
      dut.sourceInfo.poke(0.U)
      dut.instReq.valid.poke(false.B)
      dut.instReq.bits.poke(0.U.asTypeOf(new rvtng.top.TensorInst))
      dut.instResp.ready.poke(true.B)
      dut.clock.step()

      dut.sourceInfo.poke(info.U)
      dut.sourceValid.poke(true.B)
      dut.clock.step()
      dut.sourceValid.poke(false.B)
      dut.clock.step(RVTIntPlacer.SourceRegisterStages)

      assert(
        read(dut, RVTIntHandler.EarliestBaseAddress) == record(0, info)
      )
    }
  }

  it should "capture valid and info together at the interrupt source" in {
    simulate(new RVTIntHandlerHarness(Seq("source_latched"), pipelineStages = 0)) { dut =>
      initialize(dut)

      dut.sourceInfo(0).poke("h12345678".U)
      dut.sourceValid(0).poke(true.B)
      dut.clock.step()
      dut.sourceValid(0).poke(false.B)
      dut.sourceInfo(0).poke("hdeadbeef".U)
      dut.interrupt.expect(false.B)

      dut.clock.step(RVTIntPlacer.SourceRegisterStages)
      dut.interrupt.expect(true.B)
      assert(
        read(dut, RVTIntHandler.EarliestBaseAddress) ==
          record(0, BigInt("12345678", 16))
      )
    }
  }

  it should "arbitrate simultaneous pulse sources by registration order" in {
    simulate(new RVTIntHandlerHarness(names)) { dut =>
      initialize(dut)

      pulse(dut, 2 -> BigInt("cccccccc", 16), 0 -> BigInt("aaaaaaaa", 16))

      dut.interrupt.expect(true.B)
      assert(
        read(dut, RVTIntHandler.EarliestBaseAddress) ==
          record(0, BigInt("aaaaaaaa", 16))
      )
      assert(
        read(dut, RVTIntHandler.RecentBaseAddress) ==
          record(0, BigInt("aaaaaaaa", 16))
      )
      val status = read(dut, RVTIntHandler.ControlAddress)
      assert(((status >> 4) & 0x1f) == 1)
      assert(((status >> 9) & 0x1f) == 1)
      assert(read(dut, RVTIntHandler.InterruptCountAddress) == 2)
    }
  }

  it should "count every valid pulse including requests discarded by arbitration" in {
    simulate(new RVTIntHandlerHarness(names)) { dut =>
      initialize(dut)

      pulse(dut, 0 -> BigInt(10), 1 -> BigInt(11), 2 -> BigInt(12))
      pulse(dut, 2 -> BigInt(13))

      assert(read(dut, RVTIntHandler.InterruptCountAddress) == 4)
      assert(
        read(dut, RVTIntHandler.EarliestBaseAddress) == record(0, 10)
      )
      assert(
        read(dut, RVTIntHandler.EarliestBaseAddress + 1) == record(2, 13)
      )
      val status = read(dut, RVTIntHandler.ControlAddress)
      assert(((status >> 4) & 0x1f) == 2)
    }
  }

  it should "expand shared-info reasons and pipeline them for three stages by default" in {
    simulate(
      new RVTIntHandlerHarness(
        sourceNames = Seq.fill(3)("unused"),
        sharedInfoBaseName = Some("dma_fault")
      )
    ) { dut =>
      initialize(dut)
      assert(dut.handler.sourceNames == Seq("dma_fault_0", "dma_fault_1", "dma_fault_2"))

      dut.sourceInfo(0).poke("hdeadbeef".U)
      dut.sourceValid(1).poke(true.B)
      dut.sourceValid(2).poke(true.B)
      dut.clock.step()
      dut.sourceValid(1).poke(false.B)
      dut.sourceValid(2).poke(false.B)
      dut.interrupt.expect(false.B)

      for (_ <- 1 until dut.handler.totalPipelineStages) {
        dut.clock.step()
        dut.interrupt.expect(false.B)
      }
      dut.clock.step()

      dut.interrupt.expect(true.B)
      assert(read(dut, RVTIntHandler.InterruptCountAddress) == 2)
      assert(
        read(dut, RVTIntHandler.EarliestBaseAddress) ==
          record(1, BigInt("deadbeef", 16))
      )
    }
  }

  it should "freeze the earliest 16 records and retain the latest 16 in order" in {
    simulate(new RVTIntHandlerHarness(names)) { dut =>
      initialize(dut)

      for (info <- 0 until 20) {
        pulse(dut, 1 -> BigInt(info))
      }

      for (index <- 0 until RVTIntHandler.RecordCount) {
        assert(
          read(dut, RVTIntHandler.EarliestBaseAddress + index) ==
            record(1, index)
        )
        assert(
          read(dut, RVTIntHandler.RecentBaseAddress + index) ==
            record(1, index + 4)
        )
      }

      val status = read(dut, RVTIntHandler.ControlAddress)
      assert(((status >> 4) & 0x1f) == RVTIntHandler.RecordCount)
      assert(((status >> 9) & 0x1f) == RVTIntHandler.RecordCount)
      assert(((status >> 14) & 0xf) == 4)
    }
  }

  it should "clear pending without erasing history and let a concurrent pulse win" in {
    simulate(new RVTIntHandlerHarness(names)) { dut =>
      initialize(dut)
      pulse(dut, 0 -> BigInt(11))

      write(dut, RVTIntHandler.ControlAddress, 1)
      dut.interrupt.expect(false.B)
      assert(
        read(dut, RVTIntHandler.EarliestBaseAddress) == record(0, 11)
      )

      dut.sourceInfo(2).poke(22.U)
      dut.sourceValid(2).poke(true.B)
      dut.clock.step()
      dut.sourceValid(2).poke(false.B)
      dut.clock.step(dut.handler.totalPipelineStages - 1)

      dut.instReq.bits.instWord.poke(
        instWord(RVTIntHandler.ControlAddress, read = false).U
      )
      dut.instReq.bits.rdData.poke(1.U)
      dut.instReq.valid.poke(true.B)
      dut.clock.step()
      dut.instReq.valid.poke(false.B)

      dut.interrupt.expect(true.B)
      assert(
        read(dut, RVTIntHandler.EarliestBaseAddress + 1) == record(2, 22)
      )
    }
  }

  it should "export the elaborated source IDs and CSV-escaped names" in {
    simulate(new RVTIntHandlerHarness(names)) { dut =>
      initialize(dut)
      val directory = Files.createTempDirectory("rvt-int-handler-")
      val csv = directory.resolve("nested/source-map.csv")

      try {
        dut.handler.exportCsv(csv)
        assert(
          Files.readString(csv) ==
            "source_id,source_name\n" +
              "0,mat_fault\n" +
              "1,\"dma,timeout\"\n" +
              "2,\"vec_\"\"illegal\"\"\"\n"
        )
      } finally {
        val paths = Files.walk(directory)
        try paths.sorted(java.util.Comparator.reverseOrder()).forEach(Files.deleteIfExists(_))
        finally paths.close()
      }
    }
  }
}
