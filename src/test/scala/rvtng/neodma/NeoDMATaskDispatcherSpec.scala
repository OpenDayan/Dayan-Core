package rvtng.neodma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.utils.RVTIntPlacer

import scala.collection.mutable.ArrayBuffer

class NeoDMATaskDispatcherSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoDMATaskDispatcher"

  private val params = NeoDMAParams(log2MaxOutStanding = 6, maxBurstLen = 8)

  private def initialize(dut: NeoDMATaskDispatcher): Unit = {
    assert(dut.uram.params.portCount == 1)
    dut.instReq.valid.poke(false.B)
    dut.taskOut.ready.poke(true.B)
    dut.uram.a.ready.poke(true.B)
    dut.uram.d.valid.poke(false.B)
    dut.uram.d.bits.id.poke(0.U)
    dut.uram.d.bits.data.get.foreach(_.poke(0.U))
    dut.uramRange.lo.poke(0.U)
    dut.uramRange.hi.poke(48.U)
    dut.clock.step(2)
  }

  private def pokeControl(
    dut: NeoDMATaskDispatcher,
    tableSize: Int,
    tableStride: Int
  ): Unit = {
    val control = dut.control
    control.block.poke(0.U)
    control.dim0.poke(0.U)
    control.dim1.poke(0.U)
    control.dim2.poke(0.U)
    control.inBlockStride.poke(64.U)
    control.inDim0Stride.poke(64.U)
    control.inDim1Stride.poke(0.U)
    control.inDim2Stride.poke(0.U)
    control.outBlockStride.poke(64.U)
    control.outDim0Stride.poke(64.U)
    control.outDim1Stride.poke(0.U)
    control.outDim2Stride.poke(0.U)
    control.transpose.poke(6.U)
    control.blockPadding.poke(0.U)
    control.requestReadSize.poke(63.U)
    control.paddingValue.poke(0.U)
    control.uramReadSwizzle.poke(0.U)
    control.uramWriteSwizzle.poke(0.U)
    control.requestWriteSize.poke(63.U)
    control.tableSize.poke(tableSize.U)
    control.tableStride.poke(tableStride.U)
  }

  private def pushCommand(
    dut: NeoDMATaskDispatcher,
    source: BigInt,
    destination: BigInt,
    gatherTable: Boolean,
    scatterTable: Boolean
  ): Unit = {
    val instruction =
      (BigInt(4) << 25) |
        (BigInt(if (gatherTable) 1 else 0) << 23) |
        (BigInt(if (scatterTable) 1 else 0) << 14) |
        (BigInt(1) << 13) |
        (BigInt(1) << 12) |
        0x0b

    dut.instReq.valid.poke(true.B)
    dut.instReq.bits.instWord.poke(instruction.U)
    dut.instReq.bits.rs1Data.poke(source.U)
    dut.instReq.bits.rs2Data.poke(0.U)
    dut.instReq.bits.rdData.poke(destination.U)
    while (!dut.instReq.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.instReq.valid.poke(false.B)
  }

  private def packPointers(pointers: Seq[BigInt]): BigInt =
    pointers.padTo(4, BigInt(0)).zipWithIndex.foldLeft(BigInt(0)) {
      case (packet, (pointer, lane)) => packet | (pointer << (lane * 64))
    }

  it should "expand direct addresses with tableStride and notify only the final task" in {
    simulate(new NeoDMATaskDispatcher(params)) { dut =>
      initialize(dut)
      pokeControl(dut, tableSize = 3, tableStride = 0x80)
      pushCommand(
        dut,
        source = 0x1000,
        destination = 0x4000,
        gatherTable = false,
        scatterTable = false
      )

      // 后续 TCSR 改写不能影响已经握手的指令快照。
      pokeControl(dut, tableSize = 0, tableStride = 0x20)
      dut.uramRange.lo.poke(12.U)
      dut.uramRange.hi.poke(13.U)

      val tasks = ArrayBuffer.empty[(BigInt, BigInt, Boolean)]
      var guard = 0
      while (tasks.size < 4 && guard < 20) {
        if (dut.taskOut.valid.peek().litToBoolean) {
          tasks += ((
            dut.taskOut.bits.src.peek().litValue,
            dut.taskOut.bits.dst.peek().litValue,
            dut.taskOut.bits.notifyCompletion.peek().litToBoolean
          ))
          dut.taskOut.bits.uramRange.lo.expect(0.U)
          dut.taskOut.bits.uramRange.hi.expect(48.U)
        }
        assert(!dut.uram.a.valid.peek().litToBoolean)
        dut.clock.step()
        guard += 1
      }

      assert(tasks.map(_._1).toSeq == (0 until 4).map(index => BigInt(0x1000 + index * 0x80)))
      assert(tasks.map(_._2).toSeq == (0 until 4).map(index => BigInt(0x4000 + index * 0x80)))
      assert(tasks.map(_._3).toSeq == Seq(false, false, false, true))
      assert(!dut.taskOut.bits.control.elements.contains("tableSize"))
      assert(!dut.taskOut.bits.control.elements.contains("tableStride"))
    }
  }

  it should "alternate table reads and unpack both pointer streams under task backpressure" in {
    simulate(new NeoDMATaskDispatcher(params)) { dut =>
      initialize(dut)
      dut.taskOut.ready.poke(false.B)
      pokeControl(dut, tableSize = 5, tableStride = 0x100)

      val gatherBase = BigInt(0x100)
      val scatterBase = BigInt(0x200)
      val gatherPointers = (0 until 6).map(index => BigInt(0x10000 + index * 0x1000))
      val scatterPointers = (0 until 6).map(index => BigInt(0x80000 + index * 0x1000))
      pushCommand(
        dut,
        source = gatherBase,
        destination = scatterBase,
        gatherTable = true,
        scatterTable = true
      )

      val requests = ArrayBuffer.empty[(Boolean, BigInt, Int)]
      var cycle = 0
      while (requests.size < 4 && cycle < 10) {
        if (dut.uram.a.valid.peek().litToBoolean) {
          dut.uram.a.bits.port(0).valid.expect(true.B)
          val scatter = dut.uram.a.bits.id.peek().litValue.testBit(0)
          requests += ((
            scatter,
            dut.uram.a.bits.port(0).bits.address.peek().litValue,
            cycle
          ))
        }
        dut.clock.step()
        cycle += 1
      }
      assert(requests.map { case (scatter, address, _) => (scatter, address) }.toSeq == Seq(
        (false, gatherBase),
        (true, scatterBase),
        (false, gatherBase + 32),
        (true, scatterBase + 32)
      ))
      assert(requests.map(_._3).sliding(2).forall(pair => pair(1) == pair(0) + 1))

      val packets = Seq(
        (0, gatherPointers.take(4)),
        (1, scatterPointers.take(4)),
        (2, gatherPointers.drop(4)),
        (3, scatterPointers.drop(4))
      )
      val responseCycles = ArrayBuffer.empty[Int]
      var responseCycle = 0
      packets.foreach { case (id, pointers) =>
        dut.uram.d.valid.poke(true.B)
        dut.uram.d.bits.id.poke(id.U)
        dut.uram.d.bits.data.get(0).poke(packPointers(pointers).U)

        var guard = 0
        while (!dut.uram.d.ready.peek().litToBoolean && guard < 10) {
          dut.clock.step()
          responseCycle += 1
          guard += 1
        }
        assert(dut.uram.d.ready.peek().litToBoolean)
        responseCycles += responseCycle
        dut.clock.step()
        responseCycle += 1
      }
      dut.uram.d.valid.poke(false.B)
      assert(responseCycles.sliding(2).forall(pair => pair(1) == pair(0) + 1))

      dut.taskOut.ready.poke(true.B)
      val tasks = ArrayBuffer.empty[(BigInt, BigInt, Boolean)]
      val taskCycles = ArrayBuffer.empty[Int]
      var guard = 0
      while (tasks.size < 6 && guard < 30) {
        if (dut.taskOut.valid.peek().litToBoolean) {
          tasks += ((
            dut.taskOut.bits.src.peek().litValue,
            dut.taskOut.bits.dst.peek().litValue,
            dut.taskOut.bits.notifyCompletion.peek().litToBoolean
          ))
          taskCycles += guard
        }
        dut.clock.step()
        guard += 1
      }

      assert(tasks.map(_._1).toSeq == gatherPointers)
      assert(tasks.map(_._2).toSeq == scatterPointers)
      assert(tasks.map(_._3).toSeq == Seq(false, false, false, false, false, true))
      assert(taskCycles.sliding(2).forall(pair => pair(1) == pair(0) + 1))
    }
  }

  it should "combine either table side with a direct strided address" in {
    Seq((true, false), (false, true)).foreach { case (gatherTable, scatterTable) =>
      RVTIntPlacer.clear()
      simulate(new NeoDMATaskDispatcher(params)) { dut =>
        initialize(dut)
        dut.taskOut.ready.poke(false.B)
        pokeControl(dut, tableSize = 1, tableStride = 0x80)

        val tableBase = BigInt(0x100)
        val directBase = BigInt(0x4000)
        val source = if (gatherTable) tableBase else directBase
        val destination = if (scatterTable) tableBase else directBase
        val pointers = Seq(BigInt(0x10000), BigInt(0x18000))
        pushCommand(dut, source, destination, gatherTable, scatterTable)

        var guard = 0
        while (!dut.uram.a.valid.peek().litToBoolean && guard < 10) {
          dut.clock.step()
          guard += 1
        }
        assert(dut.uram.a.valid.peek().litToBoolean)
        dut.uram.a.bits.port(0).valid.expect(true.B)
        dut.uram.a.bits.port(0).bits.address.expect(tableBase.U)
        assert(dut.uram.a.bits.id.peek().litValue.testBit(0) == scatterTable)
        dut.clock.step()

        dut.uram.d.valid.poke(true.B)
        dut.uram.d.bits.id.poke((if (scatterTable) 1 else 0).U)
        dut.uram.d.bits.data.get(0).poke(packPointers(pointers).U)
        dut.uram.d.ready.expect(true.B)
        dut.clock.step()
        dut.uram.d.valid.poke(false.B)
        dut.clock.step(3)

        dut.taskOut.ready.poke(true.B)
        val tasks = ArrayBuffer.empty[(BigInt, BigInt, Boolean)]
        guard = 0
        while (tasks.size < 2 && guard < 10) {
          if (dut.taskOut.valid.peek().litToBoolean) {
            tasks += ((
              dut.taskOut.bits.src.peek().litValue,
              dut.taskOut.bits.dst.peek().litValue,
              dut.taskOut.bits.notifyCompletion.peek().litToBoolean
            ))
          }
          dut.clock.step()
          guard += 1
        }

        val directPointers = Seq(directBase, directBase + 0x80)
        assert(tasks.map(_._1).toSeq == (if (gatherTable) pointers else directPointers))
        assert(tasks.map(_._2).toSeq == (if (scatterTable) pointers else directPointers))
        assert(tasks.map(_._3).toSeq == Seq(false, true))
      }
    }
  }
}
