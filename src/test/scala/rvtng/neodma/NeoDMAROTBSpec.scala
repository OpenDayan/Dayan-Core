package rvtng.neodma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

class NeoDMAROTBSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoDMAROTB"

  private val params = NeoDMAParams(log2MaxOutStanding = 6, maxBurstLen = 8)

  private def initialize(dut: NeoDMAROTB): Unit = {
    dut.squareIn.valid.poke(false.B)
    dut.transactionIn.valid.poke(false.B)
    dut.writeOut.ready.poke(true.B)
    dut.clock.step(2)
  }

  private def pushSquare(
    dut: NeoDMAROTB,
    rows: Int,
    transpose: Int,
    dstBase: BigInt = 0,
    dstStride: Int = 64,
    transactionCount: Int = -1,
    dstIsDram: Boolean = true,
    requestWriteSize: Int = 63,
    firstId: Int = 0
  ): Unit = {
    dut.squareIn.valid.poke(true.B)
    dut.squareIn.bits.firstId.poke(firstId.U)
    dut.squareIn.bits.rows.poke(rows.U)
    dut.squareIn.bits.transactionCount.poke((if (transactionCount < 0) rows else transactionCount).U)
    dut.squareIn.bits.transpose.poke(transpose.U)
    dut.squareIn.bits.requestWriteSize.poke(requestWriteSize.U)
    dut.squareIn.bits.dstBase.poke(dstBase.U)
    dut.squareIn.bits.dstStride.poke(dstStride.U)
    dut.squareIn.bits.dstIsDram.poke(dstIsDram.B)
    dut.squareIn.bits.dstSwizzle.s.poke(0.U)
    dut.squareIn.bits.dstSwizzle.b.poke(0.U)
    dut.squareIn.bits.dstSwizzle.m.poke(0.U)
    dut.squareIn.bits.last.poke(true.B)
    while (!dut.squareIn.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.squareIn.valid.poke(false.B)
  }

  private def pushTransaction(
    dut: NeoDMAROTB,
    data: Seq[Int],
    id: Int,
    offset: Int,
    transpose: Int,
    validBytes: Int = 64,
    paddingValue: Seq[Int] = Seq.fill(8)(0),
    isPadding: Boolean = false,
    firstId: Int = 0
  ): Unit = {
    dut.transactionIn.valid.poke(true.B)
    dut.transactionIn.bits.data.zip(data).foreach { case (port, value) => port.poke(value.U) }
    dut.transactionIn.bits.id.poke(id.U)
    dut.transactionIn.bits.meta.firstId.poke(firstId.U)
    dut.transactionIn.bits.meta.offset.poke(offset.U)
    dut.transactionIn.bits.meta.transpose.poke(transpose.U)
    dut.transactionIn.bits.meta.requestReadSize.poke((validBytes - 1).U)
    dut.transactionIn.bits.meta.paddingValue.zip(paddingValue).foreach { case (port, value) => port.poke(value.U) }
    dut.transactionIn.bits.padding.poke(isPadding.B)
    while (!dut.transactionIn.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.transactionIn.valid.poke(false.B)
  }

  private def collect(dut: NeoDMAROTB, count: Int): Seq[(BigInt, Seq[Int], BigInt, Int)] = {
    val result = ArrayBuffer.empty[(BigInt, Seq[Int], BigInt, Int)]
    var guard = 0
    while (result.size < count && guard < 2000) {
      if (dut.writeOut.valid.peek().litToBoolean) {
        result += ((
          dut.writeOut.bits.addr.peek().litValue,
          dut.writeOut.bits.data.map(_.peek().litValue.toInt),
          dut.writeOut.bits.mask.peek().litValue,
          dut.writeOut.bits.burstBeats.peek().litValue.toInt
        ))
      }
      dut.clock.step()
      guard += 1
    }
    assert(result.size == count, s"expected $count output transactions, got ${result.size}")
    result.toSeq
  }

  it should "transpose every supported square size" in {
    for (transpose <- 0 to 6) {
      val side = 64 >> transpose
      val elementBytes = 1 << transpose
      val input = Seq.tabulate(side, 64) { case (row, lane) => (row * 67 + lane * 3 + 11) & 0xff }

      resetSramElaborationState()
      simulate(new NeoDMAROTB(params)) { dut =>
        initialize(dut)
        pushSquare(dut, side, transpose)
        input.indices.foreach { row =>
          pushTransaction(dut, input(row), row, 0, transpose)
        }

        val output = collect(dut, side)
        for (column <- 0 until side) {
          val expected = Seq.tabulate(64) { lane =>
            val sourceRow = lane / elementBytes
            val byteInElement = lane % elementBytes
            input(sourceRow)(column * elementBytes + byteInElement)
          }
          assert(output(column)._1 == column * 64)
          assert(output(column)._2 == expected, s"transpose=$transpose column=$column")
          assert(output(column)._3 == (BigInt(1) << 64) - 1)
        }
      }
    }
  }

  it should "not complete an unaligned square after its leading beat" in {
    simulate(new NeoDMAROTB(params)) { dut =>
      initialize(dut)
      pushSquare(dut, rows = 1, transpose = 6, dstBase = 1, transactionCount = 2)
      pushTransaction(dut, 0 until 64, 0, 1, 6)
      dut.clock.step(3)
      dut.writeOut.valid.expect(false.B)

      pushTransaction(dut, 64 until 128, 1, 1, 6)
      val output = collect(dut, 2)
      assert(output.head._1 == 0)
      assert(output.head._2.drop(1) == (1 until 64))
      assert(output.head._3 == ((BigInt(1) << 64) - 2))
      assert(output.head._4 == 2)
      assert(output(1)._1 == 64)
      assert(output(1)._2.head == 64)
      assert(output(1)._3 == 1)
    }
  }

  it should "merge the middle beat of a longer unaligned run" in {
    simulate(new NeoDMAROTB(params)) { dut =>
      initialize(dut)
      pushSquare(dut, rows = 2, transpose = 6, dstBase = 1, transactionCount = 3)
      pushTransaction(dut, 0 until 64, 0, 1, 6)
      pushTransaction(dut, 64 until 128, 1, 1, 6)
      pushTransaction(dut, 128 until 192 map (_ & 0xff), 2, 1, 6)

      val output = collect(dut, 3)
      assert(output.head._2.drop(1) == (1 until 64))
      assert(output(1)._2 == (64 until 128))
      assert(output(1)._3 == (BigInt(1) << 64) - 1)
      assert(output(2)._2.head == 128)
      assert(output(2)._3 == 1)
      assert(output.head._4 == 3)
    }
  }

  it should "wait for every physical transaction when bursts return out of order" in {
    simulate(new NeoDMAROTB(params)) { dut =>
      initialize(dut)
      pushSquare(dut, rows = 1, transpose = 6, transactionCount = 2)

      pushTransaction(dut, 64 until 128, 1, 1, 6)
      dut.clock.step(3)
      dut.writeOut.valid.expect(false.B)

      pushTransaction(dut, 0 until 64, 0, 1, 6)
      val output = collect(dut, 1)
      assert(output.head._2 == (1 to 64))
      assert(output.head._3 == (BigInt(1) << 64) - 1)
    }
  }

  it should "only release a completed square from the queue head" in {
    simulate(new NeoDMAROTB(params)) { dut =>
      initialize(dut)
      pushSquare(dut, rows = 1, transpose = 6, transactionCount = 2)
      pushSquare(dut, rows = 1, transpose = 6, dstBase = 64, firstId = 2)

      val secondSquareData = 128 until 192
      pushTransaction(dut, secondSquareData, id = 2, offset = 0, transpose = 6, firstId = 2)
      pushTransaction(dut, 64 until 128, id = 1, offset = 1, transpose = 6)
      dut.clock.step(3)
      dut.writeOut.valid.expect(false.B)

      pushTransaction(dut, 0 until 64, id = 0, offset = 1, transpose = 6)
      val output = collect(dut, 2)
      assert(output.map(_._1) == Seq(0, 64))
      assert(output.head._2 == (1 to 64))
      assert(output(1)._2 == secondSquareData)
    }
  }

  it should "treat requestReadSize as an inclusive byte index" in {
    simulate(new NeoDMAROTB(params)) { dut =>
      initialize(dut)
      val pattern = 0xa0 until 0xa8
      pushSquare(dut, rows = 1, transpose = 6)
      pushTransaction(
        dut,
        data = 0 until 64,
        id = 0,
        offset = 0,
        transpose = 6,
        validBytes = 61,
        paddingValue = pattern
      )

      val output = collect(dut, 1).head._2
      assert(output.take(61) == (0 until 61))
      assert(output.drop(61) == Seq(0xa5, 0xa6, 0xa7))
    }
  }

  it should "apply the write size to every transposed URAM row" in {
    val transpose = 3
    val side = 64 >> transpose
    simulate(new NeoDMAROTB(params)) { dut =>
      initialize(dut)
      pushSquare(
        dut,
        rows = side,
        transpose = transpose,
        dstIsDram = false,
        requestWriteSize = 17
      )
      for (row <- 0 until side) {
        pushTransaction(dut, Seq.tabulate(64)(lane => (row * 64 + lane) & 0xff), row, 0, transpose)
      }

      val expectedMask = (BigInt(1) << 18) - 1
      assert(collect(dut, side).forall(_._3 == expectedMask))
    }
  }

  it should "omit an unused tail beat for a short partial write" in {
    Seq(false, true).zipWithIndex.foreach { case (dstIsDram, index) =>
      if (index != 0) resetSramElaborationState()
      simulate(new NeoDMAROTB(params)) { dut =>
        initialize(dut)
        pushSquare(
          dut,
          rows = 1,
          transpose = 6,
          dstBase = 5,
          dstIsDram = dstIsDram,
          requestWriteSize = 9
        )
        pushTransaction(dut, 0 until 64, 0, 0, 6)

        val output = collect(dut, 1).head
        assert(output._1 == 0)
        assert(output._2.slice(5, 15) == (0 until 10))
        assert(output._3 == (((BigInt(1) << 10) - 1) << 5))
        assert(output._4 == 1)
        dut.clock.step(10)
        dut.writeOut.valid.expect(false.B)
      }
    }
  }

  it should "split a partial DRAM write when its valid bytes cross a beat" in {
    simulate(new NeoDMAROTB(params)) { dut =>
      initialize(dut)
      pushSquare(
        dut,
        rows = 1,
        transpose = 6,
        dstBase = 62,
        dstIsDram = true,
        requestWriteSize = 3
      )
      pushTransaction(dut, 0 until 64, 0, 0, 6)

      val output = collect(dut, 2)
      assert(output.map(_._1) == Seq(0, 64))
      assert(output.head._2.slice(62, 64) == Seq(0, 1))
      assert(output(1)._2.take(2) == Seq(2, 3))
      assert(output.map(_._3) == Seq(BigInt(3) << 62, BigInt(3)))
      assert(output.map(_._4) == Seq(2, 1))
    }
  }
}
