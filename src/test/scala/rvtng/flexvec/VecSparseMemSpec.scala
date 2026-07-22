package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import scala.util.Random

class SparseMemSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "SparseMem"

  private val laneCount = 64
  private val bankCount = 32
  private val entriesPerBank = 64
  private val addrBits = 16

  private val params = VecParams(
    laneWidth = laneCount,
    sparsememAddrBits = addrBits,
    sparseBankCount = bankCount,
    sparseEntriesPerBank = entriesPerBank
  )

  private val opLoad = 0
  private val opStore = 1
  private val opAdd = 2
  private val opAnd = 3
  private val opOr = 4
  private val opXor = 5
  private val memorySize = bankCount * entriesPerBank
  private val wordAddrMask = memorySize - 1
  private val allOps = Vector(opLoad, opStore, opAdd, opAnd, opOr, opXor)

  private def maskOf(lanes: Int*): BigInt =
    lanes.foldLeft(BigInt(0))((mask, lane) => mask | (BigInt(1) << lane))

  private def u32(value: BigInt): BigInt =
    value & ((BigInt(1) << 32) - 1)

  private def offsets(pairs: (Int, Int)*): Vector[Int] = {
    val values = Array.fill(laneCount)(0)
    pairs.foreach { case (lane, offset) => values(lane) = offset }
    values.toVector
  }

  private def data(pairs: (Int, BigInt)*): Vector[BigInt] = {
    val values = Array.fill(laneCount)(BigInt(0))
    pairs.foreach { case (lane, value) => values(lane) = value }
    values.toVector
  }

  private def initDut(dut: SparseMem): Unit = {
    dut.req.valid.poke(false.B)
    dut.req.bits.baseAddr.poke(0.U)
    dut.req.bits.op.poke(0.U)
    dut.req.bits.mask.poke(0.U)
    dut.resp.ready.poke(true.B)
    for (i <- 0 until laneCount) {
      dut.req.bits.offset(i).poke(0.U)
      dut.req.bits.inData(i).poke(0.U)
    }
    dut.clock.step(5)
  }

  private def issue(
    dut: SparseMem,
    op: Int,
    offsets: Vector[Int],
    data: Vector[BigInt],
    mask: BigInt,
    base: Int = 0
  ): Unit = {
    require(offsets.length == laneCount)
    require(data.length == laneCount)

    dut.req.valid.poke(true.B)
    dut.req.bits.baseAddr.poke(base.U)
    dut.req.bits.op.poke(op.U)
    dut.req.bits.mask.poke(mask.U)
    for (i <- 0 until laneCount) {
      dut.req.bits.offset(i).poke(offsets(i).U)
      dut.req.bits.inData(i).poke(u32(data(i)).U)
    }

    var cycles = 0
    while (!dut.req.ready.peek().litToBoolean) {
      assert(cycles < 100, "SparseMem request was not accepted")
      dut.clock.step()
      cycles += 1
    }
    dut.clock.step()
    dut.req.valid.poke(false.B)
  }

  private def awaitResponse(dut: SparseMem): Vector[BigInt] = {
    var cycles = 0
    while (!dut.resp.valid.peek().litToBoolean) {
      assert(cycles < 500, "SparseMem response did not arrive")
      dut.clock.step()
      cycles += 1
    }

    val out = Vector.tabulate(laneCount)(i => dut.resp.bits.outData(i).peek().litValue)
    dut.clock.step()
    out
  }

  private def runOp(
    dut: SparseMem,
    op: Int,
    offsets: Vector[Int],
    data: Vector[BigInt],
    mask: BigInt,
    base: Int = 0
  ): Vector[BigInt] = {
    issue(dut, op, offsets, data, mask, base)
    awaitResponse(dut)
  }

  private def expectVec(actual: Vector[BigInt], expected: Vector[BigInt]): Unit = {
    assert(actual.length == expected.length)
    actual.zip(expected).zipWithIndex.foreach { case ((got, exp), lane) =>
      assert(u32(got) == u32(exp), s"lane $lane: got 0x${got.toString(16)}, expected 0x${exp.toString(16)}")
    }
  }

  private def activeLanes(mask: BigInt): Seq[Int] =
    (0 until laneCount).filter(lane => ((mask >> lane) & 1) == 1)

  private def sparseAddr(base: Int, offset: Int): Int =
    (base + offset) & wordAddrMask

  private def reduceOperand(op: Int, lanes: Seq[Int], values: Vector[BigInt]): BigInt = {
    op match {
      case `opAdd` => lanes.map(lane => u32(values(lane))).sum
      case `opAnd` => lanes.foldLeft(BigInt("ffffffff", 16))((acc, lane) => acc & u32(values(lane)))
      case `opOr`  => lanes.foldLeft(BigInt(0))((acc, lane) => acc | u32(values(lane)))
      case `opXor` => lanes.foldLeft(BigInt(0))((acc, lane) => acc ^ u32(values(lane)))
      case _       => BigInt(0)
    }
  }

  private def atomicResult(op: Int, oldData: BigInt, operand: BigInt): BigInt = {
    op match {
      case `opAdd` => u32(oldData + operand)
      case `opAnd` => u32(oldData & operand)
      case `opOr`  => u32(oldData | operand)
      case `opXor` => u32(oldData ^ operand)
      case _       => u32(oldData)
    }
  }

  private def modelOp(
    memory: Array[BigInt],
    op: Int,
    offsets: Vector[Int],
    values: Vector[BigInt],
    mask: BigInt,
    base: Int = 0
  ): Vector[BigInt] = {
    val out = values.map(u32).toArray
    val groups = activeLanes(mask).groupBy(lane => sparseAddr(base, offsets(lane)))

    groups.foreach { case (addr, lanes) =>
      val sortedLanes = lanes.sorted
      val oldData = u32(memory(addr))

      op match {
        case `opLoad` =>
          sortedLanes.foreach(lane => out(lane) = oldData)

        case `opStore` =>
          val repLane = sortedLanes.head
          memory(addr) = u32(values(repLane))

        case `opAdd` | `opAnd` | `opOr` | `opXor` =>
          sortedLanes.foreach(lane => out(lane) = oldData)
          val operand = reduceOperand(op, sortedLanes, values)
          memory(addr) = atomicResult(op, oldData, operand)

        case _ =>
      }
    }

    out.toVector
  }

  private def checkedOp(
    dut: SparseMem,
    memory: Array[BigInt],
    op: Int,
    offsets: Vector[Int],
    values: Vector[BigInt],
    mask: BigInt,
    base: Int = 0
  ): Unit = {
    val expected = modelOp(memory, op, offsets, values, mask, base)
    val actual = runOp(dut, op, offsets, values, mask, base)
    expectVec(actual, expected)
  }

  it should "cover grouped load store and atomic sparse memory operations" in {
    simulate(new SparseMem(params)) { dut =>
      initDut(dut)

      runOp(
        dut,
        opStore,
        offsets = offsets(0 -> 0, 1 -> 1, 2 -> 32, 3 -> 33),
        data = data(0 -> 100, 1 -> 101, 2 -> 132, 3 -> 133),
        mask = maskOf(0, 1, 2, 3)
      )

      val passthrough4 = BigInt("deadbeef", 16)
      val passthrough7 = BigInt("12345678", 16)
      val loadOut = runOp(
        dut,
        opLoad,
        offsets = offsets(0 -> 0, 1 -> 0, 2 -> 32, 3 -> 33, 5 -> 1, 6 -> 33),
        data = data(4 -> passthrough4, 7 -> passthrough7),
        mask = maskOf(0, 1, 2, 3, 5, 6)
      )
      expectVec(
        Vector(loadOut(0), loadOut(1), loadOut(2), loadOut(3), loadOut(4), loadOut(5), loadOut(6), loadOut(7)),
        Vector(BigInt(100), BigInt(100), BigInt(132), BigInt(133), passthrough4, BigInt(101), BigInt(133), passthrough7)
      )

      runOp(
        dut,
        opStore,
        offsets = offsets(2 -> 2, 5 -> 2, 9 -> 2),
        data = data(2 -> 222, 5 -> 555, 9 -> 999),
        mask = maskOf(2, 5, 9)
      )
      val mergedStoreOut = runOp(
        dut,
        opLoad,
        offsets = offsets(0 -> 2, 1 -> 2),
        data = Vector.fill(laneCount)(BigInt(0)),
        mask = maskOf(0, 1)
      )
      expectVec(mergedStoreOut.take(2), Vector(BigInt(222), BigInt(222)))

      runOp(
        dut,
        opStore,
        offsets = offsets(0 -> 6),
        data = data(0 -> 10),
        mask = maskOf(0)
      )
      val addOld = runOp(
        dut,
        opAdd,
        offsets = offsets(0 -> 6, 1 -> 6, 2 -> 6),
        data = data(0 -> 1, 1 -> 2, 2 -> 3, 3 -> 77, 4 -> 88, 5 -> 99),
        mask = maskOf(0, 1, 2)
      )
      expectVec(addOld.take(3), Vector(BigInt(10), BigInt(10), BigInt(10)))
      expectVec(
        runOp(dut, opLoad, offsets(0 -> 6), Vector.fill(laneCount)(BigInt(0)), maskOf(0)).take(1),
        Vector(BigInt(16))
      )

      def writeOne(addr: Int, value: BigInt): Unit = {
        runOp(
          dut,
          opStore,
          offsets = offsets(0 -> addr),
          data = data(0 -> value),
          mask = maskOf(0)
        )
      }

      def readOne(addr: Int): BigInt =
        runOp(
          dut,
          opLoad,
          offsets = offsets(0 -> addr),
          data = Vector.fill(laneCount)(BigInt(0)),
          mask = maskOf(0)
        ).head

      writeOne(7, BigInt("ffff00ff", 16))
      val andOld = runOp(
        dut,
        opAnd,
        offsets = offsets(0 -> 7, 1 -> 7),
        data = data(0 -> BigInt("0fff0fff", 16), 1 -> BigInt("fffffff0", 16)),
        mask = maskOf(0, 1)
      )
      expectVec(andOld.take(2), Vector.fill(2)(BigInt("ffff00ff", 16)))
      assert(u32(readOne(7)) == BigInt("0fff00f0", 16))

      writeOne(8, BigInt("000000f0", 16))
      runOp(
        dut,
        opOr,
        offsets = offsets(0 -> 8, 1 -> 8),
        data = data(0 -> BigInt("00000f00", 16), 1 -> BigInt("0000f000", 16)),
        mask = maskOf(0, 1)
      )
      assert(u32(readOne(8)) == BigInt("0000fff0", 16))

      writeOne(9, BigInt("000000ff", 16))
      runOp(
        dut,
        opXor,
        offsets = offsets(0 -> 9, 1 -> 9),
        data = data(0 -> BigInt("0000000f", 16), 1 -> BigInt("000000f0", 16)),
        mask = maskOf(0, 1)
      )
      assert(u32(readOne(9)) == BigInt("00000000", 16))

      val rng = new Random(0x53504152L)
      val modelMem = Array.fill(memorySize)(BigInt(0))
      val randomAddrPool = (256 until 384).toVector
      randomAddrPool.foreach { addr =>
        val value = u32(BigInt(rng.nextLong()))
        checkedOp(
          dut,
          modelMem,
          opStore,
          offsets = offsets(0 -> addr),
          values = data(0 -> value),
          mask = maskOf(0)
        )
      }

      for (_ <- 0 until 80) {
        val op = allOps(rng.nextInt(allOps.length))
        val activeCount = 1 + rng.nextInt(20)
        val lanes = rng.shuffle((0 until laneCount).toList).take(activeCount).sorted
        val base = Vector(0, 64, 128)(rng.nextInt(3))
        val hotAddr = randomAddrPool(rng.nextInt(randomAddrPool.length))

        val opOffsets = Array.fill(laneCount)(0)
        val opData = Array.fill(laneCount)(BigInt(0))

        lanes.foreach { lane =>
          val addr =
            if (rng.nextInt(100) < 45) {
              hotAddr
            } else if (rng.nextInt(100) < 70) {
              val bank = rng.nextInt(bankCount)
              val rows = randomAddrPool.filter(addr => (addr & (bankCount - 1)) == bank)
              rows(rng.nextInt(rows.length))
            } else {
              randomAddrPool(rng.nextInt(randomAddrPool.length))
            }

          opOffsets(lane) = addr - base
          opData(lane) = u32(BigInt(rng.nextLong()))
        }

        checkedOp(
          dut,
          modelMem,
          op,
          offsets = opOffsets.toVector,
          values = opData.toVector,
          mask = maskOf(lanes: _*),
          base = base
        )
      }
    }
  }
}
