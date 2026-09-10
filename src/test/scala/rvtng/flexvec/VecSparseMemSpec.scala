package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.uram._

import scala.util.Random

class SparseMemSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "SparseMem"

  private val bankCount = 32
  private val entriesPerBank = 64
  private val addrBits = 16

  private val params = VecParams(
    laneWidth = 64,
    sparsememAddrBits = addrBits,
    sparseBankCount = bankCount,
    sparseEntriesPerBank = entriesPerBank
  )
  private val histogramDepth =
    sys.env.get("RVTNG_SPARSE_HIST_DEPTH").fold(params.sparseOutstandingDepth)(_.toInt)
  private val histogramParams = params.copy(sparseOutstandingDepth = histogramDepth)
  private val laneCount = params.sparseLaneWidth

  private def req(dut: SparseMem) = dut.io.ifs(0).a
  private def resp(dut: SparseMem) = dut.io.ifs(0).d
  private def sparseMem(p: VecParams) = new SparseMem(
    p.sparseMemParms, Seq(p.sparseMemChannelParms))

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
    req(dut).valid.poke(false.B)
    req(dut).bits.id.poke(0.U)
    req(dut).bits.baseAddress.poke(0.U)
    req(dut).bits.op.poke(SparseMemOp.load)
    req(dut).bits.atomicOp.poke(SparseMemAtomicOp.add)
    resp(dut).ready.poke(true.B)
    for (lane <- 0 until laneCount) {
      req(dut).bits.lanes(lane).valid.poke(false.B)
      req(dut).bits.lanes(lane).bits.offset.poke(0.U)
      req(dut).bits.lanes(lane).bits.data.poke(0.U)
    }
    dut.clock.step(5)
  }

  private def issue(
    dut: SparseMem,
    op: Int,
    opOffsets: Vector[Int],
    opData: Vector[BigInt],
    mask: BigInt,
    base: Int = 0,
    byteAddressed: Boolean = false
  ): Unit = {
    require(opOffsets.length == laneCount)
    require(opData.length == laneCount)

    req(dut).valid.poke(true.B)
    val encodedBase = if (byteAddressed) base else base * params.sparseWordBytes
    req(dut).bits.id.poke(0.U)
    req(dut).bits.baseAddress.poke(encodedBase.U)
    req(dut).bits.op.poke(
      if (op == opLoad) SparseMemOp.load
      else if (op == opStore) SparseMemOp.store
      else SparseMemOp.atomic)
    req(dut).bits.atomicOp.poke(op match {
      case `opAnd` => SparseMemAtomicOp.and
      case `opOr`  => SparseMemAtomicOp.or
      case `opXor` => SparseMemAtomicOp.xor
      case _       => SparseMemAtomicOp.add
    })
    for (lane <- 0 until laneCount) {
      val encodedOffset =
        if (byteAddressed) opOffsets(lane) else opOffsets(lane) * params.sparseWordBytes
      req(dut).bits.lanes(lane).valid.poke(mask.testBit(lane).B)
      req(dut).bits.lanes(lane).bits.offset.poke(encodedOffset.U)
      req(dut).bits.lanes(lane).bits.data.poke(u32(opData(lane)).U)
    }

    var cycles = 0
    while (!req(dut).ready.peek().litToBoolean) {
      assert(cycles < 100, "SparseMem request was not accepted")
      dut.clock.step()
      cycles += 1
    }
    dut.clock.step()
    req(dut).valid.poke(false.B)
  }

  private def peekResponse(dut: SparseMem): Vector[BigInt] =
    Vector.tabulate(laneCount)(lane => resp(dut).bits.data(lane).peek().litValue)

  private def awaitResponse(dut: SparseMem): Vector[BigInt] = {
    var cycles = 0
    while (!resp(dut).valid.peek().litToBoolean) {
      assert(cycles < 500, "SparseMem response did not arrive")
      dut.clock.step()
      cycles += 1
    }

    val out = peekResponse(dut)
    dut.clock.step()
    out
  }

  private def runOp(
    dut: SparseMem,
    op: Int,
    opOffsets: Vector[Int],
    opData: Vector[BigInt],
    mask: BigInt,
    base: Int = 0
  ): Vector[BigInt] = {
    issue(dut, op, opOffsets, opData, mask, base)
    awaitResponse(dut)
  }

  private def expectVec(actual: Vector[BigInt], expected: Vector[BigInt]): Unit = {
    assert(actual.length == expected.length)
    actual.zip(expected).zipWithIndex.foreach { case ((got, exp), lane) =>
      assert(
        u32(got) == u32(exp),
        s"lane $lane: got 0x${got.toString(16)}, expected 0x${exp.toString(16)}"
      )
    }
  }

  private def activeLanes(mask: BigInt): Vector[Int] =
    (0 until laneCount).filter(mask.testBit).toVector

  private def sparseAddr(base: Int, offset: Int): Int =
    (base + offset) & wordAddrMask

  private def isBinaryAddOperand(value: BigInt): Boolean = {
    val operand = u32(value)
    operand == 0 || operand == 1
  }

  private def atomicResult(op: Int, oldData: BigInt, operand: BigInt): BigInt =
    op match {
      case `opAdd` => u32(oldData + operand)
      case `opAnd` => u32(oldData & operand)
      case `opOr`  => u32(oldData | operand)
      case `opXor` => u32(oldData ^ operand)
      case _       => u32(oldData)
    }

  /** Models the per-bank lowest-lane scheduler used by SparseMem.
    *
    * Loads merge all lanes at the selected physical address. An add whose
    * selected operand is 0 or 1 merges every binary add at that address and
    * uses the count of ones as its operand. Every other operation consumes
    * only the selected lane, so its atomic response observes preceding writes.
    */
  private def modelOp(
    memory: Array[BigInt],
    op: Int,
    opOffsets: Vector[Int],
    values: Vector[BigInt],
    mask: BigInt,
    base: Int = 0
  ): Vector[BigInt] = {
    val out = values.map(u32).toArray
    val lanesByBank = activeLanes(mask).groupBy { lane =>
      sparseAddr(base, opOffsets(lane)) & (bankCount - 1)
    }

    lanesByBank.values.foreach { bankLanes =>
      var pending = bankLanes.sorted
      while (pending.nonEmpty) {
        val selected = pending.head
        val selectedAddr = sparseAddr(base, opOffsets(selected))
        val selectedIsBinaryAdd = op == opAdd && isBinaryAddOperand(values(selected))
        val group =
          if (op == opLoad) {
            pending.filter(lane => sparseAddr(base, opOffsets(lane)) == selectedAddr)
          } else if (selectedIsBinaryAdd) {
            pending.filter { lane =>
              sparseAddr(base, opOffsets(lane)) == selectedAddr &&
                isBinaryAddOperand(values(lane))
            }
          } else {
            Vector(selected)
          }

        val oldData = u32(memory(selectedAddr))
        op match {
          case `opLoad` =>
            group.foreach(lane => out(lane) = oldData)

          case `opStore` =>
            memory(selectedAddr) = u32(values(selected))

          case `opAdd` | `opAnd` | `opOr` | `opXor` =>
            group.foreach(lane => out(lane) = oldData)
            val operand =
              if (selectedIsBinaryAdd) {
                BigInt(group.count(lane => u32(values(lane)) == 1))
              } else {
                u32(values(selected))
              }
            memory(selectedAddr) = atomicResult(op, oldData, operand)

          case _ =>
        }

        val completed = group.toSet
        pending = pending.filterNot(completed.contains)
      }
    }

    out.toVector
  }

  private def checkedOp(
    dut: SparseMem,
    memory: Array[BigInt],
    op: Int,
    opOffsets: Vector[Int],
    values: Vector[BigInt],
    mask: BigInt,
    base: Int = 0
  ): Vector[BigInt] = {
    val expected = modelOp(memory, op, opOffsets, values, mask, base)
    val actual = runOp(dut, op, opOffsets, values, mask, base)
    expectVec(actual, expected)
    actual
  }

  it should "match directed merge rules, backpressure, and the randomized model" in {
    simulate(sparseMem(params)) { dut =>
      initDut(dut)
      assert(laneCount == 32)
      val modelMem = Array.fill(memorySize)(BigInt(0))

      def writeOne(addr: Int, value: BigInt): Unit = {
        checkedOp(
          dut,
          modelMem,
          opStore,
          offsets(0 -> addr),
          data(0 -> value),
          maskOf(0)
        )
      }

      def readOne(addr: Int): BigInt =
        checkedOp(
          dut,
          modelMem,
          opLoad,
          offsets(0 -> addr),
          Vector.fill(laneCount)(BigInt(0)),
          maskOf(0)
        ).head

      // Same-address loads merge and broadcast one old value. Inactive lanes
      // retain their input data.
      writeOne(0, 100)
      val passthrough = BigInt("deadbeef", 16)
      val loadOut = checkedOp(
        dut,
        modelMem,
        opLoad,
        offsets(0 -> 0, 1 -> 0, 2 -> 0),
        data(4 -> passthrough),
        maskOf(0, 1, 2)
      )
      expectVec(
        Vector(loadOut(0), loadOut(1), loadOut(2), loadOut(4)),
        Vector(BigInt(100), BigInt(100), BigInt(100), passthrough)
      )

      // Stores are not merged. Lowest lanes execute first, so the highest
      // colliding lane is the final writer.
      checkedOp(
        dut,
        modelMem,
        opStore,
        offsets(2 -> 2, 5 -> 2, 9 -> 2),
        data(2 -> 222, 5 -> 555, 9 -> 999),
        maskOf(2, 5, 9)
      )
      assert(readOne(2) == 999)

      // Binary adds merge even when zero-valued lanes are present. The
      // non-binary lane executes afterwards and observes the merged update.
      writeOne(6, 10)
      val mixedAddOut = checkedOp(
        dut,
        modelMem,
        opAdd,
        offsets(0 -> 6, 1 -> 6, 2 -> 6, 3 -> 6),
        data(0 -> 0, 1 -> 1, 2 -> 2, 3 -> 1),
        maskOf(0, 1, 2, 3)
      )
      expectVec(mixedAddOut.take(4), Vector(10, 10, 12, 10).map(BigInt(_)))
      assert(readOne(6) == 14)

      // This is the common LSU two-beat histogram pattern: each half-vector
      // collapses to one add of 32, and the second request must observe the
      // first request's writeback.
      writeOne(10, 20)
      val allLanes = (0 until laneCount)
      val fullMask = maskOf(allLanes: _*)
      val sameAddress = Vector.fill(laneCount)(10)
      val allOnes = Vector.fill(laneCount)(BigInt(1))
      expectVec(
        checkedOp(dut, modelMem, opAdd, sameAddress, allOnes, fullMask),
        Vector.fill(laneCount)(BigInt(20))
      )
      expectVec(
        checkedOp(dut, modelMem, opAdd, sameAddress, allOnes, fullMask),
        Vector.fill(laneCount)(BigInt(52))
      )
      assert(readOne(10) == 84)

      // AND/OR/XOR never merge: the second lane returns the value produced by
      // the first lane rather than the original value.
      writeOne(7, BigInt("ffff00ff", 16))
      val andOut = checkedOp(
        dut,
        modelMem,
        opAnd,
        offsets(0 -> 7, 1 -> 7),
        data(0 -> BigInt("0fff0fff", 16), 1 -> BigInt("fffffff0", 16)),
        maskOf(0, 1)
      )
      expectVec(
        andOut.take(2),
        Vector(BigInt("ffff00ff", 16), BigInt("0fff00ff", 16))
      )
      assert(readOne(7) == BigInt("0fff00f0", 16))

      writeOne(8, BigInt("000000f0", 16))
      val orOut = checkedOp(
        dut,
        modelMem,
        opOr,
        offsets(0 -> 8, 1 -> 8),
        data(0 -> BigInt("00000f00", 16), 1 -> BigInt("0000f000", 16)),
        maskOf(0, 1)
      )
      expectVec(orOut.take(2), Vector(BigInt("f0", 16), BigInt("ff0", 16)))
      assert(readOne(8) == BigInt("fff0", 16))

      writeOne(9, BigInt("000000ff", 16))
      val xorOut = checkedOp(
        dut,
        modelMem,
        opXor,
        offsets(0 -> 9, 1 -> 9),
        data(0 -> BigInt("0000000f", 16), 1 -> BigInt("000000f0", 16)),
        maskOf(0, 1)
      )
      expectVec(xorOut.take(2), Vector(BigInt("ff", 16), BigInt("f0", 16)))
      assert(readOne(9) == 0)

      val maskZeroData = Vector.tabulate(laneCount)(lane => u32(BigInt("80000000", 16) + lane))
      expectVec(
        runOp(dut, opLoad, offsets(), maskZeroData, mask = 0),
        maskZeroData
      )

      // The completed vector response must remain valid and bit-for-bit stable
      // while the consumer applies backpressure.
      val heldExpected = modelOp(
        modelMem,
        opLoad,
        offsets(0 -> 0, 1 -> 0),
        data(3 -> BigInt("12345678", 16)),
        maskOf(0, 1)
      )
      resp(dut).ready.poke(false.B)
      issue(
        dut,
        opLoad,
        offsets(0 -> 0, 1 -> 0),
        data(3 -> BigInt("12345678", 16)),
        maskOf(0, 1)
      )
      var responseWait = 0
      while (!resp(dut).valid.peek().litToBoolean) {
        assert(responseWait < 100, "backpressured SparseMem response did not arrive")
        dut.clock.step()
        responseWait += 1
      }
      val heldResponse = peekResponse(dut)
      expectVec(heldResponse, heldExpected)
      for (_ <- 0 until 3) {
        resp(dut).valid.expect(true.B)
        req(dut).ready.expect(true.B)
        expectVec(peekResponse(dut), heldResponse)
        dut.clock.step()
      }
      resp(dut).ready.poke(true.B)
      resp(dut).valid.expect(true.B)
      dut.clock.step()
      resp(dut).valid.expect(false.B)

      // Pre-initialize every randomized address so no check depends on SRAM
      // power-up contents.
      val rng = new Random(0x53504152L)
      val randomAddrPool = (256 until 320).toVector
      randomAddrPool.foreach { addr =>
        writeOne(addr, u32(BigInt(rng.nextLong())))
      }

      for (_ <- 0 until 80) {
        val op = allOps(rng.nextInt(allOps.length))
        val activeCount = 1 + rng.nextInt(laneCount / 2)
        val lanes = rng.shuffle((0 until laneCount).toList).take(activeCount).sorted
        val base = Vector(0, 64, 128)(rng.nextInt(3))
        val hotAddr = randomAddrPool(rng.nextInt(randomAddrPool.length))
        val opOffsets = Array.fill(laneCount)(0)
        val opData = Array.fill(laneCount)(u32(BigInt(rng.nextLong())))

        lanes.foreach { lane =>
          val addr =
            if (rng.nextInt(100) < 45) {
              hotAddr
            } else if (rng.nextInt(100) < 70) {
              val bank = rng.nextInt(bankCount)
              val sameBankRows = randomAddrPool.filter(addr => (addr & (bankCount - 1)) == bank)
              sameBankRows(rng.nextInt(sameBankRows.length))
            } else {
              randomAddrPool(rng.nextInt(randomAddrPool.length))
            }

          opOffsets(lane) = addr - base
          opData(lane) =
            if (op == opAdd && rng.nextInt(100) < 65) BigInt(rng.nextInt(2))
            else u32(BigInt(rng.nextLong()))
        }

        checkedOp(
          dut,
          modelMem,
          op,
          opOffsets.toVector,
          opData.toVector,
          maskOf(lanes: _*),
          base
        )
      }
    }
  }

  it should "interpret requests as byte addresses and ignore the low two bits" in {
    simulate(sparseMem(params)) { dut =>
      initDut(dut)
      val stored = BigInt("cafef00d", 16)
      issue(
        dut,
        opStore,
        offsets(0 -> 4),
        data(0 -> stored),
        maskOf(0),
        byteAddressed = true
      )
      awaitResponse(dut)

      issue(
        dut,
        opLoad,
        offsets(0 -> 7),
        Vector.fill(laneCount)(BigInt(0)),
        maskOf(0),
        byteAddressed = true
      )
      assert(awaitResponse(dut).head == stored)
    }
  }

  it should "queue the configured requests and return them in acceptance order" in {
    simulate(sparseMem(params)) { dut =>
      initDut(dut)
      resp(dut).ready.poke(false.B)

      issue(dut, opStore, offsets(0 -> 0), data(0 -> 10), maskOf(0))
      issue(dut, opStore, offsets(0 -> 0), data(0 -> 20), maskOf(0))
      issue(dut, opLoad, offsets(0 -> 0), data(), maskOf(0))
      val passthrough = Vector.tabulate(laneCount)(lane => BigInt(1000 + lane))
      issue(dut, opLoad, offsets(), passthrough, mask = 0)
      val finalPassthrough =
        Vector.tabulate(laneCount)(lane => BigInt(2000 + lane))
      issue(dut, opLoad, offsets(), finalPassthrough, mask = 0)

      req(dut).ready.expect(false.B)
      resp(dut).ready.poke(true.B)
      assert(awaitResponse(dut).head == 10)
      assert(awaitResponse(dut).head == 20)
      assert(awaitResponse(dut).head == 20)
      expectVec(awaitResponse(dut), passthrough)
      expectVec(awaitResponse(dut), finalPassthrough)
      req(dut).ready.expect(true.B)
    }
  }

  it should "sustain the RadixSort histogram trace with ordered responses" in {
    simulate(sparseMem(histogramParams)) { dut =>
      initDut(dut)

      val fullMask = (BigInt(1) << laneCount) - 1
      val zeroData = Vector.fill(laneCount)(BigInt(0))
      for (baseBucket <- 0 until 64 by laneCount) {
        issue(
          dut,
          opStore,
          Vector.tabulate(laneCount)(lane => baseBucket + lane),
          zeroData,
          fullMask
        )
        awaitResponse(dut)
      }

      val inputCount = 64 * 1024
      val input = Vector.tabulate(inputCount) { index =>
        BigInt(0x00800000L + ((index * 40503 + 17) & 0xffff).toLong * 0x7f00L)
      }
      val requestBuckets = input
        .grouped(laneCount)
        .map(_.map(bits => ((bits >> 26) & 0x3f).toInt).toVector)
        .toVector

      val expectedCounts = Array.fill(64)(BigInt(0))
      val expectedResponses = requestBuckets.map { buckets =>
        val oldData = buckets.map(expectedCounts)
        buckets.foreach(bucket => expectedCounts(bucket) += 1)
        oldData
      }

      resp(dut).ready.poke(true.B)
      var nextRequest = 0
      var nextResponse = 0
      var cycles = 0L
      var requestStalls = 0L
      while (nextResponse < requestBuckets.length) {
        val requestValid = nextRequest < requestBuckets.length
        req(dut).valid.poke(requestValid.B)
        if (requestValid) {
          req(dut).bits.id.poke(0.U)
          req(dut).bits.baseAddress.poke(0.U)
          req(dut).bits.op.poke(SparseMemOp.atomic)
          req(dut).bits.atomicOp.poke(SparseMemAtomicOp.add)
          for (lane <- 0 until laneCount) {
            req(dut).bits.lanes(lane).valid.poke(true.B)
            req(dut).bits.lanes(lane).bits.offset
              .poke((requestBuckets(nextRequest)(lane) * 4).U)
            req(dut).bits.lanes(lane).bits.data.poke(1.U)
          }
        }

        val requestFire = requestValid && req(dut).ready.peek().litToBoolean
        val responseFire = resp(dut).valid.peek().litToBoolean
        if (requestValid && !requestFire) requestStalls += 1
        if (responseFire) {
          expectVec(peekResponse(dut), expectedResponses(nextResponse))
        }

        dut.clock.step()
        if (requestFire) nextRequest += 1
        if (responseFire) nextResponse += 1
        cycles += 1
        assert(cycles < 20000, "RadixSort SparseMem histogram trace timed out")
      }
      req(dut).valid.poke(false.B)

      val actualCounts = (0 until 64 by laneCount).flatMap { baseBucket =>
        runOp(
          dut,
          opLoad,
          Vector.tabulate(laneCount)(lane => baseBucket + lane),
          zeroData,
          fullMask
        )
      }.toVector
      expectVec(actualCounts, expectedCounts.toVector)

      println(f"[SparseMem radix perf] depth=$histogramDepth%d " +
        f"requests=${requestBuckets.length}%d cycles=$cycles%d " +
        f"requests/cycle=${requestBuckets.length.toDouble / cycles}%.6f " +
        f"request-stalls=$requestStalls%d")
    }
  }

  it should "preserve mixed overlapping requests while response credits fill" in {
    simulate(sparseMem(params)) { dut =>
      initDut(dut)
      val random = new Random(0x5a125e)
      val memory = Array.fill(memorySize)(BigInt(0))
      val fullMask = (BigInt(1) << laneCount) - 1
      for (row <- 0 until 8) {
        checkedOp(dut, memory, opStore,
          Vector.tabulate(laneCount)(lane => row * bankCount + lane),
          Vector.fill(laneCount)(BigInt(0)), fullMask)
      }

      val requests = Vector.tabulate(96) { index =>
        val op = allOps(index % allOps.length)
        val addresses = Vector.fill(laneCount)(random.nextInt(8 * bankCount))
        val values = Vector.fill(laneCount) {
          if (op == opAdd && random.nextBoolean()) BigInt(random.nextInt(2))
          else BigInt(32, random)
        }
        val mask = if (index % 13 == 0) BigInt(0) else BigInt(laneCount, random)
        (op, addresses, values, mask)
      }
      val expected = scala.collection.mutable.Queue.empty[Vector[BigInt]]
      var sent = 0
      var received = 0
      var cycle = 0
      var fullCycles = 0
      while (received < requests.length) {
        val ready = cycle % 47 >= 25 && random.nextBoolean()
        resp(dut).ready.poke(ready.B)
        req(dut).valid.poke((sent < requests.length).B)
        if (sent < requests.length) {
          val (op, addresses, values, mask) = requests(sent)
          req(dut).bits.id.poke((sent % 16).U)
          req(dut).bits.baseAddress.poke(0.U)
          req(dut).bits.op.poke(
            if (op == opLoad) SparseMemOp.load
            else if (op == opStore) SparseMemOp.store else SparseMemOp.atomic)
          req(dut).bits.atomicOp.poke(op match {
            case `opAnd` => SparseMemAtomicOp.and
            case `opOr` => SparseMemAtomicOp.or
            case `opXor` => SparseMemAtomicOp.xor
            case _ => SparseMemAtomicOp.add
          })
          for (lane <- 0 until laneCount) {
            req(dut).bits.lanes(lane).valid.poke(mask.testBit(lane).B)
            req(dut).bits.lanes(lane).bits.offset.poke((addresses(lane) * 4).U)
            req(dut).bits.lanes(lane).bits.data.poke(values(lane).U)
          }
          if (req(dut).ready.peek().litToBoolean) {
            expected.enqueue(modelOp(memory, op, addresses, values, mask))
            sent += 1
          }
        }
        if (sent - received == params.sparseOutstandingDepth) fullCycles += 1
        if (ready && resp(dut).valid.peek().litToBoolean) {
          resp(dut).bits.id.expect((received % 16).U)
          expectVec(peekResponse(dut), expected.dequeue())
          received += 1
        }
        dut.clock.step()
        cycle += 1
        assert(cycle < 10000, "overlapping SparseMem requests did not complete")
      }
      assert(fullCycles > 0, "response backpressure did not exhaust credits")
      assert(expected.isEmpty)
    }
  }

  it should "route contending Bank responses back to the originating Channel" in {
    val memoryParams = SparseMemParms(
      bankCount = 2,
      entriesPerBank = 4,
      wordBytes = 4
    )
    val channelParams = SparseMemChannelParms(
      laneCount = 2,
      addressBits = 6,
      idWidth = 4,
      fifoSize = 2
    )

    simulate(new SparseMem(
      memoryParams,
      Seq(channelParams, channelParams)
    )) { dut =>
      for (channel <- 0 until 2) {
        val port = dut.io.ifs(channel)
        port.a.valid.poke(false.B)
        port.a.bits.id.poke(0.U)
        port.a.bits.baseAddress.poke(0.U)
        port.a.bits.op.poke(SparseMemOp.load)
        port.a.bits.atomicOp.poke(SparseMemAtomicOp.add)
        port.d.ready.poke(false.B)
        for (lane <- 0 until 2) {
          port.a.bits.lanes(lane).valid.poke(false.B)
          port.a.bits.lanes(lane).bits.offset.poke(0.U)
          port.a.bits.lanes(lane).bits.data.poke(0.U)
        }
      }
      dut.clock.step(5)

      def transact(
        op: SparseMemOp.Type,
        ids: Seq[Int],
        addresses: Seq[Int],
        operands: Seq[Int]
      ): Seq[(BigInt, BigInt)] = {
        require(ids.length == 2 && addresses.length == 2 && operands.length == 2)
        for (channel <- 0 until 2) {
          val port = dut.io.ifs(channel)
          port.d.ready.poke(false.B)
          port.a.valid.poke(true.B)
          port.a.bits.id.poke(ids(channel).U)
          port.a.bits.baseAddress.poke(addresses(channel).U)
          port.a.bits.op.poke(op)
          port.a.bits.atomicOp.poke(SparseMemAtomicOp.add)
          port.a.bits.lanes(0).valid.poke(true.B)
          port.a.bits.lanes(0).bits.offset.poke(0.U)
          port.a.bits.lanes(0).bits.data.poke(operands(channel).U)
          port.a.bits.lanes(1).valid.poke(false.B)
          port.a.bits.lanes(1).bits.offset.poke(0.U)
          port.a.bits.lanes(1).bits.data.poke(0.U)
        }

        val accepted = Array.fill(2)(false)
        var issueCycles = 0
        while (!accepted.forall(identity)) {
          for (channel <- 0 until 2) {
            if (!accepted(channel) &&
              dut.io.ifs(channel).a.ready.peek().litToBoolean) {
              accepted(channel) = true
            }
          }
          dut.clock.step()
          for (channel <- 0 until 2 if accepted(channel)) {
            dut.io.ifs(channel).a.valid.poke(false.B)
          }
          issueCycles += 1
          assert(issueCycles < 20, "both SparseMem Channels must accept requests")
        }

        for (channel <- 0 until 2) {
          dut.io.ifs(channel).d.ready.poke(true.B)
        }
        val responses = Array.fill[Option[(BigInt, BigInt)]](2)(None)
        var responseCycles = 0
        while (responses.exists(_.isEmpty)) {
          for (channel <- 0 until 2 if responses(channel).isEmpty) {
            val port = dut.io.ifs(channel).d
            if (port.valid.peek().litToBoolean) {
              responses(channel) = Some(
                port.bits.id.peek().litValue -> port.bits.data(0).peek().litValue)
            }
          }
          dut.clock.step()
          responseCycles += 1
          assert(responseCycles < 50,
            "both SparseMem Channels must receive their responses")
        }
        responses.map(_.get).toSeq
      }

      // Byte addresses 0 and 8 are different rows in physical Bank 0.
      val storeResponses = transact(
        SparseMemOp.store,
        ids = Seq(3, 9),
        addresses = Seq(0, 8),
        operands = Seq(11, 22)
      )
      assert(storeResponses == Seq(BigInt(3) -> BigInt(11),
        BigInt(9) -> BigInt(22)))

      val loadResponses = transact(
        SparseMemOp.load,
        ids = Seq(4, 10),
        addresses = Seq(0, 8),
        operands = Seq(0, 0)
      )
      assert(loadResponses == Seq(BigInt(4) -> BigInt(11),
        BigInt(10) -> BigInt(22)))
    }
  }

  private def initBank(dut: SparseMemBank): Unit = {
    dut.io.req.valid.poke(false.B)
    dut.io.req.bits.source.poke(0.U)
    dut.io.req.bits.row.poke(0.U)
    dut.io.req.bits.op.poke(SparseMemOp.load)
    dut.io.req.bits.atomicOp.poke(SparseMemAtomicOp.add)
    dut.io.req.bits.operand.poke(0.U)
    dut.io.req.bits.laneMask.poke(0.U)
    dut.io.resp.ready.poke(true.B)
    dut.clock.step(5)
  }

  private def pokeBankReq(
    dut: SparseMemBank,
    op: SparseMemOp.Type,
    row: Int,
    operand: BigInt,
    laneMask: BigInt,
    atomicOp: SparseMemAtomicOp.Type = SparseMemAtomicOp.add
  ): Unit = {
    dut.io.req.valid.poke(true.B)
    dut.io.req.bits.source.poke(0.U)
    dut.io.req.bits.row.poke(row.U)
    dut.io.req.bits.op.poke(op)
    dut.io.req.bits.atomicOp.poke(atomicOp)
    dut.io.req.bits.operand.poke(u32(operand).U)
    dut.io.req.bits.laneMask.poke(laneMask.U)
  }

  private def awaitBankResponse(
    dut: SparseMemBank,
    expectedLaneMask: BigInt,
    expectedData: Option[BigInt]
  ): Unit = {
    var cycles = 0
    while (!dut.io.resp.valid.peek().litToBoolean) {
      assert(cycles < 20, "SparseMemBank response did not arrive")
      dut.clock.step()
      cycles += 1
    }
    dut.io.resp.bits.laneMask.expect(expectedLaneMask.U)
    dut.io.resp.bits.hasData.expect(expectedData.nonEmpty.B)
    expectedData.foreach(value => dut.io.resp.bits.data.expect(u32(value).U))
    dut.clock.step()
  }

  it should "pipeline Bank SRAM access and block the atomic writeback cycle" in {
    simulate(new SparseMemBank(params.sparseMemParms, laneCount)) { dut =>
      initBank(dut)
      val row = 3

      // Preload row 3. The store itself also demonstrates that the bank input
      // is a real register rather than a flow-through response path.
      pokeBankReq(dut, SparseMemOp.store, row, operand = 10, laneMask = maskOf(0))
      dut.io.req.ready.expect(true.B)
      dut.io.resp.valid.expect(false.B)
      dut.clock.step()
      dut.io.req.valid.poke(false.B)
      dut.io.resp.valid.expect(false.B)
      dut.clock.step()
      awaitBankResponse(dut, maskOf(0), expectedData = None)

      // C0: accept atomic into the Bank input register. It cannot reach SRAM
      // and return a response in the same cycle. The deferred one-mask has
      // three bits set, so the registered reduction produces an add of three.
      pokeBankReq(
        dut,
        SparseMemOp.atomic,
        row,
        operand = BigInt("b", 16),
        laneMask = maskOf(0, 1, 2)
      )
      dut.io.req.ready.expect(true.B)
      dut.io.resp.valid.expect(false.B)
      dut.clock.step()

      // C1: the atomic read can issue from the registered request, while a
      // following load is accepted into the same elastic input slot.
      dut.io.resp.valid.expect(false.B)
      pokeBankReq(dut, SparseMemOp.load, row, operand = 0, laneMask = maskOf(1))
      dut.io.req.ready.expect(true.B)
      dut.clock.step()

      // C2: atomic writeback occupies the bank. A third request held valid is
      // explicitly rejected in this cycle, and raw oldData has not bypassed
      // the registered Bank response path.
      pokeBankReq(dut, SparseMemOp.load, row = 4, operand = 0, laneMask = maskOf(2))
      dut.io.req.ready.expect(false.B)
      dut.io.resp.valid.expect(false.B)
      dut.clock.step()
      dut.io.req.valid.poke(false.B)

      // C3: the registered atomic response reaches the Bank output, and only
      // now may the buffered load issue. The rejected third request did not
      // replace it.
      dut.io.req.ready.expect(true.B)
      dut.io.resp.valid.expect(true.B)
      dut.io.resp.bits.hasData.expect(true.B)
      dut.io.resp.bits.laneMask.expect(maskOf(0, 1, 2).U)
      dut.io.resp.bits.data.expect(10.U)
      dut.clock.step()

      // The following load observes the atomic writeback, proving the RAW
      // exclusion. Its Bank response is absent for the SRAM-return cycle and
      // becomes visible one cycle later.
      dut.io.resp.valid.expect(false.B)
      dut.clock.step()
      dut.io.resp.valid.expect(true.B)
      dut.io.resp.bits.hasData.expect(true.B)
      dut.io.resp.bits.laneMask.expect(maskOf(1).U)
      dut.io.resp.bits.data.expect(13.U)
      dut.clock.step()

      // Fill the two-entry response queue while its consumer is stalled. A
      // third request may sit in the elastic input register, but no SRAM work
      // can issue without a reserved response credit.
      dut.io.resp.ready.poke(false.B)
      pokeBankReq(dut, SparseMemOp.store, row = 4, operand = 40, laneMask = maskOf(3))
      dut.io.req.ready.expect(true.B)
      dut.clock.step()
      pokeBankReq(dut, SparseMemOp.store, row = 5, operand = 50, laneMask = maskOf(4))
      dut.io.req.ready.expect(true.B)
      dut.clock.step()
      pokeBankReq(dut, SparseMemOp.store, row = 6, operand = 60, laneMask = maskOf(5))
      dut.io.req.ready.expect(true.B)
      dut.clock.step()

      pokeBankReq(dut, SparseMemOp.store, row = 7, operand = 70, laneMask = maskOf(6))
      dut.io.req.ready.expect(false.B)
      dut.io.resp.valid.expect(true.B)
      dut.io.resp.bits.laneMask.expect(maskOf(3).U)
      dut.clock.step()
      dut.io.req.ready.expect(false.B)
      dut.io.resp.valid.expect(true.B)
      dut.io.resp.bits.laneMask.expect(maskOf(3).U)

      // Dequeueing returns a credit combinationally: the buffered request can
      // issue and the externally held request can replace it in the same beat.
      dut.io.resp.ready.poke(true.B)
      dut.io.req.ready.expect(true.B)
      dut.clock.step()
      dut.io.req.valid.poke(false.B)
      dut.io.resp.valid.expect(true.B)
      dut.io.resp.bits.laneMask.expect(maskOf(4).U)
      dut.clock.step()
      dut.io.resp.valid.expect(true.B)
      dut.io.resp.bits.laneMask.expect(maskOf(5).U)
      dut.clock.step()
      dut.io.resp.valid.expect(true.B)
      dut.io.resp.bits.laneMask.expect(maskOf(6).U)
      dut.clock.step()
    }
  }
}
