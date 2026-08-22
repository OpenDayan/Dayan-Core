package rvtng.neodma

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

class NeoDMATaskGenSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "NeoDMATaskGen"

  private val params = NeoDMAParams(log2MaxOutStanding = 6, maxBurstLen = 8)

  private def pokeTaskBits(
    dut: NeoDMATaskGen,
    transpose: Int,
    block: Int,
    blockPadding: Int,
    dim0: Int = 0,
    src: BigInt = 0,
    dst: BigInt = 0,
    inBlockStride: Int = 64,
    outBlockStride: Int = 64,
    inDim0Stride: Int = 64,
    outDim0Stride: Int = 64,
    notify: Boolean = true,
    dim1: Int = 0,
    dim2: Int = 0,
    inDim1Stride: Int = 0,
    inDim2Stride: Int = 0,
    outDim1Stride: Int = 0,
    outDim2Stride: Int = 0
  ): Unit = {
    dut.taskIn.bits.src.poke(src.U)
    dut.taskIn.bits.dst.poke(dst.U)
    dut.taskIn.bits.srcIsDram.poke(true.B)
    dut.taskIn.bits.dstIsDram.poke(true.B)
    dut.taskIn.bits.notifyCompletion.poke(notify.B)
    dut.taskIn.bits.uramRange.lo.poke(0.U)
    dut.taskIn.bits.uramRange.hi.poke(48.U)
    val control = dut.taskIn.bits.control
    control.block.poke(block.U)
    control.dim0.poke(dim0.U)
    control.dim1.poke(dim1.U)
    control.dim2.poke(dim2.U)
    control.inBlockStride.poke(inBlockStride.U)
    control.inDim0Stride.poke(inDim0Stride.U)
    control.inDim1Stride.poke(inDim1Stride.U)
    control.inDim2Stride.poke(inDim2Stride.U)
    control.outBlockStride.poke(outBlockStride.U)
    control.outDim0Stride.poke(outDim0Stride.U)
    control.outDim1Stride.poke(outDim1Stride.U)
    control.outDim2Stride.poke(outDim2Stride.U)
    control.transpose.poke(transpose.U)
    control.blockPadding.poke(blockPadding.U)
    control.requestReadSize.poke(63.U)
    control.paddingValue.poke(0.U)
    control.uramReadSwizzle.poke(0.U)
    control.uramWriteSwizzle.poke(0.U)
    control.requestWriteSize.poke(63.U)
  }

  private def pokeTask(
    dut: NeoDMATaskGen,
    transpose: Int,
    block: Int,
    blockPadding: Int,
    dim0: Int = 0,
    src: BigInt = 0,
    dst: BigInt = 0,
    inBlockStride: Int = 64,
    outBlockStride: Int = 64,
    inDim0Stride: Int = 64,
    outDim0Stride: Int = 64,
    notify: Boolean = true,
    dim1: Int = 0,
    dim2: Int = 0,
    inDim1Stride: Int = 0,
    inDim2Stride: Int = 0,
    outDim1Stride: Int = 0,
    outDim2Stride: Int = 0
  ): Unit = {
    pokeTaskBits(
      dut,
      transpose,
      block,
      blockPadding,
      dim0,
      src,
      dst,
      inBlockStride,
      outBlockStride,
      inDim0Stride,
      outDim0Stride,
      notify,
      dim1,
      dim2,
      inDim1Stride,
      inDim2Stride,
      outDim1Stride,
      outDim2Stride
    )
    dut.taskIn.valid.poke(true.B)
    while (!dut.taskIn.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.taskIn.valid.poke(false.B)
  }

  private def initialize(dut: NeoDMATaskGen): Unit = {
    dut.taskIn.valid.poke(false.B)
    dut.squareOut.ready.poke(true.B)
    dut.readOut.ready.poke(true.B)
    dut.release.valid.poke(false.B)
    dut.release.bits.poke(0.U)
    dut.clock.step(2)
  }

  private def decodedReadBeats(dut: NeoDMATaskGen): Int =
    dut.readOut.bits.beatsMinusOne.peek().litValue.toInt + 1

  private def runUntil(dut: NeoDMATaskGen, maxCycles: Int)(done: => Boolean)(observe: => Unit): Unit = {
    var cycles = 0
    while (!done && cycles < maxCycles) {
      observe
      dut.clock.step()
      cycles += 1
    }
    assert(done, s"NeoDMATaskGen did not finish within $maxCycles cycles")
  }

  it should "expand transpose zero to a complete square" in {
    simulate(new NeoDMATaskGen(params)) { dut =>
      initialize(dut)
      pokeTask(dut, transpose = 0, block = 0, blockPadding = 0)

      var squareRows = 0
      var readBeats = 0
      var paddingBeats = 0
      var paddingRequests = 0
      runUntil(dut, 300)(squareRows != 0 && readBeats + paddingBeats == 64) {
        if (dut.squareOut.valid.peek().litToBoolean) {
          squareRows = dut.squareOut.bits.rows.peek().litValue.toInt
        }
        if (dut.readOut.valid.peek().litToBoolean) {
          if (dut.readOut.bits.source.peek().litValue == NeoDMAReadSource.padding.litValue) {
            paddingBeats += decodedReadBeats(dut)
            paddingRequests += 1
          } else {
            readBeats += decodedReadBeats(dut)
          }
        }
      }
      assert(squareRows == 64)
      assert(readBeats == 1)
      assert(paddingBeats == 63)
      assert(paddingRequests == 8)
    }
  }

  it should "issue one extra physical beat for an unaligned run" in {
    simulate(new NeoDMATaskGen(params)) { dut =>
      initialize(dut)
      pokeTask(dut, transpose = 6, block = 1, blockPadding = 1, src = 1, dst = 1)

      val requests = ArrayBuffer.empty[(BigInt, Int)]
      var squareRows = 0
      runUntil(dut, 100)(squareRows != 0 && requests.size == 1) {
        if (dut.squareOut.valid.peek().litToBoolean) squareRows = dut.squareOut.bits.rows.peek().litValue.toInt
        if (dut.readOut.valid.peek().litToBoolean) {
          requests += ((dut.readOut.bits.addr.peek().litValue, decodedReadBeats(dut)))
        }
      }
      assert(squareRows == 2)
      assert(requests.toSeq == Seq((BigInt(0), 3)))
    }
  }

  it should "keep each noncontiguous unaligned row in a two-beat request" in {
    simulate(new NeoDMATaskGen(params)) { dut =>
      initialize(dut)
      pokeTask(
        dut,
        transpose = 6,
        block = 1,
        blockPadding = 1,
        src = 1,
        inBlockStride = 128
      )

      val requests = ArrayBuffer.empty[(BigInt, Int)]
      runUntil(dut, 100)(requests.size == 2) {
        if (dut.readOut.valid.peek().litToBoolean) {
          requests += ((dut.readOut.bits.addr.peek().litValue, decodedReadBeats(dut)))
        }
      }
      assert(requests.toSeq == Seq((BigInt(0), 2), (BigInt(128), 2)))
    }
  }

  it should "recompute alignment for every row of a non-64-byte stride" in {
    simulate(new NeoDMATaskGen(params)) { dut =>
      initialize(dut)
      pokeTask(
        dut,
        transpose = 6,
        block = 3,
        blockPadding = 3,
        src = 0,
        dst = 3,
        inBlockStride = 96,
        outBlockStride = 80
      )

      val squares = ArrayBuffer.empty[(Int, Int, BigInt)]
      val requests = ArrayBuffer.empty[(BigInt, Int, Int, Int)]
      runUntil(dut, 100)(squares.size == 4 && requests.size == 4) {
        if (dut.squareOut.valid.peek().litToBoolean) {
          squares += ((
            dut.squareOut.bits.firstId.peek().litValue.toInt,
            dut.squareOut.bits.transactionCount.peek().litValue.toInt,
            dut.squareOut.bits.dstBase.peek().litValue
          ))
        }
        if (dut.readOut.valid.peek().litToBoolean) {
          requests += ((
            dut.readOut.bits.addr.peek().litValue,
            decodedReadBeats(dut),
            dut.readOut.bits.firstTransactionId.peek().litValue.toInt,
            dut.readOut.bits.meta.offset.peek().litValue.toInt
          ))
        }
      }

      assert(squares.toSeq == Seq(
        (0, 1, BigInt(3)),
        (1, 2, BigInt(83)),
        (3, 1, BigInt(163)),
        (4, 2, BigInt(243))
      ))
      assert(requests.toSeq == Seq(
        (BigInt(0), 1, 0, 0),
        (BigInt(64), 2, 1, 32),
        (BigInt(192), 1, 3, 0),
        (BigInt(256), 2, 4, 32)
      ))
    }
  }

  it should "iterate all dimensions with additive source and destination addresses" in {
    simulate(new NeoDMATaskGen(params)) { dut =>
      initialize(dut)
      pokeTask(
        dut,
        transpose = 6,
        block = 0,
        blockPadding = 1,
        dim0 = 1,
        dim1 = 1,
        dim2 = 1,
        src = 0x1000,
        dst = 0x8000,
        inDim0Stride = 0x80,
        outDim0Stride = 0x100,
        inDim1Stride = 0x400,
        outDim1Stride = 0x800,
        inDim2Stride = 0x2000,
        outDim2Stride = 0x4000
      )

      val sourceAddresses = ArrayBuffer.empty[BigInt]
      val destinationAddresses = ArrayBuffer.empty[BigInt]
      val squareLast = ArrayBuffer.empty[Boolean]
      runUntil(dut, 200)(sourceAddresses.size == 8 && destinationAddresses.size == 8) {
        if (dut.squareOut.valid.peek().litToBoolean) {
          destinationAddresses += dut.squareOut.bits.dstBase.peek().litValue
          squareLast += dut.squareOut.bits.last.peek().litToBoolean
        }
        if (dut.readOut.valid.peek().litToBoolean &&
          dut.readOut.bits.source.peek().litValue != NeoDMAReadSource.padding.litValue) {
          sourceAddresses += dut.readOut.bits.addr.peek().litValue
        }
      }

      val coordinates = for {
        dim2 <- 0 to 1
        dim1 <- 0 to 1
        dim0 <- 0 to 1
      } yield (dim0, dim1, dim2)
      assert(sourceAddresses.toSeq == coordinates.map { case (dim0, dim1, dim2) =>
        BigInt(0x1000 + dim0 * 0x80 + dim1 * 0x400 + dim2 * 0x2000)
      })
      assert(destinationAddresses.toSeq == coordinates.map { case (dim0, dim1, dim2) =>
        BigInt(0x8000 + dim0 * 0x100 + dim1 * 0x800 + dim2 * 0x4000)
      })
      assert(squareLast.dropRight(1).forall(!_))
      assert(squareLast.last)
    }
  }

  it should "restore block row state across nested address loops" in {
    simulate(new NeoDMATaskGen(params)) { dut =>
      initialize(dut)
      pokeTask(
        dut,
        transpose = 6,
        block = 9,
        blockPadding = 11,
        dim0 = 1,
        dim1 = 1,
        src = 0x1000,
        dst = 0x8000,
        inDim0Stride = 0x1000,
        outDim0Stride = 0x2000,
        inDim1Stride = 0x4000,
        outDim1Stride = 0x8000
      )

      val squares = ArrayBuffer.empty[(Int, BigInt)]
      val memoryReads = ArrayBuffer.empty[(BigInt, Int)]
      runUntil(dut, 200)(squares.size == 8 && memoryReads.size == 8) {
        if (dut.squareOut.valid.peek().litToBoolean) {
          squares += ((
            dut.squareOut.bits.rows.peek().litValue.toInt,
            dut.squareOut.bits.dstBase.peek().litValue
          ))
        }
        if (dut.readOut.valid.peek().litToBoolean &&
          dut.readOut.bits.source.peek().litValue != NeoDMAReadSource.padding.litValue) {
          memoryReads += ((dut.readOut.bits.addr.peek().litValue, decodedReadBeats(dut)))
        }
      }

      val coordinates = for {
        dim1 <- 0 to 1
        dim0 <- 0 to 1
      } yield (dim0, dim1)
      assert(squares.toSeq == coordinates.flatMap { case (dim0, dim1) =>
        val base = BigInt(0x8000 + dim0 * 0x2000 + dim1 * 0x8000)
        Seq((8, base), (4, base + 0x200))
      })
      assert(memoryReads.toSeq == coordinates.flatMap { case (dim0, dim1) =>
        val base = BigInt(0x1000 + dim0 * 0x1000 + dim1 * 0x4000)
        Seq((base, 8), (base + 0x200, 2))
      })
    }
  }

  it should "batch eligible dimension-zero rows" in {
    simulate(new NeoDMATaskGen(params)) { dut =>
      initialize(dut)
      pokeTask(dut, transpose = 6, block = 0, blockPadding = 0, dim0 = 3, src = 1, dst = 1)

      var squareRows = 0
      val requests = ArrayBuffer.empty[(BigInt, Int)]
      runUntil(dut, 100)(squareRows != 0 && requests.size == 1) {
        if (dut.squareOut.valid.peek().litToBoolean) squareRows = dut.squareOut.bits.rows.peek().litValue.toInt
        if (dut.readOut.valid.peek().litToBoolean) {
          requests += ((dut.readOut.bits.addr.peek().litValue, decodedReadBeats(dut)))
        }
      }
      assert(squareRows == 4)
      assert(requests.toSeq == Seq((BigInt(0), 5)))
    }
  }

  it should "allocate aligned dimension-zero batches at physical burst granularity" in {
    simulate(new NeoDMATaskGen(params)) { dut =>
      initialize(dut)
      pokeTask(
        dut,
        transpose = 6,
        block = 0,
        blockPadding = 0,
        dim0 = 19,
        src = 0x1000,
        dst = 0x8000
      )

      val squares = ArrayBuffer.empty[(Int, Int, Int, BigInt)]
      val requests = ArrayBuffer.empty[(BigInt, Int, Int)]
      runUntil(dut, 100)(squares.size == 3 && requests.size == 3) {
        if (dut.squareOut.valid.peek().litToBoolean) {
          squares += ((
            dut.squareOut.bits.firstId.peek().litValue.toInt,
            dut.squareOut.bits.rows.peek().litValue.toInt,
            dut.squareOut.bits.transactionCount.peek().litValue.toInt,
            dut.squareOut.bits.dstBase.peek().litValue
          ))
        }
        if (dut.readOut.valid.peek().litToBoolean) {
          requests += ((
            dut.readOut.bits.addr.peek().litValue,
            decodedReadBeats(dut),
            dut.readOut.bits.firstTransactionId.peek().litValue.toInt
          ))
        }
      }

      assert(squares.toSeq == Seq(
        (0, 8, 8, BigInt(0x8000)),
        (8, 8, 8, BigInt(0x8200)),
        (16, 4, 4, BigInt(0x8400))
      ))
      assert(requests.toSeq == Seq(
        (BigInt(0x1000), 8, 0),
        (BigInt(0x1200), 8, 8),
        (BigInt(0x1400), 4, 16)
      ))
    }
  }

  it should "reserve the extra physical beat of every unaligned burst batch" in {
    simulate(new NeoDMATaskGen(params)) { dut =>
      initialize(dut)
      pokeTask(
        dut,
        transpose = 6,
        block = 0,
        blockPadding = 0,
        dim0 = 19,
        src = 0x1001,
        dst = 0x8001
      )

      val squares = ArrayBuffer.empty[(Int, Int, Int, BigInt)]
      val requests = ArrayBuffer.empty[(BigInt, Int, Int, Int)]
      runUntil(dut, 100)(squares.size == 3 && requests.size == 3) {
        if (dut.squareOut.valid.peek().litToBoolean) {
          squares += ((
            dut.squareOut.bits.firstId.peek().litValue.toInt,
            dut.squareOut.bits.rows.peek().litValue.toInt,
            dut.squareOut.bits.transactionCount.peek().litValue.toInt,
            dut.squareOut.bits.dstBase.peek().litValue
          ))
        }
        if (dut.readOut.valid.peek().litToBoolean) {
          requests += ((
            dut.readOut.bits.addr.peek().litValue,
            decodedReadBeats(dut),
            dut.readOut.bits.firstTransactionId.peek().litValue.toInt,
            dut.readOut.bits.meta.offset.peek().litValue.toInt
          ))
        }
      }

      assert(squares.toSeq == Seq(
        (0, 7, 8, BigInt(0x8001)),
        (8, 7, 8, BigInt(0x81c1)),
        (16, 6, 7, BigInt(0x8381))
      ))
      assert(requests.toSeq == Seq(
        (BigInt(0x1000), 8, 0, 1),
        (BigInt(0x11c0), 8, 8, 1),
        (BigInt(0x1380), 7, 16, 1)
      ))
    }
  }

  it should "preserve unaligned rows when the maximum burst length is one" in {
    val singleBeatParams = params.copy(maxBurstLen = 1)
    simulate(new NeoDMATaskGen(singleBeatParams)) { dut =>
      initialize(dut)
      pokeTask(
        dut,
        transpose = 6,
        block = 1,
        blockPadding = 1,
        src = 0x1001,
        dst = 0x8001
      )

      val squares = ArrayBuffer.empty[(Int, Int, Int, BigInt)]
      val requests = ArrayBuffer.empty[(BigInt, Int, Int)]
      runUntil(dut, 100)(squares.size == 2 && requests.size == 4) {
        if (dut.squareOut.valid.peek().litToBoolean) {
          squares += ((
            dut.squareOut.bits.firstId.peek().litValue.toInt,
            dut.squareOut.bits.rows.peek().litValue.toInt,
            dut.squareOut.bits.transactionCount.peek().litValue.toInt,
            dut.squareOut.bits.dstBase.peek().litValue
          ))
        }
        if (dut.readOut.valid.peek().litToBoolean) {
          requests += ((
            dut.readOut.bits.addr.peek().litValue,
            decodedReadBeats(dut),
            dut.readOut.bits.firstTransactionId.peek().litValue.toInt
          ))
        }
      }

      assert(squares.toSeq == Seq(
        (0, 1, 2, BigInt(0x8001)),
        (2, 1, 2, BigInt(0x8041))
      ))
      assert(requests.toSeq == Seq(
        (BigInt(0x1000), 1, 0),
        (BigInt(0x1040), 1, 1),
        (BigInt(0x1040), 1, 2),
        (BigInt(0x1080), 1, 3)
      ))
    }
  }

  it should "not batch dimension-zero rows when block padding is present" in {
    simulate(new NeoDMATaskGen(params)) { dut =>
      initialize(dut)
      pokeTask(dut, transpose = 6, block = 0, blockPadding = 1, dim0 = 3)

      val squares = ArrayBuffer.empty[Int]
      var memoryRequests = 0
      var paddingRequests = 0
      runUntil(dut, 200)(squares.size == 4 && memoryRequests == 4 && paddingRequests == 4) {
        if (dut.squareOut.valid.peek().litToBoolean) {
          squares += dut.squareOut.bits.rows.peek().litValue.toInt
        }
        if (dut.readOut.valid.peek().litToBoolean) {
          if (dut.readOut.bits.source.peek().litValue == NeoDMAReadSource.padding.litValue) paddingRequests += 1
          else memoryRequests += 1
        }
      }
      assert(squares.toSeq == Seq.fill(4)(2))
      assert(memoryRequests == 4)
      assert(paddingRequests == 4)
    }
  }

  it should "mark only a notifying task's final square as last" in {
    Seq(false, true).foreach { notify =>
      simulate(new NeoDMATaskGen(params)) { dut =>
        initialize(dut)
        pokeTask(
          dut,
          transpose = 6,
          block = 0,
          blockPadding = 1,
          dim0 = 1,
          notify = notify
        )

        val squareLast = ArrayBuffer.empty[Boolean]
        runUntil(dut, 100)(squareLast.size == 2) {
          if (dut.squareOut.valid.peek().litToBoolean) {
            squareLast += dut.squareOut.bits.last.peek().litToBoolean
          }
        }
        assert(squareLast.dropRight(1).forall(!_))
        assert(squareLast.last == notify)
      }
    }
  }

  it should "separate unaligned data and padding without extra metadata fields" in {
    simulate(new NeoDMATaskGen(params)) { dut =>
      initialize(dut)
      pokeTask(dut, transpose = 6, block = 0, blockPadding = 1, src = 1)

      val squares = ArrayBuffer.empty[(Int, Int, Int)]
      val requests = ArrayBuffer.empty[(BigInt, Int, Int)]
      runUntil(dut, 100)(squares.size == 2 && requests.size == 2) {
        if (dut.squareOut.valid.peek().litToBoolean) {
          squares += ((
            dut.squareOut.bits.firstId.peek().litValue.toInt,
            dut.squareOut.bits.rows.peek().litValue.toInt,
            dut.squareOut.bits.transactionCount.peek().litValue.toInt
          ))
        }
        if (dut.readOut.valid.peek().litToBoolean) {
          requests += ((
            dut.readOut.bits.source.peek().litValue,
            dut.readOut.bits.firstTransactionId.peek().litValue.toInt,
            decodedReadBeats(dut)
          ))
        }
      }
      assert(squares.toSeq == Seq((0, 1, 2), (2, 1, 1)))
      assert(requests.toSeq == Seq(
        (NeoDMAReadSource.dram.litValue, 0, 2),
        (NeoDMAReadSource.padding.litValue, 2, 1)
      ))
    }
  }

  it should "split a burst at the four-kilobyte boundary" in {
    simulate(new NeoDMATaskGen(params)) { dut =>
      initialize(dut)
      pokeTask(dut, transpose = 6, block = 9, blockPadding = 9, src = 0xf00)

      val requests = ArrayBuffer.empty[(BigInt, Int, Int)]
      runUntil(dut, 100)(requests.size == 3) {
        if (dut.readOut.valid.peek().litToBoolean) {
          requests += ((
            dut.readOut.bits.addr.peek().litValue,
            decodedReadBeats(dut),
            dut.readOut.bits.firstTransactionId.peek().litValue.toInt
          ))
        }
      }
      assert(requests.toSeq == Seq(
        (BigInt(0xf00), 4, 0),
        (BigInt(0x1000), 4, 4),
        (BigInt(0x1100), 2, 8)
      ))
    }
  }

  it should "load changing loop shapes on consecutive task transitions" in {
    simulate(new NeoDMATaskGen(params)) { dut =>
      initialize(dut)

      val expectedRows = Seq(1, 4, 2, 8, 3, 6, 5, 7)
      val observedRows = ArrayBuffer.empty[Int]
      var offered = 0
      var cycle = 0

      while (observedRows.size < expectedRows.size && cycle < expectedRows.size + 16) {
        if (offered < expectedRows.size) {
          val rows = expectedRows(offered)
          pokeTaskBits(
            dut,
            transpose = 6,
            block = rows - 1,
            blockPadding = rows - 1,
            src = BigInt(offered) * 0x1000,
            dst = BigInt(0x10000) + BigInt(offered) * 0x1000
          )
          dut.taskIn.valid.poke(true.B)
        } else {
          dut.taskIn.valid.poke(false.B)
        }

        val taskFire = dut.taskIn.valid.peek().litToBoolean && dut.taskIn.ready.peek().litToBoolean
        if (dut.squareOut.valid.peek().litToBoolean && dut.squareOut.ready.peek().litToBoolean) {
          observedRows += dut.squareOut.bits.rows.peek().litValue.toInt
        }

        dut.clock.step()
        if (taskFire) offered += 1
        cycle += 1
      }

      assert(offered == expectedRows.size)
      assert(observedRows.toSeq == expectedRows)
    }
  }

  it should "sustain one-square one-read tasks every cycle behind the registered task FIFO" in {
    simulate(new NeoDMATaskGen(params)) { dut =>
      initialize(dut)

      val taskCount = params.maxOutStanding
      val taskCycles = ArrayBuffer.empty[Int]
      val squareCycles = ArrayBuffer.empty[Int]
      val readCycles = ArrayBuffer.empty[Int]
      val squareIds = ArrayBuffer.empty[Int]
      val readIds = ArrayBuffer.empty[Int]
      var offered = 0
      var cycle = 0

      while (readCycles.size < taskCount && cycle < taskCount + 16) {
        if (offered < taskCount) {
          pokeTaskBits(
            dut,
            transpose = 6,
            block = 0,
            blockPadding = 0,
            src = BigInt(offered) * params.beatBytes,
            dst = BigInt(0x10000) + BigInt(offered) * params.beatBytes
          )
          dut.taskIn.valid.poke(true.B)
        } else {
          dut.taskIn.valid.poke(false.B)
        }

        val taskFire = dut.taskIn.valid.peek().litToBoolean && dut.taskIn.ready.peek().litToBoolean
        val squareFire = dut.squareOut.valid.peek().litToBoolean && dut.squareOut.ready.peek().litToBoolean
        val readFire = dut.readOut.valid.peek().litToBoolean && dut.readOut.ready.peek().litToBoolean
        if (taskFire) taskCycles += cycle
        if (squareFire) {
          squareCycles += cycle
          squareIds += dut.squareOut.bits.firstId.peek().litValue.toInt
        }
        if (readFire) {
          readCycles += cycle
          readIds += dut.readOut.bits.firstTransactionId.peek().litValue.toInt
          assert(decodedReadBeats(dut) == 1)
        }

        dut.clock.step()
        if (taskFire) offered += 1
        cycle += 1
      }

      def isContinuous(cycles: Seq[Int]): Boolean =
        cycles.size == taskCount && cycles.sliding(2).forall { case Seq(a, b) => b == a + 1 }

      assert(isContinuous(taskCycles.toSeq), s"taskIn fire cycles: $taskCycles")
      assert(isContinuous(squareCycles.toSeq), s"squareOut fire cycles: $squareCycles")
      assert(isContinuous(readCycles.toSeq), s"readOut fire cycles: $readCycles")
      assert(squareCycles.head == taskCycles.head + 2)
      assert(readCycles.head == squareCycles.head + 1)
      assert(squareIds.toSeq == 0.until(taskCount))
      assert(readIds.toSeq == 0.until(taskCount))
    }
  }

  it should "keep square and read contexts ordered under independent backpressure" in {
    simulate(new NeoDMATaskGen(params)) { dut =>
      initialize(dut)

      val taskCount = 12
      val squareIds = ArrayBuffer.empty[Int]
      val readIds = ArrayBuffer.empty[Int]
      var heldSquare = Option.empty[(BigInt, BigInt, Boolean)]
      var heldRead = Option.empty[(BigInt, BigInt, BigInt)]
      var offered = 0
      var cycle = 0

      while (readIds.size < taskCount && cycle < 300) {
        if (offered < taskCount) {
          pokeTaskBits(
            dut,
            transpose = 6,
            block = 0,
            blockPadding = 0,
            src = BigInt(0x2000) + BigInt(offered) * params.beatBytes,
            dst = BigInt(0x8000) + BigInt(offered) * params.beatBytes
          )
          dut.taskIn.valid.poke(true.B)
        } else {
          dut.taskIn.valid.poke(false.B)
        }

        dut.squareOut.ready.poke((cycle % 3 != 1).B)
        dut.readOut.ready.poke((cycle % 4 != 2).B)

        val taskFire = dut.taskIn.valid.peek().litToBoolean && dut.taskIn.ready.peek().litToBoolean
        val squareValid = dut.squareOut.valid.peek().litToBoolean
        val squareReady = dut.squareOut.ready.peek().litToBoolean
        val readValid = dut.readOut.valid.peek().litToBoolean
        val readReady = dut.readOut.ready.peek().litToBoolean

        val square = (
          dut.squareOut.bits.firstId.peek().litValue,
          dut.squareOut.bits.dstBase.peek().litValue,
          dut.squareOut.bits.last.peek().litToBoolean
        )
        val read = (
          dut.readOut.bits.firstTransactionId.peek().litValue,
          dut.readOut.bits.addr.peek().litValue,
          dut.readOut.bits.beatsMinusOne.peek().litValue
        )

        heldSquare.foreach { expected =>
          assert(squareValid && square == expected, s"squareOut changed while stalled at cycle $cycle")
        }
        heldRead.foreach { expected =>
          assert(readValid && read == expected, s"readOut changed while stalled at cycle $cycle")
        }

        if (squareValid && squareReady) {
          squareIds += square._1.toInt
          heldSquare = None
        } else if (squareValid) {
          heldSquare = Some(square)
        }
        if (readValid && readReady) {
          readIds += read._1.toInt
          heldRead = None
        } else if (readValid) {
          heldRead = Some(read)
        }

        dut.clock.step()
        if (taskFire) offered += 1
        cycle += 1
      }

      assert(offered == taskCount)
      assert(squareIds.toSeq == 0.until(taskCount))
      assert(readIds.toSeq == 0.until(taskCount))
    }
  }
}
