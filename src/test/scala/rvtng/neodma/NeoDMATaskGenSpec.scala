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
    notify: Boolean = true
  ): Unit = {
    dut.taskIn.bits.src.poke(src.U)
    dut.taskIn.bits.dst.poke(dst.U)
    dut.taskIn.bits.srcIsDram.poke(true.B)
    dut.taskIn.bits.dstIsDram.poke(true.B)
    dut.taskIn.bits.notifyCompletion.poke(notify.B)
    val control = dut.taskIn.bits.control
    control.block.poke(block.U)
    control.dim0.poke(dim0.U)
    control.dim1.poke(0.U)
    control.dim2.poke(0.U)
    control.inBlockStride.poke(inBlockStride.U)
    control.inDim0Stride.poke(inDim0Stride.U)
    control.inDim1Stride.poke(0.U)
    control.inDim2Stride.poke(0.U)
    control.outBlockStride.poke(outBlockStride.U)
    control.outDim0Stride.poke(outDim0Stride.U)
    control.outDim1Stride.poke(0.U)
    control.outDim2Stride.poke(0.U)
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
    notify: Boolean = true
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
      notify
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
      runUntil(dut, 100)(requests.size == 2) {
        if (dut.readOut.valid.peek().litToBoolean) {
          requests += ((
            dut.readOut.bits.addr.peek().litValue,
            decodedReadBeats(dut),
            dut.readOut.bits.firstTransactionId.peek().litValue.toInt
          ))
        }
      }
      assert(requests.toSeq == Seq((BigInt(0xf00), 4, 0), (BigInt(0x1000), 6, 4)))
    }
  }

  it should "accept and expand one-square one-read tasks every cycle" in {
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
      assert(squareCycles.head == taskCycles.head + 1)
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
