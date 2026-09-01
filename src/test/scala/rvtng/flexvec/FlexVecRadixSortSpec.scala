package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import FlexVecTestBuilder._

class FlexVecRadixSortSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "FlexVec FP32 Top-K radix sort"

  private def configuredDepth(name: String, default: Int): Int =
    sys.env.get(name).fold(default)(_.toInt)

  private val params = sharedVecGroupParams.copy(
    lsuOutstandingDepth = configuredDepth(
      "RVTNG_RADIX_LSU_DEPTH", sharedVecGroupParams.lsuOutstandingDepth)
  )
  private val radixCacheKey =
    s"$sharedVecGroupCacheKey-radix-lsu${params.lsuOutstandingDepth}"
  private lazy val compiledVecGroup = compileCached(
    radixCacheKey,
    new VecGroup(params, groupId = 0)
  )

  private val inputCount = 64 * 1024
  private val topK = 1024
  private val radixBits = 6
  private val digitShifts = Vector(26, 20, 14, 8, 2, 0)

  private final case class Layout(laneWidth: Int) {
    require(laneWidth == 64)

    val vectorsPerTask: Int = 16
    val vectorCount: Int = inputCount / laneWidth
    val taskCount: Int = vectorCount / vectorsPerTask
    val input: Long = 0x000L
    val output: Long = 0x100L
    val vectorStride: Long = 0x200L
    val taskStride: Long = vectorsPerTask * vectorStride
    val prefixTaskBase: Long = vectorCount * vectorStride + 0x1000L
    val prefixOutput: Long = 0x100L
  }

  private final case class RadixPass(shift: Int, width: Int, selectedPrefix: Int) {
    require(width > 0 && width <= radixBits)
    require(shift >= 0 && shift + width <= 32)

    val digitMask: Int = (1 << width) - 1
    val higherShift: Int = shift + width
  }

  private val layout = Layout(params.laneWidth)

  private def countKernel(pass: RadixPass): KernelProgram = {
    val builder = new ClockHandsBuilder
    val selectedPrefix = if (pass.higherShift < 32) {
      Some(builder.g2vBroadcast32(
        "config.selected-prefix", queue = 1, pass.selectedPrefix))
    } else None
    val ones = builder.g2vBroadcast32("config.ones", queue = 1, value = 1)

    builder.loop(layout.vectorsPerTask) {
      val key = builder.load("key", queue = 0, selector = 0, layout.input)
      val byteOffset = if (pass.shift > 2) {
        builder.shift("byte-offset", queue = 0, key, op = 3, amount = pass.shift - 2)
      } else if (pass.shift == 2) key else {
        val isolated = builder.shift(
          "isolate", queue = 0, key, op = 1, amount = 32 - pass.width)
        builder.shift(
          "byte-offset", queue = 0, isolated,
          op = 3, amount = 32 - pass.width - 2)
      }

      selectedPrefix.foreach { configuredPrefix =>
        val candidatePrefix = if (pass.shift >= 2) {
          builder.shift(
            "candidate-prefix", queue = 0, byteOffset,
            op = 3, amount = pass.width + 2)
        } else {
          builder.shift(
            "candidate-prefix", queue = 0, key,
            op = 3, amount = pass.width)
        }
        builder.compare(
          "candidate-match", kind = 1, predicate = 2, dstScalar = 0,
          candidatePrefix, configuredPrefix)
      }
      builder.sparseAtomicAdd(
        "atomic-add-one", ones, byteOffset,
        maskScalar = 0, baseAddress = 0L, unmasked = selectedPrefix.isEmpty)
    }
    builder.result()
  }

  private def prefixSumKernel(histogramBase: Long = 0L): KernelProgram = {
    val builder = new ClockHandsBuilder
    val offsets = Vector(1, 2, 4, 8, 16, 32)
    offsets.zipWithIndex.foreach { case (offset, scalar) =>
      val mask = ((BigInt(1) << layout.laneWidth) - 1) &
        ~((BigInt(1) << offset) - 1)
      builder.g2sBroadcast64(s"prefix.mask.$scalar", dst = scalar, value = mask)
    }

    var prefix = builder.sparseLinearLoad(
      "prefix.counts", queue = 0, selector = 0, address = histogramBase)
    offsets.zipWithIndex.foreach { case (offset, scalar) =>
      val previous = builder.shuffleRotateRight(
        s"prefix.shuffle.$offset", queue = 1, prefix, amount = 64 - offset)
      val sum = builder.intBinary(
        s"prefix.add.$offset", queue = 0, func8 = 0x04, prefix, previous)
      prefix = builder.mux(
        s"prefix.boundary.$offset", queue = 0, prefix, sum, maskScalar = scalar)
    }
    builder.store("prefix.store", selector = 1, prefix, layout.prefixOutput)
    builder.result()
  }

  private def selectKernel(threshold: BigInt): KernelProgram = {
    val builder = new ClockHandsBuilder
    val thresholdVector = builder.g2vBroadcast32(
      "config.threshold", queue = 1, threshold)
    builder.loop(layout.vectorsPerTask) {
      val input = builder.load(
        "input", queue = 0, selector = 0, address = layout.input)
      builder.compare(
        "greater-or-equal", kind = 2, predicate = 3,
        dstScalar = 6, input, thresholdVector)
      builder.maskedStore(
        "store", input, maskScalar = 6, address = layout.output)
    }
    builder.result()
  }

  private def tasks: Vector[Task] =
    Vector.tabulate(layout.taskCount) { task =>
      Task(
        base = task * layout.taskStride,
        slotId = task % params.maxInflightBlock,
        d2 = task,
        d3 = 0,
        vBases = Vector(task * layout.taskStride, 0L, 0L, 0L),
        vDim1Strides = Vector(layout.vectorStride, 0L, 0L, 0L))
    }

  private def fp32InputBits: Vector[BigInt] = Vector.tabulate(inputCount) { index =>
    val permutation = (index * 40503 + 17) & 0xffff
    BigInt(0x00800000L + permutation.toLong * 0x7f00L)
  }

  private def digit(key: BigInt, pass: RadixPass): Int =
    ((key >> pass.shift) & pass.digitMask).toInt

  private def initializeInput(memory: UramModel, input: Vector[BigInt]): Unit = {
    for (vector <- 0 until layout.vectorCount) {
      val base = vector * layout.vectorStride
      memory.writeVector(base + layout.input,
        input.slice(vector * params.laneWidth, (vector + 1) * params.laneWidth))
    }
  }

  private def runPrefixScan(dut: VecGroup): Unit = {
      val memory = new UramModel(params)
      val sparseMemory = new SparseMemModel(params)
      val counts = Vector.tabulate(params.laneWidth)(lane => BigInt(lane + 1))
      sparseMemory.writeVector(0L, counts)
      val task = Vector(Task(
        base = 0L,
        slotId = 0,
        d2 = 0,
        d3 = 0,
        vBases = Vector(0L, layout.prefixTaskBase, 0L, 0L)))

      val result = runWorkload(
        dut,
        params,
        prefixSumKernel(),
        task,
        memory,
        sparseMemory = Some(sparseMemory),
        maxCycles = 10000)
      assert(result.sparseRequests == params.sparseBeatCount)
      assert(memory.readVector(layout.prefixTaskBase + layout.prefixOutput) ==
        counts.scanLeft(BigInt(0))(_ + _).tail)
  }

  private def runTopK(dut: VecGroup): Unit = {
      val input = fp32InputBits
      val memory = new UramModel(params)
      val sparseMemory = new SparseMemModel(params)
      initializeInput(memory, input)

      var selectedPrefix = 0
      var remaining = topK
      var candidates = input.indices.toVector
      var selectedAbove = Vector.empty[Int]
      var totalCycles = 0L
      var totalInstructions = 0L
      var scannedInputs = 0L

      def reportPerformance(
        name: String,
        result: RunResult,
        items: Long,
        itemName: String,
        inputScan: Boolean = false
      ): Unit = {
        totalCycles += result.totalCycles
        totalInstructions += result.executedInstructions
        if (inputScan) scannedInputs += items
        println(f"[TopK perf] $name cycles=${result.totalCycles}%d " +
          f"IPC=${result.ipc}%.6f $itemName/cycle=${items.toDouble / result.totalCycles}%.6f " +
          s"schedule=[${result.scheduleSummary}]")
      }

      digitShifts.zipWithIndex.foreach { case (shift, passIndex) =>
        if (candidates.size > remaining) {
          val width = if (passIndex == digitShifts.length - 1) 2 else radixBits
          val pass = RadixPass(shift, width, selectedPrefix)
          val histogramBase = selectedPrefix.toLong << (width + 2)
          sparseMemory.clear()
          val active = input.indices.filter { index =>
            pass.higherShift == 32 ||
              (input(index) >> pass.higherShift).toInt == pass.selectedPrefix
          }.toVector

          val count = countKernel(pass)
          assert(count.length <= 9, s"radix histogram kernel was unexpectedly unrolled")
          val countResult = runWorkload(
            dut,
            params,
            count,
            tasks,
            memory,
            sparseMemory = Some(sparseMemory),
            maxCycles = 200000)
          val expectedSparseRequests = layout.vectorCount * params.sparseBeatCount
          assert(countResult.sparseRequests == expectedSparseRequests,
            s"radix pass $passIndex issued ${countResult.sparseRequests} SparseMem requests")
          reportPerformance(
            s"histogram.$passIndex", countResult, inputCount, "inputs", inputScan = true)

          assert(active == candidates, s"radix pass $passIndex candidate prefix diverged")
          val expectedCounts = Vector.tabulate(params.laneWidth) { bucket =>
            BigInt(active.count(index => digit(input(index), pass) == bucket))
          }
          val counts = sparseMemory.readVector(histogramBase)
          assert(counts == expectedCounts, s"radix pass $passIndex atomic histogram mismatch")

          val prefixResult = runWorkload(
            dut,
            params,
            prefixSumKernel(histogramBase),
            Vector(Task(
              base = 0L,
              slotId = 0,
              d2 = passIndex,
              d3 = 0,
              vBases = Vector(0L, layout.prefixTaskBase, 0L, 0L))),
            memory,
            sparseMemory = Some(sparseMemory),
            maxCycles = 10000)
          reportPerformance(s"prefix.$passIndex", prefixResult, params.laneWidth, "buckets")

          val expectedPrefix = expectedCounts.scanLeft(BigInt(0))(_ + _).tail
          assert(memory.readVector(layout.prefixTaskBase + layout.prefixOutput) == expectedPrefix,
            s"radix pass $passIndex prefix sum mismatch")

          var above = 0
          var chosenBucket = -1
          for (bucket <- pass.digitMask to 0 by -1 if chosenBucket < 0) {
            val countInBucket = counts(bucket).toInt
            if (above + countInBucket >= remaining) chosenBucket = bucket
            else above += countInBucket
          }
          assert(chosenBucket >= 0)
          selectedAbove ++= candidates.filter(index => digit(input(index), pass) > chosenBucket)
          candidates = candidates.filter(index => digit(input(index), pass) == chosenBucket)
          remaining -= above
          selectedPrefix = (selectedPrefix << width) | chosenBucket
        }
      }

      val selected = selectedAbove ++ candidates.sortBy(input).takeRight(remaining)
      val expectedTop = input.indices.sortBy(input).takeRight(topK).toSet
      assert(selected.size == topK)
      assert(selected.toSet == expectedTop)

      val threshold = selected.map(input).min
      for (vector <- 0 until layout.vectorCount) {
        memory.writeVector(
          vector * layout.vectorStride + layout.output,
          Vector.fill(params.laneWidth)(BigInt(0)))
      }

      val select = selectKernel(threshold)
      assert(select.length == 4, "selection kernel should contain setup + one loop body")
      val selectResult = runWorkload(
        dut, params, select, tasks, memory, maxCycles = 100000)
      assert(selectResult.uramWriteRequests == layout.vectorCount * params.lsuBeatCount)
      reportPerformance("select", selectResult, inputCount, "inputs", inputScan = true)

      val actualSelected = input.indices.filter { index =>
        val vector = index / params.laneWidth
        val lane = index % params.laneWidth
        val output = memory.readVector(
          vector * layout.vectorStride + layout.output)(lane)
        if (expectedTop.contains(index)) assert(output == input(index))
        else assert(output == 0)
        output != 0
      }.toSet
      assert(actualSelected == expectedTop)
      println(f"[TopK perf] total cycles=$totalCycles%d " +
        f"IPC=${totalInstructions.toDouble / totalCycles}%.6f " +
        f"useful-inputs/cycle=${inputCount.toDouble / totalCycles}%.6f " +
        f"scanned-inputs/cycle=${scannedInputs.toDouble / totalCycles}%.6f")
  }

  it should "run prefix scan and exact FP32 Top-1024 in parallel" in {
    compiledVecGroup.runParallel(
      "prefix-scan" -> { dut => runPrefixScan(dut) },
      "topk" -> { dut => runTopK(dut) }
    )
  }
}
