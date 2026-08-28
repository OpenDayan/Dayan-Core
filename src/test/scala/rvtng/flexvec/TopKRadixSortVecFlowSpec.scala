package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import TopKRadixSortTestSupport._
import VecGroupThroughputTestSupport.{SparseMemModel, Task, UramModel, runWorkload}

class TopKRadixSortVecFlowSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "FP32 Top-K radix-sort FlexVec instruction flow"

  private val params = VecParams(
    maxInstCount = 128,
    maxInflightBlock = 4,
    maxThreadCount = 8,
    maxVecGroup = 1,
    maxVecSubCore = 4,
    laneWidth = 64,
    subRegLaneWidth = 16,
    lsuPortBytes = 128
  )
  private val layout = Layout(params.laneWidth)

  private def tasks: Vector[Task] =
    Vector.tabulate(layout.taskCount) { task =>
      Task(
        base = task * layout.taskStride,
        slotId = 0,
        d2 = task,
        d3 = 0,
        vBases = Vector(task * layout.taskStride, 0L, 0L, 0L)
      )
    }

  private def initializeInput(memory: UramModel, input: Vector[BigInt]): Unit = {
    for (vector <- 0 until layout.vectorCount) {
      val base = vector * layout.vectorStride
      memory.writeVector(base + layout.input,
        input.slice(vector * params.laneWidth, (vector + 1) * params.laneWidth))
    }
  }

  it should "prefix-scan 64 SparseMem buckets with shuffle and integer add" in {
    simulate(new VecGroup(params, groupId = 0)) { dut =>
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      val memory = new UramModel(params)
      val sparseMemory = new SparseMemModel(params)
      val counts = Vector.tabulate(params.laneWidth)(lane => BigInt(lane + 1))
      sparseMemory.writeVector(0L, counts)

      val task = Vector(Task(
        base = 0L,
        slotId = 0,
        d2 = 0,
        d3 = 0,
        vBases = Vector(0L, layout.prefixTaskBase, 0L, 0L)
      ))

      val copy = runWorkload(
        dut,
        params,
        sparseCopyProgram(layout).program,
        task,
        memory,
        sparseMemory = Some(sparseMemory),
        maxCycles = 10000
      )
      assert(copy.sparseRequests == params.sparseBeatCount)
      assert(copy.uramWriteRequests == params.lsuBeatCount)
      val copied = memory.readVector(layout.prefixTaskBase + layout.prefixOutput)
      assert(copied == counts,
        s"SparseMem linear-load data did not reach the URAM store; writes=${memory.writeRequests.takeRight(2)}")

      val prefix = prefixSumProgram(layout)
      val result = runWorkload(
        dut,
        params,
        prefix.program,
        task,
        memory,
        sparseMemory = Some(sparseMemory),
        maxCycles = 10000
      )
      assert(result.sparseRequests == params.sparseBeatCount)
      assert(result.uramWriteRequests == params.lsuBeatCount)
      assert(
        memory.readVector(layout.prefixTaskBase + layout.prefixOutput) ==
          counts.scanLeft(BigInt(0))(_ + _).tail)
    }
  }

  it should "mask-select FP32 values at or above a threshold" in {
    simulate(new VecGroup(params, groupId = 0)) { dut =>
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      val memory = new UramModel(params)
      val selectionTasks = tasks.take(params.maxThreadCount)
      val input = Vector.tabulate(params.laneWidth) { lane =>
        BigInt(java.lang.Float.floatToRawIntBits(lane.toFloat + 1.0f) & 0xffffffffL)
      }
      val threshold = BigInt(java.lang.Float.floatToRawIntBits(33.0f) & 0xffffffffL)
      selectionTasks.foreach { task =>
        for (vector <- 0 until layout.vectorsPerTask) {
          val base = task.base + vector * layout.vectorStride
          memory.writeVector(base + layout.input, input)
          memory.writeVector(
            base + layout.output,
            Vector.fill(params.laneWidth)(BigInt(0)))
        }
      }
      val result = runWorkload(
        dut,
        params,
        selectProgram(layout, threshold).program,
        selectionTasks,
        memory,
        maxCycles = 10000
      )
      assert(result.uramWriteRequests ==
        selectionTasks.length * layout.vectorsPerTask * params.lsuBeatCount)
      val expected = input.zipWithIndex.map { case (value, lane) =>
        if (lane >= 32) value else BigInt(0)
      }
      selectionTasks.foreach { task =>
        for (vector <- 0 until layout.vectorsPerTask) {
          assert(memory.readVector(
            task.base + vector * layout.vectorStride + layout.output) == expected)
        }
      }
    }
  }

  it should "select the top 1024 of 64K FP32 values with atomic buckets and shuffle prefix sums" in {
    simulate(new VecGroup(params, groupId = 0)) { dut =>
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      val input = fp32InputBits
      val memory = new UramModel(params)
      val sparseMemory = new SparseMemModel(params)
      initializeInput(memory, input)

      var selectedPrefix = 0
      var remaining = TopK
      var candidates = input.indices.toVector
      var selectedAbove = Vector.empty[Int]
      var totalCycles = 0L
      var totalInstructions = 0L
      var scannedInputs = 0L

      def reportPerformance(
        name: String,
        result: VecGroupThroughputTestSupport.RunResult,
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

      DigitShifts.zipWithIndex.foreach { case (shift, passIndex) =>
        if (candidates.size > remaining) {
          val width = if (passIndex == DigitShifts.length - 1) 2 else RadixBits
          val pass = RadixPass(shift, width, selectedPrefix)
          val histogramBase = selectedPrefix.toLong << (width + 2)
          sparseMemory.clear()
          val active = input.indices.filter { index =>
            pass.higherShift == 32 ||
              (input(index) >> pass.higherShift).toInt == pass.selectedPrefix
          }.toVector

          val count = countProgram(pass, layout)
          assert(count.maxClockHandAge < 16)
          val countResult = runWorkload(
            dut,
            params,
            count.program,
            tasks,
            memory,
            sparseMemory = Some(sparseMemory),
            maxCycles = 200000
          )
          val activeBeatCount = active.iterator
            .map(_ / params.sparseLaneWidth)
            .toSet.size
          assert(countResult.sparseRequests == activeBeatCount,
            s"radix pass $passIndex issued ${countResult.sparseRequests} SparseMem requests")
          reportPerformance(
            s"histogram.$passIndex",
            countResult,
            InputCount,
            "inputs",
            inputScan = true)

          assert(active == candidates,
            s"radix pass $passIndex candidate prefix diverged")
          val expectedCounts = Vector.tabulate(params.laneWidth) { bucket =>
            BigInt(active.count(index => digit(input(index), pass) == bucket))
          }
          val counts = sparseMemory.readVector(histogramBase)
          assert(counts == expectedCounts,
            s"radix pass $passIndex atomic histogram mismatch")

          val prefixProgram = prefixSumProgram(layout, histogramBase)
          assert(prefixProgram.maxClockHandAge < 16)
          val prefixResult = runWorkload(
            dut,
            params,
            prefixProgram.program,
            Vector(Task(
              base = 0L,
              slotId = 0,
              d2 = passIndex,
              d3 = 0,
              vBases = Vector(0L, layout.prefixTaskBase, 0L, 0L)
            )),
            memory,
            sparseMemory = Some(sparseMemory),
            maxCycles = 10000
          )
          assert(prefixResult.sparseRequests == params.sparseBeatCount)
          reportPerformance(
            s"prefix.$passIndex",
            prefixResult,
            params.laneWidth,
            "buckets")

          val expectedPrefix = expectedCounts.scanLeft(BigInt(0))(_ + _).tail
          val prefix = memory.readVector(layout.prefixTaskBase + layout.prefixOutput)
          assert(prefix == expectedPrefix,
            s"radix pass $passIndex shuffle/add prefix sum mismatch")

          var above = 0
          var chosenBucket = -1
          for (bucket <- pass.digitMask to 0 by -1 if chosenBucket < 0) {
            val countInBucket = counts(bucket).toInt
            if (above + countInBucket >= remaining) {
              chosenBucket = bucket
            } else {
              above += countInBucket
            }
          }
          assert(chosenBucket >= 0,
            s"radix pass $passIndex could not locate rank $remaining")

          selectedAbove ++= candidates.filter(index => digit(input(index), pass) > chosenBucket)
          candidates = candidates.filter(index => digit(input(index), pass) == chosenBucket)
          remaining -= above
          selectedPrefix = (selectedPrefix << width) | chosenBucket
          println(s"[TopK radix] pass=$passIndex shift=$shift width=$width " +
            s"bucket=$chosenBucket candidates=${candidates.size} remaining=$remaining")
        }
      }

      val selected = selectedAbove ++ candidates.sortBy(input).takeRight(remaining)
      val expectedTop = input.indices.sortBy(input).takeRight(TopK).toSet
      assert(selected.size == TopK)
      assert(selected.toSet == expectedTop,
        "radix passes did not identify the exact FP32 Top-1024 set")

      val threshold = selected.map(input).min
      for (vector <- 0 until layout.vectorCount) {
        val base = vector * layout.vectorStride
        memory.writeVector(base + layout.output,
          Vector.fill(params.laneWidth)(BigInt(0)))
      }

      val select = selectProgram(layout, threshold)
      assert(select.maxClockHandAge < 16)
      val selectResult = runWorkload(
        dut,
        params,
        select.program,
        tasks,
        memory,
        maxCycles = 100000
      )
      assert(selectResult.uramWriteRequests == layout.vectorCount * params.lsuBeatCount)
      reportPerformance(
        "select",
        selectResult,
        InputCount,
        "inputs",
        inputScan = true)

      val actualSelected = input.indices.filter { index =>
        val vector = index / params.laneWidth
        val lane = index % params.laneWidth
        val output = memory.readVector(
          vector * layout.vectorStride + layout.output)(lane)
        if (expectedTop.contains(index)) {
          assert(output == input(index), s"selected index $index was not preserved")
        } else {
          assert(output == 0, s"non-Top-K index $index was written")
        }
        output != 0
      }.toSet
      assert(actualSelected.size == TopK)
      assert(actualSelected == expectedTop)
      println(f"[TopK perf] total cycles=$totalCycles%d " +
        f"IPC=${totalInstructions.toDouble / totalCycles}%.6f " +
        f"useful-inputs/cycle=${InputCount.toDouble / totalCycles}%.6f " +
        f"scanned-inputs/cycle=${scannedInputs.toDouble / totalCycles}%.6f")
    }
  }
}
