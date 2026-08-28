package rvtng.flexvec

import chisel3._
import chisel3.simulator.PeekPokeAPI._

import scala.collection.mutable

private[flexvec] object VecGroupThroughputTestSupport {
  final case class KernelInst(name: String, raw: BigInt, data: BigInt = 0)
  final case class UramWrite(
    address: Long,
    channelStride: Long,
    mask: BigInt,
    data: Vector[BigInt]
  )

  final case class Task(
    base: Long,
    slotId: Int,
    d2: Int,
    d3: Int,
    uramChannelStrides: Vector[Long] = Vector.empty,
    sBases: Vector[Long] = Vector.empty,
    vBases: Vector[Long] = Vector.empty
  )

  final case class RunResult(
    taskCount: Int,
    firstAcceptCycle: Int,
    lastDoneCycle: Int,
    totalCycles: Int,
    executedInstructions: Long,
    acceptCycles: Vector[Int],
    doneCycles: Vector[Int],
    uramReadRequests: Int,
    uramWriteRequests: Int,
    sparseRequests: Int,
    scheduleCounts: Vector[(String, Int)],
    aluConflictCounts: Vector[(String, Int)]
  ) {
    val tasksPerCycle: Double = taskCount.toDouble / totalCycles
    val cyclesPerTask: Double = totalCycles.toDouble / taskCount
    val ipc: Double = executedInstructions.toDouble / totalCycles

    def summary(name: String): String =
      f"$name tasks=$taskCount totalCycles=$totalCycles " +
        f"IPC=$ipc%.6f tasks/cycle=$tasksPerCycle%.6f cycles/task=$cyclesPerTask%.3f"

    def scheduleCount(name: String): Int =
      scheduleCounts.collectFirst { case (`name`, count) => count }.getOrElse(0)

    def scheduleSummary: String =
      scheduleCounts.collect { case (name, count) if count > 0 =>
        f"$name=$count(${count.toDouble / totalCycles * 100.0}%.1f%%)"
      }.mkString(" ")

    def aluConflictSummary: String =
      aluConflictCounts.collect { case (name, count) if count > 0 =>
        f"$name=$count(${count.toDouble / totalCycles * 100.0}%.1f%%)"
      }.mkString(" ")
  }

  final class UramModel(params: VecParams) {
    private val wordMask = (BigInt(1) << 32) - 1
    private val words = mutable.Map.empty[Long, BigInt].withDefaultValue(BigInt(0))
    private val observedWrites = mutable.ArrayBuffer.empty[UramWrite]

    def writeRequests: Vector[UramWrite] = observedWrites.toVector

    def writeVector(base: Long, values: Seq[BigInt]): Unit = {
      require(values.length == params.laneWidth)
      values.zipWithIndex.foreach { case (value, lane) =>
        words(base + lane * 4L) = value & wordMask
      }
    }

    def readVector(base: Long): Vector[BigInt] =
      Vector.tabulate(params.laneWidth)(lane => words(base + lane * 4L))

    def accept(
      address: Long,
      channelStride: Long,
      isWrite: Boolean,
      mask: BigInt,
      data: Vector[BigInt]
    ): Vector[BigInt] = {
      require(data.length == params.lsuBeatLaneWidth)
      require(channelStride >= params.uramChannelBytes)
      def laneAddress(lane: Int): Long = {
        val channel = lane / params.uramChannelLaneWidth
        val channelLane = lane % params.uramChannelLaneWidth
        address + channel * channelStride + channelLane * 4L
      }
      if (isWrite) {
        observedWrites += UramWrite(address, channelStride, mask, data)
        data.zipWithIndex.foreach { case (value, lane) =>
          if (mask.testBit(lane)) {
            words(laneAddress(lane)) = value & wordMask
          }
        }
        Vector.fill(params.lsuBeatLaneWidth)(BigInt(0))
      } else {
        Vector.tabulate(params.lsuBeatLaneWidth)(lane => words(laneAddress(lane)))
      }
    }
  }

  final class SparseMemModel(params: VecParams) {
    private val wordMask = (BigInt(1) << 32) - 1
    private val physicalWordMask =
      params.sparseBankCount * params.sparseEntriesPerBank - 1
    private val words = mutable.Map.empty[Long, BigInt].withDefaultValue(BigInt(0))

    private def physicalAddress(baseAddr: Long, offset: Long): Long =
      (((baseAddr + offset) >>> 2) & physicalWordMask) * params.sparseWordBytes

    def clear(): Unit = words.clear()

    def writeVector(base: Long, values: Seq[BigInt]): Unit = {
      require(values.length == params.laneWidth)
      values.zipWithIndex.foreach { case (value, lane) =>
        words(physicalAddress(base, lane * params.sparseWordBytes.toLong)) =
          value & wordMask
      }
    }

    def readVector(base: Long): Vector[BigInt] =
      Vector.tabulate(params.laneWidth) { lane =>
        words(physicalAddress(base, lane * params.sparseWordBytes.toLong))
      }

    def accept(
      baseAddr: Long,
      op: Int,
      mask: BigInt,
      offsets: Vector[Long],
      operands: Vector[BigInt]
    ): Vector[BigInt] = {
      require(offsets.length == params.sparseLaneWidth)
      require(operands.length == params.sparseLaneWidth)
      val response = Array.fill(params.sparseLaneWidth)(BigInt(0))
      for (lane <- 0 until params.sparseLaneWidth if mask.testBit(lane)) {
        val address = physicalAddress(baseAddr, offsets(lane))
        val oldData = words(address)
        response(lane) = oldData
        op match {
          case 0 => ()
          case 1 => words(address) = operands(lane) & wordMask
          case 2 => words(address) = (oldData + operands(lane)) & wordMask
          case 3 => words(address) = oldData & operands(lane)
          case 4 => words(address) = oldData | operands(lane)
          case 5 => words(address) = oldData ^ operands(lane)
          case _ => throw new IllegalArgumentException(s"unsupported SparseMem op $op")
        }
      }
      response.toVector
    }
  }

  private final case class InstResponse(
    dueCycle: Int,
    ptr: Int,
    threads: Vector[Int]
  )

  private final case class UramResponse(
    dueCycle: Int,
    id: BigInt,
    data: Vector[BigInt]
  )

  private final case class SparseResponse(
    dueCycle: Int,
    id: BigInt,
    data: Vector[BigInt]
  )

  private def clearInputs(dut: VecGroup, params: VecParams): Unit = {
    dut.io.taskIn.valid.poke(false.B)
    dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
    dut.io.taskResp.ready.poke(true.B)
    for (thread <- 0 until params.maxThreadCount) {
      dut.io.instReq(thread).ready.poke(false.B)
    }
    dut.io.instResp.poke(
      0.U.asTypeOf(Vec(params.instQueueBank, new VecInstFetchResp(params))))
    dut.io.issueReq.ready.poke(true.B)
    dut.io.issueResp.valid.poke(false.B)
    dut.io.issueResp.bits.poke(0.U.asTypeOf(new VecGroupIssueResp(params)))
    dut.io.uramReq.ready.poke(true.B)
    dut.io.uramResp.valid.poke(false.B)
    dut.io.uramResp.bits.poke(0.U.asTypeOf(new VecLSUUramResp(params)))
    dut.io.sparseReq.ready.poke(false.B)
    dut.io.sparseResp.valid.poke(false.B)
    dut.io.sparseResp.bits.poke(0.U.asTypeOf(new VecLSUSparseResp(params)))
  }

  def runWorkload(
    dut: VecGroup,
    params: VecParams,
    program: Vector[KernelInst],
    tasks: Vector[Task],
    memory: UramModel,
    sparseMemory: Option[SparseMemModel] = None,
    uramResponseLatency: Int = 1,
    sparseResponseLatency: Int = 1,
    instResponseLatency: Int = 1,
    maxCycles: Int = 200000
  ): RunResult = {
    require(program.nonEmpty)
    require(program.length <= params.maxInstCount)
    require(tasks.nonEmpty)
    require(uramResponseLatency >= 1)
    require(sparseResponseLatency >= 1)
    require(instResponseLatency >= 1)
    require(tasks.forall(task => task.slotId >= 0 && task.slotId < params.maxInflightBlock))
    require(tasks.forall(task => task.uramChannelStrides.isEmpty ||
      task.uramChannelStrides.length == FlexVecTCSR.bankCount))
    require(tasks.forall(task => task.sBases.isEmpty || task.sBases.length == 4))
    require(tasks.forall(task => task.vBases.isEmpty || task.vBases.length == 4))

    clearInputs(dut, params)

    val pendingInstResponses =
      Array.fill(params.instQueueBank)(mutable.Queue.empty[InstResponse])
    val pendingUramResponses = mutable.Queue.empty[UramResponse]
    val pendingSparseResponses = mutable.Queue.empty[SparseResponse]
    val acceptCycles = mutable.ArrayBuffer.empty[Int]
    val doneCycles = mutable.ArrayBuffer.empty[Int]
    val scheduleTimeline = mutable.ArrayBuffer.empty[String]
    val aluConflictTimeline = mutable.ArrayBuffer.empty[Set[String]]
    val scheduleEventNames = dut.io.schedulePerf.namedEvents.map(_._1)
    val aluConflictEventNames = dut.io.aluConflictPerf.namedEvents.map(_._1)

    val bankMask = params.instQueueBank - 1
    var nextTask = 0
    var completedTasks = 0
    var executedInstructions = 0L
    var uramReadRequests = 0
    var uramWriteRequests = 0
    var sparseRequests = 0
    var cycle = 0

    while (completedTasks < tasks.length) {
      assert(cycle < maxCycles,
        s"timed out after $cycle cycles with $completedTasks/${tasks.length} tasks complete")

      val canOfferTask = nextTask < tasks.length
      dut.io.taskIn.valid.poke(canOfferTask.B)
      dut.io.taskIn.bits.poke(0.U.asTypeOf(new VecVForkTaskReq(params)))
      if (canOfferTask) {
        val task = tasks(nextTask)
        dut.io.taskIn.bits.slotId.poke(task.slotId.U)
        dut.io.taskIn.bits.startSlot.poke(0.U)
        dut.io.taskIn.bits.instCount.poke(program.length.U)
        dut.io.taskIn.bits.cmd.raw.poke((BigInt(1) << 40).U)
        dut.io.taskIn.bits.coord.d2.poke(task.d2.U)
        dut.io.taskIn.bits.coord.d3.poke(task.d3.U)
        dut.io.taskIn.bits.csr.uramChannelStride.zipWithIndex.foreach { case (stride, selector) =>
          val channelStride = task.uramChannelStrides.lift(selector)
            .getOrElse(params.uramChannelBytes.toLong)
          stride.poke(channelStride.U)
        }
        for (iter <- 0 until 4) {
          dut.io.taskIn.bits.sBase(iter).poke(
            task.sBases.lift(iter).getOrElse(task.base).U)
          dut.io.taskIn.bits.vBase(iter).poke(
            task.vBases.lift(iter).getOrElse(task.base).U)
        }
      }

      dut.io.instResp.poke(
        0.U.asTypeOf(Vec(params.instQueueBank, new VecInstFetchResp(params))))
      val drivenInstResponses = Array.fill(params.instQueueBank)(false)
      for (bank <- 0 until params.instQueueBank) {
        pendingInstResponses(bank).headOption
          .filter(_.dueCycle <= cycle)
          .foreach { response =>
            val inst = program(response.ptr)
            response.threads.foreach { thread =>
              dut.io.instResp(bank).dst(thread).poke(true.B)
            }
            dut.io.instResp(bank).inst.raw.poke(inst.raw.U)
            dut.io.instResp(bank).inst.data.poke(inst.data.U)
            drivenInstResponses(bank) = true
          }
      }

      for (thread <- 0 until params.maxThreadCount) {
        dut.io.instReq(thread).ready.poke(false.B)
      }
      val acceptedInstRequests = mutable.ArrayBuffer.empty[(Int, Int, Vector[Int])]
      for (bank <- 0 until params.instQueueBank) {
        val candidates = (0 until params.maxThreadCount).filter { thread =>
          dut.io.instReq(thread).valid.peek().litToBoolean &&
            ((dut.io.instReq(thread).bits.ptr.peek().litValue.toInt & bankMask) == bank)
        }
        candidates.headOption.foreach { first =>
          val ptr = dut.io.instReq(first).bits.ptr.peek().litValue.toInt
          assert(ptr >= 0 && ptr < program.length,
            s"thread $first requested instruction $ptr outside program length ${program.length}")
          val mergedThreads = candidates.filter { thread =>
            dut.io.instReq(thread).bits.ptr.peek().litValue.toInt == ptr
          }.toVector
          mergedThreads.foreach(thread => dut.io.instReq(thread).ready.poke(true.B))
          acceptedInstRequests += ((bank, ptr, mergedThreads))
        }
      }

      dut.io.uramReq.ready.poke(true.B)
      dut.io.uramResp.valid.poke(false.B)
      dut.io.uramResp.bits.poke(0.U.asTypeOf(new VecLSUUramResp(params)))
      val driveUramResponse = pendingUramResponses.headOption.exists(_.dueCycle <= cycle)
      if (driveUramResponse) {
        val response = pendingUramResponses.front
        dut.io.uramResp.valid.poke(true.B)
        dut.io.uramResp.bits.id.poke(response.id.U)
        response.data.zipWithIndex.foreach { case (word, lane) =>
          dut.io.uramResp.bits.data(lane).poke(word.U)
        }
      }

      dut.io.issueReq.ready.poke(true.B)
      dut.io.issueResp.valid.poke(false.B)
      dut.io.sparseReq.ready.poke(sparseMemory.nonEmpty.B)
      dut.io.sparseResp.valid.poke(false.B)
      dut.io.sparseResp.bits.poke(0.U.asTypeOf(new VecLSUSparseResp(params)))
      val driveSparseResponse =
        pendingSparseResponses.headOption.exists(_.dueCycle <= cycle)
      if (driveSparseResponse) {
        val response = pendingSparseResponses.front
        dut.io.sparseResp.valid.poke(true.B)
        dut.io.sparseResp.bits.id.poke(response.id.U)
        response.data.zipWithIndex.foreach { case (word, lane) =>
          dut.io.sparseResp.bits.outData(lane).poke(word.U)
        }
      }

      val taskFire =
        canOfferTask && dut.io.taskIn.ready.peek().litToBoolean
      val taskRespFire =
        dut.io.taskResp.valid.peek().litToBoolean && dut.io.taskResp.ready.peek().litToBoolean
      val uramReqFire =
        dut.io.uramReq.valid.peek().litToBoolean && dut.io.uramReq.ready.peek().litToBoolean
      val uramRespFire =
        driveUramResponse && dut.io.uramResp.ready.peek().litToBoolean
      val sparseReqFire =
        sparseMemory.nonEmpty && dut.io.sparseReq.valid.peek().litToBoolean &&
          dut.io.sparseReq.ready.peek().litToBoolean
      val sparseRespFire =
        driveSparseResponse && dut.io.sparseResp.ready.peek().litToBoolean

      val scheduleReasons = dut.io.schedulePerf.namedEvents.collect {
        case (name, event) if event.peek().litToBoolean => name
      }
      assert(scheduleReasons.length == 1,
        s"cycle $cycle has ${scheduleReasons.length} VecGroup schedule reasons: " +
          scheduleReasons.mkString(", "))
      scheduleTimeline += scheduleReasons.head
      val aluConflictReasons = dut.io.aluConflictPerf.namedEvents.collect {
        case (name, event) if event.peek().litToBoolean => name
      }.toSet
      assert(aluConflictReasons.nonEmpty == scheduleReasons.contains("AluConflict"),
        s"cycle $cycle ALU conflict details do not match the aggregate reason: " +
          aluConflictReasons.mkString(", "))
      aluConflictTimeline += aluConflictReasons

      assert(!dut.io.issueReq.valid.peek().litToBoolean,
        "operator benchmark emitted an unexpected external issue request")
      if (sparseMemory.isEmpty) {
        assert(!dut.io.sparseReq.valid.peek().litToBoolean,
          "operator benchmark emitted an unexpected SparseMem request")
      }

      val acceptedUramResponse = if (uramReqFire) {
        val address = dut.io.uramReq.bits.address.peek().litValue.toLong
        val channelStride = dut.io.uramReq.bits.channelStride.peek().litValue.toLong
        val isWrite = dut.io.uramReq.bits.isWrite.peek().litToBoolean
        val mask = dut.io.uramReq.bits.mask.peek().litValue
        val data = Vector.tabulate(params.lsuBeatLaneWidth) { lane =>
          dut.io.uramReq.bits.data(lane).peek().litValue
        }
        Some(UramResponse(
          dueCycle = cycle + uramResponseLatency,
          id = dut.io.uramReq.bits.id.peek().litValue,
          data = memory.accept(address, channelStride, isWrite, mask, data)
        ))
      } else None

      val acceptedSparseResponse = if (sparseReqFire) {
        val request = dut.io.sparseReq.bits.req
        val model = sparseMemory.get
        Some(SparseResponse(
          dueCycle = cycle + sparseResponseLatency,
          id = dut.io.sparseReq.bits.id.peek().litValue,
          data = model.accept(
            baseAddr = request.baseAddr.peek().litValue.toLong,
            op = request.op.peek().litValue.toInt,
            mask = request.mask.peek().litValue,
            offsets = Vector.tabulate(params.sparseLaneWidth) { lane =>
              request.offset(lane).peek().litValue.toLong
            },
            operands = Vector.tabulate(params.sparseLaneWidth) { lane =>
              request.inData(lane).peek().litValue
            }
          )
        ))
      } else None

      if (taskFire) {
        acceptCycles += cycle
        nextTask += 1
      }
      if (taskRespFire) {
        val taskInstructions = dut.io.taskResp.bits.executedInsts.peek().litValue
        assert(taskInstructions == program.length,
          s"task executed $taskInstructions/${program.length} instructions")
        executedInstructions += taskInstructions.toLong
        doneCycles += cycle
        completedTasks += 1
      }
      if (uramReqFire) {
        if (dut.io.uramReq.bits.isWrite.peek().litToBoolean) uramWriteRequests += 1
        else uramReadRequests += 1
      }
      if (sparseReqFire) sparseRequests += 1

      dut.clock.step()

      for (bank <- 0 until params.instQueueBank) {
        if (drivenInstResponses(bank)) {
          pendingInstResponses(bank).dequeue()
        }
      }
      acceptedInstRequests.foreach { case (bank, ptr, threads) =>
        pendingInstResponses(bank).enqueue(
          InstResponse(cycle + instResponseLatency, ptr, threads))
      }
      if (uramRespFire) {
        pendingUramResponses.dequeue()
      }
      if (sparseRespFire) {
        pendingSparseResponses.dequeue()
      }
      acceptedUramResponse.foreach(pendingUramResponses.enqueue(_))
      acceptedSparseResponse.foreach(pendingSparseResponses.enqueue(_))
      cycle += 1
    }

    assert(nextTask == tasks.length,
      s"accepted $nextTask/${tasks.length} tasks")
    assert(doneCycles.length == tasks.length,
      s"completed ${doneCycles.length}/${tasks.length} tasks")
    assert(acceptCycles.nonEmpty && doneCycles.nonEmpty)

    val firstAcceptCycle = acceptCycles.head
    val lastDoneCycle = doneCycles.last
    val measuredSchedule = scheduleTimeline.slice(firstAcceptCycle, lastDoneCycle)
    val measuredAluConflicts = aluConflictTimeline.slice(firstAcceptCycle, lastDoneCycle)
    val scheduleCounts = scheduleEventNames.map { name =>
      name -> measuredSchedule.count(_ == name)
    }.toVector
    val aluConflictCounts = aluConflictEventNames.map { name =>
      name -> measuredAluConflicts.count(_.contains(name))
    }.toVector
    assert(scheduleCounts.map(_._2).sum == lastDoneCycle - firstAcceptCycle,
      "VecGroup schedule counters do not cover the complete measurement interval")
    RunResult(
      taskCount = tasks.length,
      firstAcceptCycle = firstAcceptCycle,
      lastDoneCycle = lastDoneCycle,
      totalCycles = lastDoneCycle - firstAcceptCycle,
      executedInstructions = executedInstructions,
      acceptCycles = acceptCycles.toVector,
      doneCycles = doneCycles.toVector,
      uramReadRequests = uramReadRequests,
      uramWriteRequests = uramWriteRequests,
      sparseRequests = sparseRequests,
      scheduleCounts = scheduleCounts,
      aluConflictCounts = aluConflictCounts
    )
  }
}
