package rvtng.flexvec

import chisel3._
import chisel3.simulator.PeekPokeAPI._
import rvtng.top.TensorInst
import rvtng.uram.SparseMemResp

import scala.collection.mutable

private[flexvec] object FlexVecTestBuilder {
  val sharedVecGroupCacheKey = "flexvec-integration-vec-group"
  val sharedVecGroupParams = VecParams(
    maxInstCount = 512,
    maxInflightBlock = 4,
    maxThreadCount = 8,
    maxVecGroup = 1,
    maxVecSubCore = 4,
    laneWidth = 64,
    subRegLaneWidth = 16,
    lsuPortBytes = 128
  )
  val sharedFlexVecTopCacheKey = "flexvec-full-top"
  val sharedFlexVecTopParams = VecParams(
    maxInstCount = 16,
    maxInflightBlock = 4,
    maxThreadCount = 4,
    maxVecGroup = 2,
    maxVecSubCore = 4,
    laneWidth = 64,
    subRegLaneWidth = 16,
    lsuPortBytes = 128
  )

  final case class KernelInst(name: String, raw: BigInt, data: BigInt = 0)

  sealed trait KernelFlow {
    def commandRaw(programLength: Int): BigInt
    def dim0: Int
    def dim1: Int
    def expectedInstructions(programLength: Int): Long
  }

  case object DynamicFlow extends KernelFlow {
    override def commandRaw(programLength: Int): BigInt = BigInt(1) << 40
    override val dim0: Int = 0
    override val dim1: Int = 0
    override def expectedInstructions(programLength: Int): Long = programLength
  }

  final case class StructuredLoopFlow(
    prologueEnd: Int,
    loopEnd: Int,
    iterations: Int
  ) extends KernelFlow {
    require(prologueEnd >= 0)
    require(loopEnd > prologueEnd)
    require(iterations > 0)

    override def commandRaw(programLength: Int): BigInt = {
      require(programLength <= 0xff,
        s"structured FlexVec flow supports at most 255 instructions, got $programLength")
      require(loopEnd <= programLength)
      (BigInt(programLength & 0xff) << 32) |
        (BigInt(loopEnd & 0xff) << 24) |
        (BigInt(loopEnd & 0xff) << 16) |
        (BigInt(prologueEnd & 0xff) << 8) |
        BigInt(prologueEnd & 0xff)
    }

    override val dim0: Int = iterations - 1
    override val dim1: Int = 0

    override def expectedInstructions(programLength: Int): Long =
      prologueEnd.toLong +
        iterations.toLong * (loopEnd - prologueEnd) +
        (programLength - loopEnd)
  }

  /** Five segments with d1 outside d0; epilogues restore the enclosing scope. */
  final case class NestedLoopFlow(
    pro0End: Int,
    pro1End: Int,
    loopEnd: Int,
    epi1End: Int,
    dim0: Int,
    dim1: Int
  ) extends KernelFlow {
    require(dim0 >= 0 && dim1 >= 0)
    private val boundaries = Vector(0, pro0End, pro1End, loopEnd, epi1End)
    require(boundaries.sliding(2).forall(pair => pair.head <= pair.last))

    override def commandRaw(programLength: Int): BigInt = {
      require(programLength >= epi1End && programLength <= 0xff)
      (boundaries.tail :+ programLength).zipWithIndex.foldLeft(BigInt(0)) {
        case (command, (end, segment)) => command | (BigInt(end) << (segment * 8))
      }
    }

    override def expectedInstructions(programLength: Int): Long =
      pro0End.toLong + (dim1 + 1L) * (
        pro1End - pro0End + (dim0 + 1L) * (loopEnd - pro1End) + epi1End - loopEnd) +
        programLength - epi1End
  }

  final case class KernelProgram(
    program: Vector[KernelInst],
    maxClockHandAge: Int,
    flow: KernelFlow = DynamicFlow,
    expectedInstructionCount: Option[Long] = None
  ) {
    require(program.nonEmpty, "a FlexVec kernel must contain at least one instruction")
    require(maxClockHandAge < 16,
      s"Clock-Hands source age $maxClockHandAge exceeds the 4-bit source field")

    def length: Int = program.length
    def expectedInstructions: Long =
      expectedInstructionCount.getOrElse(flow.expectedInstructions(program.length))
  }

  final case class ClockReg private[FlexVecTestBuilder] (queue: Int, hand: Int)

  /** Builds dependency-correct FlexVec kernels using Clock-Hands source ages.
    *
    * Every method that writes a vector register returns a logical ClockReg.
    * Consumers name that value rather than manually calculating vrs1/vrs2 ages.
    */
  final class ClockHandsBuilder {
    private val head = Array(0, 0)
    private val instructions = mutable.ArrayBuffer.empty[KernelInst]
    private var observedMaxSourceAge = 0
    private var loopFlow = Option.empty[StructuredLoopFlow]
    private var dynamicExpectedExtra = 0L

    private def raw(op6: Int, body: BigInt = 0): BigInt =
      (BigInt(op6 & 0x3f) << 26) | body

    private def source(reg: ClockReg): Int = {
      val age = head(reg.queue) - reg.hand
      require(age >= 0 && age < 16,
        s"Clock-Hands source age $age exceeds queue ${reg.queue} at instruction ${instructions.length}")
      observedMaxSourceAge = math.max(observedMaxSourceAge, age)
      reg.queue * 16 + age
    }

    private def write(queue: Int, inst: => KernelInst): ClockReg = {
      require(queue == 0 || queue == 1, s"invalid Clock-Hands queue $queue")
      instructions += inst
      head(queue) += 1
      ClockReg(queue, head(queue))
    }

    def emit(inst: KernelInst): Unit = instructions += inst

    /** Emits one hardware-structured loop body.
      *
      * The program stores the body once. VecGroupThreadController repeats the
      * [prologueEnd, loopEnd) range through its static d0 loop, so throughput
      * tests do not pay a scalar branch for every vector instruction.
      */
    def loop(iterations: Int)(body: => Unit): Unit = {
      require(loopFlow.isEmpty, "one KernelProgram supports one structured loop")
      require(dynamicExpectedExtra == 0, "structured and dynamic loops cannot share one test kernel")
      require(iterations > 0)
      val prologueEnd = instructions.length
      body
      val loopEnd = instructions.length
      require(loopEnd > prologueEnd, "structured loop body must not be empty")
      loopFlow = Some(StructuredLoopFlow(prologueEnd, loopEnd, iterations))
    }

    def scalarAdd(name: String, dst: Int, left: Int, right: Int): Unit = {
      require(Seq(dst, left, right).forall(reg => reg >= 0 && reg < 8))
      emit(KernelInst(name, raw(0x3e,
        (BigInt(dst) << 23) |
          (BigInt(1) << 15) |
          (BigInt(right) << 12) |
          (BigInt(left) << 7))))
    }

    def scalarBinary(
      name: String,
      dst: Int,
      left: Int,
      right: Int,
      func8: Int,
      func2: Int
    ): Unit = {
      require(Seq(dst, left, right).forall(reg => reg >= 0 && reg < 8))
      require(func8 >= 0 && func8 < 256)
      require(func2 >= 0 && func2 < 4)
      emit(KernelInst(name, raw(0x3e,
        (BigInt(dst) << 23) |
          (BigInt(func8) << 15) |
          (BigInt(right) << 12) |
          (BigInt(func2) << 10) |
          (BigInt(left) << 7))))
    }

    def scalarShift(
      name: String,
      dst: Int,
      left: Int,
      right: Int,
      op: Int
    ): Unit = {
      require(op >= 0 && op <= 3)
      scalarBinary(name, dst, left, right, func8 = 0, func2 = op)
    }

    def scalarArithmetic(
      name: String,
      dst: Int,
      left: Int,
      right: Int,
      op: Int
    ): Unit = {
      require(op >= 0 && op <= 2)
      scalarBinary(name, dst, left, right, func8 = 1, func2 = op)
    }

    def scalarGetDim(name: String, dst: Int, selector: Int): Unit = {
      require(dst >= 0 && dst < 8)
      require(selector >= 0 && selector < 4)
      scalarBinary(name, dst, left = selector, right = 0, func8 = 1, func2 = 3)
    }

    def scalarGetIterator(
      name: String,
      dst: Int,
      selector: Int,
      vector: Boolean
    ): Unit = {
      require(dst >= 0 && dst < 8)
      require(selector >= 0 && selector < 4)
      scalarBinary(
        name,
        dst,
        left = 0,
        right = selector,
        func8 = if (vector) 3 else 2,
        func2 = selector)
    }

    def scalarBranch(
      name: String,
      predicate: Int,
      left: Int,
      right: Int,
      offset: Int
    ): Unit = {
      require(predicate >= 0 && predicate < 4)
      require(Seq(left, right).forall(reg => reg >= 0 && reg < 8))
      require(offset >= -128 && offset <= 127)
      emit(KernelInst(name, raw(0x3f,
        (BigInt(offset & 0xff) << 15) |
          (BigInt(right) << 12) |
          (BigInt(predicate) << 10) |
          (BigInt(left) << 7))))
    }

    /** Builds a compact fixed-trip-count scalar branch loop.
      *
      * Prefer [[loop]] when one static loop range is sufficient. This form is
      * for kernels that need more than one loop region or a scalar branch.
      */
    def dynamicLoop(
      iterations: Int,
      counterScalar: Int = 0,
      limitScalar: Int = 1,
      oneScalar: Int = 2
    )(body: => Unit): Unit = {
      require(iterations > 0)
      require(loopFlow.isEmpty, "structured and dynamic loops cannot share one test kernel")
      require(dynamicExpectedExtra == 0, "one KernelProgram supports one dynamic loop")
      g2sBroadcast64("loop.counter", counterScalar, 0)
      g2sBroadcast64("loop.limit", limitScalar, iterations)
      g2sBroadcast64("loop.one", oneScalar, 1)
      val loopStart = instructions.length
      body
      scalarAdd("loop.increment", counterScalar, counterScalar, oneScalar)
      val branchPc = instructions.length
      scalarBranch(
        "loop.back",
        predicate = 2,
        left = counterScalar,
        right = limitScalar,
        offset = loopStart - branchPc)
      val loopInstructionCount = instructions.length - loopStart
      dynamicExpectedExtra = (iterations - 1L) * loopInstructionCount
    }

    def scalarBitwise(name: String, dst: Int, lut: Int): Unit = {
      require(dst >= 0 && dst < 8)
      require(lut >= 0 && lut < 16)
      val func8 = (1 << 2) | ((lut >> 2) & 3)
      val func2 = lut & 3
      emit(KernelInst(name, raw(0x3e,
        (BigInt(dst) << 23) |
          (BigInt(func8) << 15) |
          (BigInt(func2) << 10))))
    }

    def scalarBitwise(
      name: String,
      dst: Int,
      left: Int,
      right: Int,
      lut: Int
    ): Unit = {
      require(Seq(dst, left, right).forall(reg => reg >= 0 && reg < 8))
      require(lut >= 0 && lut < 16)
      val func8 = (1 << 2) | ((lut >> 2) & 3)
      val func2 = lut & 3
      scalarBinary(name, dst, left, right, func8, func2)
    }

    def g2sBroadcast64(name: String, dst: Int, value: BigInt): Unit = {
      require(dst >= 0 && dst < 8)
      emit(KernelInst(name, raw(0x10,
        (BigInt(dst) << 23) | (BigInt(1) << 17)), value))
    }

    def load(
      name: String,
      queue: Int,
      selector: Int,
      address: Long
    ): ClockReg = write(queue, KernelInst(name, raw(0x10,
      (BigInt(queue) << 25) | (BigInt(selector & 3) << 15)), address))

    def sparseLinearLoad(
      name: String,
      queue: Int,
      selector: Int,
      address: Long
    ): ClockReg = write(queue, KernelInst(name, raw(0x10,
      (BigInt(queue) << 25) |
        (BigInt(selector & 3) << 15) |
        (BigInt(1) << 12)), address))

    def broadcastLoad(
      name: String,
      queue: Int,
      source: Int,
      addressOrValue: Long
    ): ClockReg = {
      require(source >= 2 && source <= 5)
      write(queue, KernelInst(name, raw(0x10,
        (BigInt(queue) << 25) | (BigInt(source) << 12)), addressOrValue))
    }

    def uramBroadcast32(name: String, queue: Int, address: Long): ClockReg =
      broadcastLoad(name, queue, source = 2, address)

    def sparseBroadcast32(name: String, queue: Int, address: Long): ClockReg =
      broadcastLoad(name, queue, source = 3, address)

    def scalarBroadcast32(
      name: String,
      queue: Int,
      scalar: Int
    ): ClockReg = {
      require(scalar >= 0 && scalar < 8)
      write(queue, KernelInst(name, raw(0x10,
        (BigInt(queue) << 25) |
          (BigInt(4) << 12) |
          (BigInt(scalar) << 7))))
    }

    /** Broadcasts a 32-bit instruction payload without accessing URAM. */
    def g2vBroadcast32(name: String, queue: Int, value: BigInt): ClockReg =
      write(queue, KernelInst(name, raw(0x10,
        (BigInt(queue) << 25) | (BigInt(5) << 12)), value))

    def scalarLoad(
      name: String,
      dst: Int,
      address: Long,
      sparse: Boolean
    ): Unit = {
      require(dst >= 0 && dst < 8)
      emit(KernelInst(name, raw(0x10,
        (BigInt(dst) << 23) |
          (BigInt(if (sparse) 7 else 6) << 12)), address))
    }

    def maskedLoad(
      name: String,
      queue: Int,
      fallback: ClockReg,
      maskScalar: Int,
      kind: Int,
      addressOrValue: Long,
      valueScalar: Int = 0
    ): ClockReg = {
      require(Set(1, 3, 5, 7, 9, 10).contains(kind))
      require(maskScalar >= 0 && maskScalar < 8)
      require(valueScalar >= 0 && valueScalar < 8)
      write(queue, KernelInst(name, raw(0x10,
        (BigInt(queue) << 25) |
          (BigInt(kind) << 20) |
          (BigInt(source(fallback)) << 15) |
          (BigInt(maskScalar) << 12) |
          (BigInt(valueScalar) << 7)), addressOrValue))
    }

    def store(name: String, selector: Int, value: ClockReg, address: Long): Unit =
      emit(KernelInst(name, raw(0x11,
        (BigInt(selector & 3) << 20) |
          (BigInt(source(value)) << 15)), address))

    def sparseLinearStore(name: String, value: ClockReg, address: Long): Unit =
      emit(KernelInst(name, raw(0x11,
        (BigInt(source(value)) << 15) | (BigInt(1) << 12)), address))

    def scalarStore(
      name: String,
      scalar: Int,
      address: Long,
      sparse: Boolean
    ): Unit = {
      require(scalar >= 0 && scalar < 8)
      emit(KernelInst(name, raw(0x11,
        (BigInt(scalar) << 15) |
          (BigInt(if (sparse) 3 else 2) << 12)), address))
    }

    def maskedStore(
      name: String,
      value: ClockReg,
      maskScalar: Int,
      address: Long
    ): Unit = emit(KernelInst(name, raw(0x11,
      (BigInt(1) << 22) |
        (BigInt(source(value)) << 15) |
        (BigInt(maskScalar & 7) << 12)), address))

    def maskedSparseStore(
      name: String,
      value: ClockReg,
      maskScalar: Int,
      address: Long
    ): Unit = emit(KernelInst(name, raw(0x11,
      (BigInt(2) << 22) |
        (BigInt(source(value)) << 15) |
        (BigInt(maskScalar & 7) << 12)), address))

    def shift(
      name: String,
      queue: Int,
      value: ClockReg,
      op: Int,
      amount: Int
    ): ClockReg = {
      require(op >= 1 && op <= 3)
      write(queue, KernelInst(name, raw(0x20,
        (BigInt(queue) << 25) |
          (BigInt(1) << 20) |
          (BigInt(op) << 17) |
          (BigInt(amount & 0x1f) << 12) |
          (BigInt(source(value)) << 7))))
    }

    def intBinary(
      name: String,
      queue: Int,
      func8: Int,
      left: ClockReg,
      right: ClockReg
    ): ClockReg = write(queue, KernelInst(name, raw(0x21,
      (BigInt(queue) << 25) |
        (BigInt(source(right)) << 20) |
        (BigInt(source(left)) << 15) |
        (BigInt(func8 & 0xff) << 7))))

    def fpBinary(
      name: String,
      func5: Int,
      queue: Int,
      left: ClockReg,
      right: ClockReg
    ): ClockReg = write(queue, KernelInst(name, raw(0x22,
      (BigInt(queue) << 25) |
        (BigInt(source(right)) << 20) |
        (BigInt(source(left)) << 15) |
        (BigInt(func5 & 0x1f) << 10))))

    def compare(
      name: String,
      kind: Int,
      predicate: Int,
      dstScalar: Int,
      left: ClockReg,
      right: ClockReg
    ): Unit = emit(KernelInst(name, raw(0x23,
      (BigInt(source(right)) << 20) |
        (BigInt(source(left)) << 15) |
        (BigInt(dstScalar & 7) << 12) |
        (BigInt(kind & 3) << 10) |
        (BigInt(predicate & 7) << 7))))

    def mux(
      name: String,
      queue: Int,
      keep: ClockReg,
      replace: ClockReg,
      maskScalar: Int
    ): ClockReg = write(queue, KernelInst(name, raw(0x23,
      (BigInt(queue) << 25) |
        (BigInt(source(replace)) << 20) |
        (BigInt(source(keep)) << 15) |
        (BigInt(maskScalar & 7) << 12))))

    def shuffle(
      name: String,
      queue: Int,
      value: ClockReg,
      op: Int,
      data: BigInt,
      amountScalar: Int = 0
    ): ClockReg = write(queue, KernelInst(name, raw(0x1f,
      (BigInt(queue) << 25) |
        (BigInt(source(value)) << 15) |
        (BigInt(op & 7) << 12) |
        (BigInt(amountScalar & 7) << 7)), data))

    def shuffleXor(
      name: String,
      queue: Int,
      value: ClockReg,
      amount: Int
    ): ClockReg = shuffle(name, queue, value, op = 0, data = amount)

    def shuffleRotateRight(
      name: String,
      queue: Int,
      value: ClockReg,
      amount: Int
    ): ClockReg = shuffle(name, queue, value, op = 2, data = amount)

    def sfu(
      name: String,
      queue: Int,
      op: Int,
      value: ClockReg
    ): ClockReg = {
      require(op >= 0 && op <= 7)
      write(queue, KernelInst(name, raw(0x20,
        (BigInt(queue) << 25) |
          (BigInt(2) << 20) |
          (BigInt(op) << 12) |
          (BigInt(source(value)) << 7))))
    }

    def eru(
      name: String,
      queue: Int,
      op: Int,
      value: ClockReg
    ): ClockReg = {
      require(op == 0 || op == 1)
      write(queue, KernelInst(name, raw(0x20,
        (BigInt(queue) << 25) |
          (BigInt(2) << 20) |
          (BigInt(1) << 17) |
          (BigInt(op) << 12) |
          (BigInt(source(value)) << 7))))
    }

    def convert(
      name: String,
      queue: Int,
      op: Int,
      roundingMode: Int,
      value: ClockReg
    ): ClockReg = {
      require(op >= 0 && op <= 7)
      require(roundingMode >= 0 && roundingMode <= 4)
      write(queue, KernelInst(name, raw(0x20,
        (BigInt(queue) << 25) |
          (BigInt(2) << 20) |
          (BigInt(1) << 18) |
          (BigInt(op) << 15) |
          (BigInt(roundingMode) << 12) |
          (BigInt(source(value)) << 7))))
    }

    def sparseAtomic(
      name: String,
      op6: Int,
      operands: ClockReg,
      offsets: ClockReg,
      maskScalar: Int,
      baseAddress: Long,
      unmasked: Boolean = false
    ): Unit = {
      require(op6 >= 0x14 && op6 <= 0x17)
      emit(KernelInst(name, raw(op6,
        (if (unmasked) BigInt(1) << 25 else BigInt(0)) |
          (BigInt(source(offsets)) << 20) |
          (BigInt(source(operands)) << 15) |
          (BigInt(maskScalar & 7) << 12)), baseAddress))
    }

    def sparseAtomicAdd(
      name: String,
      operands: ClockReg,
      offsets: ClockReg,
      maskScalar: Int,
      baseAddress: Long,
      unmasked: Boolean = false
    ): Unit = sparseAtomic(
      name, op6 = 0x14, operands, offsets, maskScalar, baseAddress, unmasked)

    def sparseIndexed(
      name: String,
      op6: Int,
      queue: Int,
      operandsOrFallback: ClockReg,
      offsets: ClockReg,
      maskScalar: Int,
      baseAddress: Long,
      unmasked: Boolean = false
    ): Option[ClockReg] = {
      require(op6 >= 0x12 && op6 <= 0x17)
      require(maskScalar >= 0 && maskScalar < 8)
      val inst = KernelInst(name, raw(op6,
        (if (unmasked) BigInt(1) << 25 else BigInt(queue) << 25) |
          (BigInt(source(offsets)) << 20) |
          (BigInt(source(operandsOrFallback)) << 15) |
          (BigInt(maskScalar) << 12)), baseAddress)
      if (op6 == 0x12) Some(write(queue, inst))
      else {
        emit(inst)
        None
      }
    }

    def sparseDynamic(
      name: String,
      op6: Int,
      function: Int,
      queue: Int,
      operandsOrFallback: ClockReg,
      offsets: ClockReg,
      baseScalar: Int,
      maskScalar: Int,
      unmasked: Boolean = false
    ): Option[ClockReg] = {
      require(op6 == 0x18 || op6 == 0x19)
      require(function >= 0 && function < 4)
      require(baseScalar >= 0 && baseScalar < 8)
      require(maskScalar >= 0 && maskScalar < 8)
      val isStore = op6 == 0x18 && function == 1
      val isAtomic =
        (op6 == 0x18 && (function == 2 || function == 3)) ||
          (op6 == 0x19 && (function == 0 || function == 1))
      require(!unmasked || isAtomic,
        "only dynamic SparseMem atomic instructions support the unmasked bit")
      val vb = if (unmasked) 1 else queue
      val inst = KernelInst(name, raw(op6,
        (BigInt(vb) << 25) |
          (BigInt(source(offsets)) << 20) |
          (BigInt(source(operandsOrFallback)) << 15) |
          (BigInt(maskScalar) << 12) |
          (BigInt(function) << 10) |
          (BigInt(baseScalar) << 7)))
      if (isStore || isAtomic) {
        emit(inst)
        None
      } else Some(write(queue, inst))
    }

    def result(): KernelProgram =
      KernelProgram(
        instructions.toVector,
        observedMaxSourceAge,
        loopFlow.getOrElse(DynamicFlow),
        if (dynamicExpectedExtra == 0) None
        else Some(instructions.length + dynamicExpectedExtra))
  }

  def raw(op6: Int, body: BigInt = 0): BigInt =
    (BigInt(op6 & 0x3f) << 26) | body

  private val u32Mask = (BigInt(1) << 32) - 1

  def floatBits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL)

  def bitsFloat(bits: BigInt): Float =
    java.lang.Float.intBitsToFloat((bits & u32Mask).toInt)

  def checkNear(
    actual: Seq[BigInt],
    expected: Seq[Double],
    absTolerance: Double,
    relTolerance: Double,
    clue: String
  ): Unit = {
    require(actual.length == expected.length)
    actual.zip(expected).zipWithIndex.foreach { case ((bits, exp), lane) =>
      val got = bitsFloat(bits).toDouble
      val tolerance = math.max(absTolerance, math.abs(exp) * relTolerance)
      assert(java.lang.Double.isFinite(got), s"$clue lane $lane is not finite: $got")
      assert(math.abs(got - exp) <= tolerance,
        f"$clue lane $lane: got=$got%.7f expected=$exp%.7f tolerance=$tolerance%.7f")
    }
  }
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
    vBases: Vector[Long] = Vector.empty,
    sDim0Strides: Vector[Long] = Vector.empty,
    vDim0Strides: Vector[Long] = Vector.empty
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
      atomicOp: Int,
      mask: BigInt,
      offsets: Vector[Long],
      operands: Vector[BigInt]
    ): Vector[BigInt] = {
      require(offsets.length == params.sparseLaneWidth)
      require(operands.length == params.sparseLaneWidth)
      val response = operands.map(_ & wordMask).toArray
      for (lane <- 0 until params.sparseLaneWidth if mask.testBit(lane)) {
        val address = physicalAddress(baseAddr, offsets(lane))
        val oldData = words(address)
        response(lane) = oldData
        op match {
          case 0 => ()
          case 1 => words(address) = operands(lane) & wordMask
          case 2 =>
            words(address) = (atomicOp match {
              case 0 => oldData + operands(lane)
              case 1 => oldData & operands(lane)
              case 2 => oldData | operands(lane)
              case 3 => oldData ^ operands(lane)
              case _ => throw new IllegalArgumentException(
                s"unsupported SparseMem atomic op $atomicOp")
            }) & wordMask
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
    dut.io.sparseResp.bits.poke(
      0.U.asTypeOf(new SparseMemResp(params.sparseMemChannelParms)))
  }

  def runWorkload(
    dut: VecGroup,
    params: VecParams,
    kernel: KernelProgram,
    tasks: Vector[Task],
    memory: UramModel,
    sparseMemory: Option[SparseMemModel] = None,
    uramResponseLatency: Int = 1,
    sparseResponseLatency: Int = 1,
    instResponseLatency: Int = 1,
    maxCycles: Int = 200000
  ): RunResult = {
    val program = kernel.program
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
    require(tasks.forall(task => task.sDim0Strides.isEmpty || task.sDim0Strides.length == 4))
    require(tasks.forall(task => task.vDim0Strides.isEmpty || task.vDim0Strides.length == 4))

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
        dut.io.taskIn.bits.cmd.raw.poke(kernel.flow.commandRaw(program.length).U)
        dut.io.taskIn.bits.csr.dim0.poke(kernel.flow.dim0.U)
        dut.io.taskIn.bits.csr.dim1.poke(kernel.flow.dim1.U)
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
          dut.io.taskIn.bits.csr.s(iter).dim0Stride.poke(
            task.sDim0Strides.lift(iter).getOrElse(0L).U)
          dut.io.taskIn.bits.csr.v(iter).dim0Stride.poke(
            task.vDim0Strides.lift(iter).getOrElse(0L).U)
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
      dut.io.sparseResp.bits.poke(
        0.U.asTypeOf(new SparseMemResp(params.sparseMemChannelParms)))
      val driveSparseResponse =
        pendingSparseResponses.headOption.exists(_.dueCycle <= cycle)
      if (driveSparseResponse) {
        val response = pendingSparseResponses.front
        dut.io.sparseResp.valid.poke(true.B)
        dut.io.sparseResp.bits.id.poke(response.id.U)
        response.data.zipWithIndex.foreach { case (word, lane) =>
          dut.io.sparseResp.bits.data(lane).poke(word.U)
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
        val request = dut.io.sparseReq.bits
        val model = sparseMemory.get
        val mask = request.lanes.zipWithIndex.foldLeft(BigInt(0)) {
          case (bits, (lane, index)) =>
            if (lane.valid.peek().litToBoolean) bits.setBit(index) else bits
        }
        Some(SparseResponse(
          dueCycle = cycle + sparseResponseLatency,
          id = dut.io.sparseReq.bits.id.peek().litValue,
          data = model.accept(
            baseAddr = request.baseAddress.peek().litValue.toLong,
            op = request.op.peek().litValue.toInt,
            atomicOp = request.atomicOp.peek().litValue.toInt,
            mask = mask,
            offsets = Vector.tabulate(params.sparseLaneWidth) { lane =>
              request.lanes(lane).bits.offset.peek().litValue.toLong
            },
            operands = Vector.tabulate(params.sparseLaneWidth) { lane =>
              request.lanes(lane).bits.data.peek().litValue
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
        assert(taskInstructions == kernel.expectedInstructions,
          s"task executed $taskInstructions/${kernel.expectedInstructions} instructions " +
            s"from a ${program.length}-instruction kernel")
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

  final case class FlexVecTopRunConfig(
    tcsrWrites: Vector[(Int, BigInt)] = Vector.empty,
    tcsrChecks: Vector[(Int, BigInt)] = Vector.empty,
    responseLatency: Int = 1,
    maxCycles: Int = 20000,
    reset: Boolean = true
  ) {
    require(responseLatency >= 1)
    require(maxCycles > 0)
  }

  final case class FlexVecTopRunResult(
    cycles: Int,
    groupRequests: Vector[Int]
  )

  private final case class TopUramResponse(
    dueCycle: Int,
    id: BigInt,
    data: Vector[BigInt]
  )

  private def topTcsrInst(addr: Int, read: Boolean, rd: Int = 1): BigInt =
    (BigInt(3) << 23) |
      (BigInt(addr) << 13) |
      (BigInt(if (read) 1 else 0) << 12) |
      (BigInt(rd & 0x1f) << 7) |
      0x0b

  private def topScoreboardInst: BigInt =
    (BigInt(3) << 13) | 0x0b

  private def clearTopInputs(dut: FlexVecTop): Unit = {
    dut.io.instReq.valid.poke(false.B)
    dut.io.instReq.bits.poke(0.U.asTypeOf(new TensorInst))
    dut.io.instResp.ready.poke(true.B)
    dut.io.sbComp.ready.poke(true.B)
    dut.io.uramIfs.foreach { uram =>
      uram.a.ready.poke(true.B)
      uram.d.valid.poke(false.B)
      uram.d.bits.id.poke(0.U)
      uram.d.bits.data.get.foreach(_.poke(0.U))
    }
  }

  private def sendTopInst(
    dut: FlexVecTop,
    instWord: BigInt,
    rdData: BigInt
  ): Unit = {
    dut.io.instReq.valid.poke(true.B)
    dut.io.instReq.bits.instWord.poke(instWord.U)
    dut.io.instReq.bits.rs1Data.poke(0.U)
    dut.io.instReq.bits.rs2Data.poke(0.U)
    dut.io.instReq.bits.rdData.poke(rdData.U)
    var cycles = 0
    while (!dut.io.instReq.ready.peek().litToBoolean) {
      assert(cycles < 1000, "timeout waiting for FlexVecTop instReq.ready")
      dut.clock.step()
      cycles += 1
    }
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
  }

  private def readTopTcsr(dut: FlexVecTop, address: Int): BigInt = {
    dut.io.instReq.valid.poke(true.B)
    dut.io.instReq.bits.instWord.poke(topTcsrInst(address, read = true).U)
    dut.io.instReq.bits.rs1Data.poke(0.U)
    dut.io.instReq.bits.rs2Data.poke(0.U)
    dut.io.instReq.bits.rdData.poke(0.U)
    var cycles = 0
    while (!dut.io.instReq.ready.peek().litToBoolean) {
      assert(cycles < 1000, s"timeout sending FlexVecTop TCSR $address read")
      dut.clock.step()
      cycles += 1
    }
    dut.clock.step()
    dut.io.instReq.valid.poke(false.B)
    while (!dut.io.instResp.valid.peek().litToBoolean) {
      assert(cycles < 1000, s"timeout waiting for FlexVecTop TCSR $address response")
      dut.clock.step()
      cycles += 1
    }
    val result = dut.io.instResp.bits.data.peek().litValue
    dut.clock.step()
    result
  }

  private def unpackWords(value: BigInt, count: Int): Vector[BigInt] =
    Vector.tabulate(count) { word =>
      (value >> (word * 32)) & u32Mask
    }

  private def packWords(words: Seq[BigInt]): BigInt =
    words.zipWithIndex.foldLeft(BigInt(0)) { case (packed, (word, index)) =>
      packed | ((word & u32Mask) << (index * 32))
    }

  /** Runs one complete FlexVecTop program and waits for its scoreboard marker.
    *
    * Callers should compile `new FlexVecTop(sharedFlexVecTopParams)` with
    * `sharedFlexVecTopCacheKey`, then use `runParallel` for independent cases.
    * Every case gets a fresh process while all cases reuse the same Verilator
    * executable and the same UramModel semantics as VecGroup workload tests.
    */
  def runFlexVecTop(
    dut: FlexVecTop,
    params: VecParams,
    kernel: KernelProgram,
    memory: UramModel,
    config: FlexVecTopRunConfig = FlexVecTopRunConfig()
  ): FlexVecTopRunResult = {
    require(kernel.length <= params.maxInstCount,
      s"FlexVecTop kernel has ${kernel.length}/${params.maxInstCount} instructions")

    clearTopInputs(dut)
    if (config.reset) {
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
    }
    clearTopInputs(dut)
    dut.clock.step(2)

    config.tcsrWrites.foreach { case (address, value) =>
      sendTopInst(dut, topTcsrInst(address, read = false), value)
    }
    config.tcsrChecks.foreach { case (address, expected) =>
      val actual = readTopTcsr(dut, address)
      assert(actual == expected,
        s"FlexVecTop TCSR $address read 0x${actual.toString(16)}, expected 0x${expected.toString(16)}")
    }
    if (kernel.flow.dim0 != 0) {
      sendTopInst(dut, topTcsrInst(2, read = false), kernel.flow.dim0)
    }
    if (kernel.flow.dim1 != 0) {
      sendTopInst(dut, topTcsrInst(3, read = false), kernel.flow.dim1)
    }
    kernel.program.foreach { inst =>
      sendTopInst(dut, inst.raw, inst.data)
    }
    sendTopInst(
      dut,
      topTcsrInst(0, read = false),
      kernel.flow.commandRaw(kernel.length))

    val marker = BigInt("f1e5cafe", 16)
    sendTopInst(dut, topScoreboardInst, marker)

    val pending = Vector.fill(params.maxVecGroup)(mutable.Queue.empty[TopUramResponse])
    val groupRequests = Array.fill(params.maxVecGroup)(0)
    var cycle = 0
    var completed = false

    while (!completed) {
      assert(cycle < config.maxCycles,
        s"FlexVecTop timed out after $cycle cycles running ${kernel.program.map(_.name).mkString(", ")}")

      val driveResponse = Array.fill(params.maxVecGroup)(false)
      for (group <- 0 until params.maxVecGroup) {
        val uram = dut.io.uramIfs(group)
        uram.a.ready.poke(true.B)
        uram.d.valid.poke(false.B)
        pending(group).headOption.filter(_.dueCycle <= cycle).foreach { response =>
          uram.d.valid.poke(true.B)
          uram.d.bits.id.poke(response.id.U)
          uram.d.bits.data.get.zipWithIndex.foreach { case (channelData, channel) =>
            val start = channel * params.uramChannelLaneWidth
            channelData.poke(packWords(
              response.data.slice(start, start + params.uramChannelLaneWidth)).U)
          }
          driveResponse(group) = true
        }
      }

      val acceptedResponses = Array.fill[Option[TopUramResponse]](params.maxVecGroup)(None)
      val responseFires = Array.fill(params.maxVecGroup)(false)
      for (group <- 0 until params.maxVecGroup) {
        val uram = dut.io.uramIfs(group)
        val requestFire =
          uram.a.valid.peek().litToBoolean && uram.a.ready.peek().litToBoolean
        responseFires(group) =
          driveResponse(group) && uram.d.ready.peek().litToBoolean
        if (requestFire) {
          val ports = uram.a.bits.port
          ports.foreach(_.valid.expect(true.B))
          val address = ports.head.bits.address.peek().litValue.toLong
          val channelStride = if (ports.length == 1) params.uramChannelBytes.toLong
          else ports(1).bits.address.peek().litValue.toLong - address
          val isWrite = ports.head.bits.writeEnable.get.peek().litToBoolean
          ports.foreach { port =>
            port.bits.writeEnable.get.expect(isWrite.B)
          }
          val mask = ports.zipWithIndex.foldLeft(BigInt(0)) {
            case (laneMask, (port, channel)) =>
              val bytes = port.bits.byteEnable.peek().litValue
              (0 until params.uramChannelLaneWidth).foldLeft(laneMask) { (maskAcc, word) =>
                val nibble = (bytes >> (word * 4)) & 0xf
                assert(nibble == 0 || nibble == 0xf,
                  s"FlexVecTop emitted a partial 32-bit word byte mask 0x${nibble.toString(16)}")
                if (nibble == 0xf) maskAcc.setBit(channel * params.uramChannelLaneWidth + word)
                else maskAcc
              }
          }
          val data = ports.flatMap { port =>
            unpackWords(port.bits.data.get.peek().litValue, params.uramChannelLaneWidth)
          }.toVector
          acceptedResponses(group) = Some(TopUramResponse(
            dueCycle = cycle + config.responseLatency,
            id = uram.a.bits.id.peek().litValue,
            data = memory.accept(address, channelStride, isWrite, mask, data)))
          groupRequests(group) += 1
        }
      }

      completed = dut.io.sbComp.valid.peek().litToBoolean &&
        dut.io.sbComp.ready.peek().litToBoolean
      if (completed) {
        dut.io.sbComp.bits.entryId.expect(marker.U)
      }

      dut.clock.step()
      for (group <- 0 until params.maxVecGroup) {
        if (responseFires(group)) pending(group).dequeue()
        acceptedResponses(group).foreach(pending(group).enqueue(_))
      }
      cycle += 1
    }

    FlexVecTopRunResult(cycle, groupRequests.toVector)
  }
}
