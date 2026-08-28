package rvtng.flexvec

import scala.collection.mutable

import VecGroupThroughputTestSupport.KernelInst

private[flexvec] object TopKRadixSortTestSupport {
  val InputCount = 64 * 1024
  val TopK = 1024
  val RadixBits = 6
  val DigitShifts: Vector[Int] = Vector(26, 20, 14, 8, 2, 0)

  final case class Layout(laneWidth: Int) {
    require(laneWidth == 64)

    val vectorsPerTask: Int = 16
    val vectorCount: Int = InputCount / laneWidth
    val taskCount: Int = vectorCount / vectorsPerTask
    val input: Long = 0x000L
    val output: Long = 0x100L
    val vectorStride: Long = 0x200L
    val taskStride: Long = vectorsPerTask * vectorStride
    val prefixTaskBase: Long = vectorCount * vectorStride + 0x1000L
    val prefixOutput: Long = 0x100L

    require(InputCount % (laneWidth * vectorsPerTask) == 0)
  }

  final case class RadixPass(shift: Int, width: Int, selectedPrefix: Int) {
    require(width > 0 && width <= RadixBits)
    require(shift >= 0 && shift + width <= 32)

    val digitMask: Int = (1 << width) - 1
    val higherShift: Int = shift + width
  }

  final case class Program(program: Vector[KernelInst], maxClockHandAge: Int)

  private final case class ClockReg(queue: Int, hand: Int)

  private final class ClockHandsBuilder {
    private val head = Array(0, 0)
    private val instructions = mutable.ArrayBuffer.empty[KernelInst]
    private var observedMaxSourceAge = 0

    private def source(reg: ClockReg): Int = {
      val age = head(reg.queue) - reg.hand
      require(age >= 0 && age < 16,
        s"Clock-Hands source age $age exceeds queue ${reg.queue} at instruction ${instructions.length}")
      observedMaxSourceAge = math.max(observedMaxSourceAge, age)
      reg.queue * 16 + age
    }

    private def write(queue: Int, inst: => KernelInst): ClockReg = {
      require(queue == 0 || queue == 1)
      instructions += inst
      head(queue) += 1
      ClockReg(queue, head(queue))
    }

    def scalarConst(name: String, dst: Int, lut: Int): Unit =
      instructions += KernelInst(name, scalarBitwiseRaw(dst, lut))

    def g2sBroadcast64(name: String, dst: Int, value: BigInt): Unit =
      instructions += KernelInst(name, raw(0x10,
        (BigInt(dst & 7) << 23) | (BigInt(1) << 17)), value)

    def load(name: String, queue: Int, selector: Int, address: Long): ClockReg =
      write(queue, KernelInst(name, raw(0x10,
        (BigInt(queue) << 25) | (BigInt(selector & 3) << 15)), address))

    def g2vBroadcast32(
      name: String,
      queue: Int,
      value: BigInt
    ): ClockReg = write(queue, KernelInst(name, raw(0x10,
      (BigInt(queue) << 25) | (BigInt(5) << 12)), value))

    def sparseLinearLoad(
      name: String,
      queue: Int,
      selector: Int,
      address: Long
    ): ClockReg =
      write(queue, KernelInst(name, raw(0x10,
        (BigInt(queue) << 25) |
          (BigInt(selector & 3) << 15) |
          (BigInt(1) << 12)), address))

    def shift(name: String, queue: Int, value: ClockReg, op: Int, amount: Int): ClockReg =
      write(queue, KernelInst(name, raw(0x20,
        (BigInt(queue) << 25) |
          (BigInt(1) << 20) |
          (BigInt(op & 7) << 17) |
          (BigInt(amount & 0x1f) << 12) |
          (BigInt(source(value)) << 7))))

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

    def compare(
      name: String,
      kind: Int,
      predicate: Int,
      dstScalar: Int,
      left: ClockReg,
      right: ClockReg
    ): Unit = instructions += KernelInst(name, raw(0x23,
      (BigInt(source(right)) << 20) |
        (BigInt(source(left)) << 15) |
        (BigInt(dstScalar & 7) << 12) |
        (BigInt(kind & 3) << 10) |
        (BigInt(predicate & 7) << 7)))

    def shuffleRotateRight(
      name: String,
      queue: Int,
      value: ClockReg,
      amount: Int
    ): ClockReg = write(queue, KernelInst(name, raw(0x1f,
      (BigInt(queue) << 25) |
        (BigInt(source(value)) << 15) |
        (BigInt(2) << 12)), amount))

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

    def sparseAtomicAdd(
      name: String,
      operands: ClockReg,
      offsets: ClockReg,
      maskScalar: Int,
      baseAddress: Long,
      unmasked: Boolean = false
    ): Unit = instructions += KernelInst(name, raw(0x14,
      (if (unmasked) BigInt(1) << 25 else BigInt(0)) |
      (BigInt(source(offsets)) << 20) |
        (BigInt(source(operands)) << 15) |
        (BigInt(maskScalar & 7) << 12)), baseAddress)

    def store(name: String, selector: Int, value: ClockReg, address: Long): Unit =
      instructions += KernelInst(name, raw(0x11,
        (BigInt(selector & 3) << 20) |
          (BigInt(source(value)) << 15)), address)

    def maskedStore(
      name: String,
      value: ClockReg,
      maskScalar: Int,
      address: Long
    ): Unit = instructions += KernelInst(name, raw(0x11,
      (BigInt(1) << 22) |
        (BigInt(source(value)) << 15) |
        (BigInt(maskScalar & 7) << 12)), address)

    def result(): Program = Program(instructions.toVector, observedMaxSourceAge)
  }

  def countProgram(pass: RadixPass, layout: Layout): Program = {
    val builder = new ClockHandsBuilder
    val selectedPrefix = if (pass.higherShift < 32) {
      Some(builder.g2vBroadcast32(
        "config.selected-prefix", queue = 1, pass.selectedPrefix))
    } else {
      None
    }
    val ones = builder.g2vBroadcast32(
      "config.ones", queue = 1, value = 1)

    for (vector <- 0 until layout.vectorsPerTask) {
      val prefix = s"vector.$vector"
      val address = layout.input + vector * layout.vectorStride
      val key = builder.load(
        s"$prefix.key", queue = 0, selector = 0, address = address)
      val byteOffset = if (pass.shift > 2) {
        builder.shift(
          s"$prefix.byte-offset", queue = 0, key,
          op = 3, amount = pass.shift - 2)
      } else if (pass.shift == 2) key else {
        val isolated = builder.shift(
          s"$prefix.isolate", queue = 0,
          key, op = 1, amount = 32 - pass.width)
        builder.shift(
          s"$prefix.byte-offset", queue = 0, isolated,
          op = 3, amount = 32 - pass.width - 2)
      }

      selectedPrefix.foreach { configuredPrefix =>
        val candidatePrefix = if (pass.shift >= 2) {
          builder.shift(
            s"$prefix.candidate-prefix", queue = 0,
            byteOffset, op = 3, amount = pass.width + 2)
        } else {
          builder.shift(
            s"$prefix.candidate-prefix", queue = 0,
            key, op = 3, amount = pass.width)
        }
        builder.compare(
          s"$prefix.candidate-match", kind = 1, predicate = 2, dstScalar = 0,
          candidatePrefix, configuredPrefix)
      }
      builder.sparseAtomicAdd(
        s"$prefix.atomic-add-one", ones, byteOffset,
        maskScalar = 0, baseAddress = 0L, unmasked = selectedPrefix.isEmpty)
    }
    builder.result()
  }

  def prefixSumProgram(layout: Layout, histogramBase: Long = 0L): Program = {
    val builder = new ClockHandsBuilder
    val offsets = Vector(1, 2, 4, 8, 16, 32)
    offsets.zipWithIndex.foreach { case (offset, scalar) =>
      val mask = ((BigInt(1) << layout.laneWidth) - 1) &
        ~((BigInt(1) << offset) - 1)
      builder.g2sBroadcast64(
        s"prefix.mask.$scalar",
        dst = scalar,
        value = mask)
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
    builder.store(
      "prefix.store", selector = 1, value = prefix, address = layout.prefixOutput)
    builder.result()
  }

  def sparseCopyProgram(layout: Layout): Program = {
    val builder = new ClockHandsBuilder
    val counts = builder.sparseLinearLoad(
      "copy.counts", queue = 0, selector = 0, address = 0L)
    builder.store(
      "copy.store", selector = 1, value = counts, address = layout.prefixOutput)
    builder.result()
  }

  def selectProgram(layout: Layout, threshold: BigInt): Program = {
    val builder = new ClockHandsBuilder
    val thresholdVector = builder.g2vBroadcast32(
      "config.threshold", queue = 1, threshold)
    for (vector <- 0 until layout.vectorsPerTask) {
      val prefix = s"vector.$vector"
      val address = vector * layout.vectorStride
      val input = builder.load(
        s"$prefix.input", queue = 0, selector = 0,
        address = address + layout.input)
      builder.compare(
        s"$prefix.greater-or-equal", kind = 2, predicate = 3,
        dstScalar = 6, input, thresholdVector)
      builder.maskedStore(
        s"$prefix.store", input, maskScalar = 6,
        address = address + layout.output)
    }
    builder.result()
  }

  def fp32InputBits: Vector[BigInt] = Vector.tabulate(InputCount) { index =>
    val permutation = (index * 40503 + 17) & 0xffff
    BigInt(0x00800000L + permutation.toLong * 0x7f00L)
  }

  def digit(key: BigInt, pass: RadixPass): Int =
    ((key >> pass.shift) & pass.digitMask).toInt

  private def raw(op6: Int, body: BigInt = 0): BigInt =
    (BigInt(op6 & 0x3f) << 26) | body

  private def scalarBitwiseRaw(dst: Int, lut: Int): BigInt = {
    val func8 = (1 << 2) | ((lut >> 2) & 3)
    val func2 = lut & 3
    raw(0x3e,
      (BigInt(dst & 7) << 23) |
        (BigInt(func8) << 15) |
        (BigInt(func2) << 10))
  }
}
