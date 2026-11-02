package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import FlexVecTestBuilder._

class FlexVecInstructionThroughputSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "FlexVec instructions and basic throughput"

  private val params = sharedVecGroupParams
  private lazy val compiledVecGroup = compileCached(
    sharedVecGroupCacheKey,
    new VecGroup(params, groupId = 0)
  )

  private val quick = sys.env.get("RVTNG_FLEXVEC_QUICK").contains("1")
  private val dim2Size = if (quick) 8 else 32
  private val dim3Size = 1
  private val taskCount = dim2Size * dim3Size
  private val arithmeticIterations = if (quick) 12 else 120
  private val mixedIterations = if (quick) 8 else 60
  private val u32Mask = (BigInt(1) << 32) - 1

  private def built(
    body: (ClockHandsBuilder, ClockReg, ClockReg) => Unit
  ): KernelInst = {
    val builder = new ClockHandsBuilder
    val left = builder.g2vBroadcast32("left", queue = 0, value = 1)
    val right = builder.g2vBroadcast32("right", queue = 1, value = 2)
    body(builder, left, right)
    builder.result().program.last
  }

  it should "decode every supported FlexVec vector instruction class" in {
    simulate(new VecGroupDecoder(params)) { dut =>
      dut.io.inst.poke(0.U.asTypeOf(new VecInst))

      def decode(inst: KernelInst): Unit = {
        dut.io.inst.raw.poke(inst.raw.U)
        dut.io.inst.data.poke(inst.data.U)
      }

      for (op <- 1 to 3) {
        decode(built((b, a, _) => b.shift(s"shift.$op", 0, a, op, amount = 7)))
        dut.io.decoded.aluGroup.expect(VecGroupAluGroup.integer)
        dut.io.decoded.writesVec.expect(true.B)
      }

      for (op <- 0 to 7) {
        decode(built((b, a, _) => b.sfu(s"sfu.$op", 0, op, a)))
        dut.io.decoded.aluGroup.expect(VecGroupAluGroup.sfu)
        dut.io.decoded.aluOp.expect(op.U)
      }
      for (op <- 0 to 1) {
        decode(built((b, a, _) => b.eru(s"eru.$op", 0, op, a)))
        dut.io.decoded.aluGroup.expect(VecGroupAluGroup.eru)
        dut.io.decoded.aluOp.expect(op.U)
      }
      for (op <- 0 to 7; rm <- 0 to 4) {
        decode(built((b, a, _) => b.convert(s"convert.$op.$rm", 0, op, rm, a)))
        dut.io.decoded.aluGroup.expect(VecGroupAluGroup.convert)
        dut.io.decoded.aluOp.expect(op.U)
      }

      val integerFunctions = (0x00 to 0x0b) ++ (0x10 to 0x1f)
      integerFunctions.foreach { func8 =>
        decode(built((b, a, c) => b.intBinary(s"int.$func8", 0, func8, a, c)))
        val expectedGroup =
          if (func8 == 0x06 || func8 == 0x07) VecGroupAluGroup.multiply
          else if (func8 >= 0x08 && func8 <= 0x0b) VecGroupAluGroup.muxMinMaxCompare
          else VecGroupAluGroup.integer
        dut.io.decoded.aluGroup.expect(expectedGroup)
        dut.io.decoded.writesVec.expect(true.B)
      }

      Seq(0, 1, 2, 4, 5).foreach { func5 =>
        decode(built((b, a, c) => b.fpBinary(s"fp.$func5", func5, 0, a, c)))
        val expectedGroup = func5 match {
          case 0 | 1 => VecGroupAluGroup.fpAddSub
          case 2 => VecGroupAluGroup.multiply
          case _ => VecGroupAluGroup.muxMinMaxCompare
        }
        dut.io.decoded.aluGroup.expect(expectedGroup)
        dut.io.decoded.writesVec.expect(true.B)
      }

      decode(built((b, a, c) => b.mux("mux", 0, a, c, maskScalar = 0)))
      dut.io.decoded.aluGroup.expect(VecGroupAluGroup.muxMinMaxCompare)
      dut.io.decoded.writesVec.expect(true.B)
      for (kind <- Seq(1, 2)) {
        decode(built((b, a, c) =>
          b.compare(s"compare.$kind", kind, predicate = 7, dstScalar = 0, a, c)))
        dut.io.decoded.aluGroup.expect(VecGroupAluGroup.muxMinMaxCompare)
        dut.io.decoded.writesScalar.expect(true.B)
      }

      for (op <- 0 to 7) {
        decode(built((b, a, _) => b.shuffle(s"shuffle.$op", 0, a, op, data = 1)))
        dut.io.decoded.unit.expect(VecGroupIssueUnit.shuffle)
        dut.io.decoded.writesVec.expect(true.B)
      }

      for (subfunc <- 0 to 7) {
        decode(KernelInst(s"load.$subfunc",
          raw(0x10, (BigInt(subfunc) << 12))))
        dut.io.decoded.writesVec.expect((subfunc < 6).B)
        dut.io.decoded.writesScalar.expect((subfunc >= 6).B)
      }
      Seq(1, 3, 5, 7, 9, 10).foreach { maskedKind =>
        decode(KernelInst(s"masked.load.$maskedKind",
          raw(0x10, (BigInt(maskedKind) << 20) | (BigInt(1) << 15))))
        dut.io.decoded.unit.expect(
          (if (maskedKind == 9 || maskedKind == 10) {
            VecGroupIssueUnit.shuffle
          } else {
            VecGroupIssueUnit.lsu
          }))
        dut.io.decoded.writesVec.expect(true.B)
      }
      for (subfunc <- 0 to 3) {
        decode(KernelInst(s"store.$subfunc", raw(0x11, BigInt(subfunc) << 12)))
        dut.io.decoded.unit.expect(VecGroupIssueUnit.lsu)
        dut.io.decoded.writesVec.expect(false.B)
      }
      for (maskedKind <- Seq(1, 2)) {
        decode(KernelInst(s"masked.store.$maskedKind",
          raw(0x11, BigInt(maskedKind) << 22)))
        dut.io.decoded.unit.expect(VecGroupIssueUnit.lsu)
      }

      for (op6 <- 0x12 to 0x17) {
        decode(KernelInst(s"sparse.indexed.$op6", raw(op6)))
        dut.io.decoded.unit.expect(VecGroupIssueUnit.lsu)
        dut.io.decoded.subOp.expect(VecGroupSubOp.lsuSparseIndexed)
      }
      for (op6 <- Seq(0x18, 0x19); function <- 0 to 3) {
        decode(KernelInst(s"sparse.dynamic.$op6.$function",
          raw(op6, BigInt(function) << 10)))
        dut.io.decoded.unit.expect(VecGroupIssueUnit.lsu)
        dut.io.decoded.subOp.expect(VecGroupSubOp.lsuSparseDyn)
      }

      decode(KernelInst("scalar", raw(0x3e)))
      dut.io.decoded.isScalar.expect(true.B)
      dut.io.decoded.isScalarBranch.expect(false.B)
      decode(KernelInst("scalar.branch", raw(0x3f)))
      dut.io.decoded.isScalar.expect(true.B)
      dut.io.decoded.isScalarBranch.expect(true.B)

      val dynamicBuilder = new ClockHandsBuilder
      var accumulator = dynamicBuilder.g2vBroadcast32("zero", queue = 0, value = 0)
      dynamicBuilder.dynamicLoop(iterations = 3) {
        accumulator = dynamicBuilder.intBinary(
          "accumulate", queue = 0, func8 = 0x04, accumulator, accumulator)
      }
      val dynamicKernel = dynamicBuilder.result()
      assert(dynamicKernel.length == 7)
      assert(dynamicKernel.expectedInstructions == 13)
      decode(dynamicKernel.program.last)
      dut.io.decoded.isScalarBranch.expect(true.B)
    }
  }

  private final case class PeakOperator(
    name: String,
    func5: Int,
    input: Float,
    expected: Float,
    minimumOpsPerCycle: Double
  )

  private object ArithmeticWorkload {
    val input: Long = 0x000L
    val output: Long = 0x100L
    val taskStride: Long = 0x200L

    def kernel(operator: PeakOperator): KernelProgram = {
      val builder = new ClockHandsBuilder
      var last = Option.empty[ClockReg]
      if (operator.func5 == 2) {
        val initial = builder.load("input", queue = 0, selector = 0, input)
        var value = initial
        builder.loop(arithmeticIterations / 4) {
          for (iteration <- 0 until 4) {
            value = builder.fpBinary(
              s"${operator.name}.$iteration", operator.func5, queue = 0, value, value)
          }
          last = Some(value)
        }
      } else {
        val sources = Vector.tabulate(params.subRegBankCount) { copy =>
          builder.load(s"input.$copy", queue = 1, selector = 0, input)
        }.reverse
        builder.loop(arithmeticIterations / sources.length) {
          sources.zipWithIndex.foreach { case (source, iteration) =>
            last = Some(builder.fpBinary(
              s"${operator.name}.$iteration", operator.func5, queue = 0, source, source))
          }
        }
      }
      builder.store("output", selector = 1, last.get, output)
      builder.result()
    }

    def initialize(memory: UramModel, task: Int, operator: PeakOperator): Unit =
      memory.writeVector(task * taskStride + input,
        Vector.fill(params.laneWidth)(floatBits(operator.input)))

    def check(memory: UramModel, task: Int, operator: PeakOperator): Unit =
      checkNear(
        memory.readVector(task * taskStride + output),
        Vector.fill(params.laneWidth)(operator.expected.toDouble),
        absTolerance = 0.0,
        relTolerance = 0.0,
        clue = s"FP ${operator.name} task $task")
  }

  private object MixedAddWorkload {
    val input: Long = 0x000L
    val intOutput: Long = 0x100L
    val fpOutput: Long = 0x200L
    val taskStride: Long = 0x300L
    val inputBits: BigInt = floatBits(1.0f)
    val intExpected: BigInt = (inputBits * 2) & u32Mask

    val kernel: KernelProgram = {
      val builder = new ClockHandsBuilder
      val sources = Vector.tabulate(params.subRegBankCount) { copy =>
        builder.load(s"input.$copy", queue = 1, selector = 0, input)
      }.reverse
      var lastInt = sources.head
      builder.loop(mixedIterations / 2) {
        for (iteration <- 0 until 2) {
          val fpSource = sources(2 * iteration)
          val intSource = sources(2 * iteration + 1)
          builder.fpBinary(s"fp.add.$iteration", func5 = 0, queue = 0, fpSource, fpSource)
          lastInt = builder.intBinary(
            s"int.add.$iteration", queue = 0, func8 = 0x04, intSource, intSource)
        }
      }
      builder.store("int.output", selector = 1, lastInt, intOutput)
      val fpCheck = builder.fpBinary(
        "fp.add.check", func5 = 0, queue = 0, sources.head, sources.head)
      builder.store("fp.output", selector = 2, fpCheck, fpOutput)
      builder.result()
    }

    def initialize(memory: UramModel, task: Int): Unit =
      memory.writeVector(task * taskStride + input,
        Vector.fill(params.laneWidth)(inputBits))

    def check(memory: UramModel, task: Int): Unit = {
      checkNear(memory.readVector(task * taskStride + fpOutput),
        Vector.fill(params.laneWidth)(2.0), 0.0, 0.0, s"mixed FP task $task")
      memory.readVector(task * taskStride + intOutput).zipWithIndex.foreach {
        case (actual, lane) =>
          assert(actual == intExpected,
            s"mixed Int task $task lane $lane: got 0x${actual.toString(16)}")
      }
    }
  }

  private object SparseCopyWorkload {
    val vectorsPerTask = 16
    val vectorBytes: Long = params.laneWidth * 4L
    val outputBase: Long = 0x100000L

    val kernel: KernelProgram = {
      val builder = new ClockHandsBuilder
      builder.loop(vectorsPerTask) {
        val value = builder.sparseLinearLoad("sparse.load", queue = 0, selector = 0, 0L)
        builder.store("uram.store", selector = 1, value, 0L)
      }
      builder.result()
    }
  }

  private def tasks(stride: Long): Vector[Task] =
    (for {
      d3 <- 0 until dim3Size
      d2 <- 0 until dim2Size
    } yield {
      val task = d3 * dim2Size + d2
      Task(task * stride, task % params.maxInflightBlock, d2, d3)
    }).toVector

  private val peakOperators = Seq(
    PeakOperator("add", 0, 1.0f, 2.0f, 30.0),
    PeakOperator("sub", 1, 1.0f, 0.0f, 30.0),
    PeakOperator("mul", 2, 1.0f, 1.0f, 30.0))

  private def runPeakOperator(dut: VecGroup, operator: PeakOperator): Unit =
    withClue(s"FP ${operator.name}: ") {
      val kernel = ArithmeticWorkload.kernel(operator)
      val memory = new UramModel(params)
      for (task <- 0 until taskCount)
        ArithmeticWorkload.initialize(memory, task, operator)
      val result = runWorkload(
        dut, params, kernel, tasks(ArithmeticWorkload.taskStride), memory)
      for (task <- 0 until taskCount)
        ArithmeticWorkload.check(memory, task, operator)

      val scalarOps = taskCount.toLong * arithmeticIterations * params.laneWidth
      val opsPerCycle = scalarOps.toDouble / result.totalCycles
      val peak = params.laneWidth.toDouble /
        (if (operator.func5 == 2) params.multiplyRatio else params.fpAddSubRatio)
      println(f"[FlexVec FP] ${operator.name} kernelInsts=${kernel.length} " +
        f"cycles=${result.totalCycles} ops/cycle=$opsPerCycle%.3f peak=$peak%.1f")
      assert(kernel.length <= 9, s"${operator.name} kernel was unexpectedly unrolled")
      if (!quick) assert(opsPerCycle >= operator.minimumOpsPerCycle)
      assert(opsPerCycle <= peak)
    }

  private def runMixedAlu(dut: VecGroup): Unit =
    withClue("mixed FP and integer add: ") {
        val memory = new UramModel(params)
        for (task <- 0 until taskCount) MixedAddWorkload.initialize(memory, task)
        val result = runWorkload(
          dut, params, MixedAddWorkload.kernel, tasks(MixedAddWorkload.taskStride), memory)
        for (task <- 0 until taskCount) MixedAddWorkload.check(memory, task)
        val opsPerKind = taskCount.toLong * mixedIterations * params.laneWidth
        val opsPerCycle = opsPerKind.toDouble / result.totalCycles
        println(f"[FlexVec mixed] kernelInsts=${MixedAddWorkload.kernel.length} " +
          f"cycles=${result.totalCycles} ops/cycle/kind=$opsPerCycle%.3f")
        assert(MixedAddWorkload.kernel.length <= 12)
        if (!quick) assert(opsPerCycle >= 20.0)
    }

  private def runSparseCopy(dut: VecGroup): Unit =
    withClue("structured SparseMem to URAM copy: ") {
        val memory = new UramModel(params)
        val sparseMemory = new SparseMemModel(params)
        val sparseTaskCount = 2
        val sparseTasks = Vector.tabulate(sparseTaskCount) { task =>
          val inputBase = task * SparseCopyWorkload.vectorsPerTask * SparseCopyWorkload.vectorBytes
          val outputBase = SparseCopyWorkload.outputBase + inputBase
          for (vector <- 0 until SparseCopyWorkload.vectorsPerTask) {
            val values = Vector.tabulate(params.laneWidth) { lane =>
              BigInt((task << 20) | (vector << 10) | lane)
            }
            sparseMemory.writeVector(inputBase + vector * SparseCopyWorkload.vectorBytes, values)
          }
          Task(
            base = 0L,
            slotId = task % params.maxInflightBlock,
            d2 = task,
            d3 = 0,
            vBases = Vector(inputBase, outputBase, 0L, 0L),
            vDim0Strides = Vector(
              SparseCopyWorkload.vectorBytes,
              SparseCopyWorkload.vectorBytes,
              0L,
              0L))
        }
        val result = runWorkload(
          dut,
          params,
          SparseCopyWorkload.kernel,
          sparseTasks,
          memory,
          sparseMemory = Some(sparseMemory),
          maxCycles = 50000)
        assert(SparseCopyWorkload.kernel.length == 2)
        assert(result.sparseRequests ==
          sparseTaskCount * SparseCopyWorkload.vectorsPerTask * params.sparseBeatCount)
        assert(result.uramWriteRequests ==
          sparseTaskCount * SparseCopyWorkload.vectorsPerTask * params.lsuBeatCount)
        sparseTasks.foreach { task =>
          for (vector <- 0 until SparseCopyWorkload.vectorsPerTask) {
            val expected = Vector.tabulate(params.laneWidth) { lane =>
              BigInt((task.d2 << 20) | (vector << 10) | lane)
            }
            val outputBase = task.vBases(1) + vector * SparseCopyWorkload.vectorBytes
            assert(memory.readVector(outputBase) == expected,
              s"SparseMem structured copy task ${task.d2} vector $vector mismatch")
          }
        }
    }

  it should "sustain FP, mixed-ALU, and SparseMem traffic with compact kernels" in {
    val scenarios: Seq[(String, VecGroup => Unit)] =
      peakOperators.map { operator =>
        s"fp-${operator.name}" -> ((dut: VecGroup) => runPeakOperator(dut, operator))
      } ++ Seq(
        "mixed-alu" -> ((dut: VecGroup) => runMixedAlu(dut)),
        "sparse-copy" -> ((dut: VecGroup) => runSparseCopy(dut))
      )
    compiledVecGroup.runParallel(scenarios: _*)
  }
}
