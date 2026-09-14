package rvtng.flexvec

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

class VecALUSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "VecALU"

  private val params = VecParams(
    aluGroupCount = 7,
    maxThreadCount = 8,
    subRegLaneWidth = 16,
    vecRegCount = 32
  )

  private val laneCount = params.subRegLaneWidth
  private val u32Mask = (BigInt(1) << 32) - 1
  private val addrMask = (1 << (params.log2MaxThreadCount + params.log2VecRegCount)) - 1

  private val groupLatency = FlexVecTiming.aluResultLatencies(params)

  private val groupIssueGap = Map(
    FlexVecALUGroup.MuxMinMaxCompareId -> params.muxMinMaxRatio,
    FlexVecALUGroup.FPAddSubId         -> params.fpAddSubRatio,
    FlexVecALUGroup.MultiplyId         -> params.multiplyRatio,
    FlexVecALUGroup.IntegerId          -> params.integerRatio,
    FlexVecALUGroup.SFUId              -> params.sfuRatio,
    FlexVecALUGroup.ConvertId          -> params.convertRatio,
    FlexVecALUGroup.ERUId              -> params.eruRatio
  )

  private case class Request(
    group: Int,
    op: Int,
    a: Vector[BigInt],
    b: Vector[BigInt] = Vector.fill(16)(BigInt(0)),
    imm: Int = 0,
    rm: Int = 0,
    scalarMask: BigInt = 0,
    dstAddr: Int = 0
  )

  private sealed trait ExpectedValue
  private case class Exact(data: Vector[BigInt]) extends ExpectedValue
  private case class Packed(data: Vector[BigInt]) extends ExpectedValue
  private case class Approx(data: Vector[Double], absTolerance: Double, relTolerance: Double)
      extends ExpectedValue

  private case class ExpectedWrite(group: Int, addr: Int, value: ExpectedValue, label: String)
  private case class ExpectedScalar(mask: BigInt, label: String)

  private def u32(value: BigInt): BigInt = value & u32Mask

  private def signed32(value: BigInt): BigInt = {
    val x = u32(value)
    if (x.testBit(31)) x - (BigInt(1) << 32) else x
  }

  private def signed24(value: BigInt): BigInt = {
    val x = value & ((BigInt(1) << 24) - 1)
    if (x.testBit(23)) x - (BigInt(1) << 24) else x
  }

  private def unsigned24(value: BigInt): BigInt =
    value & ((BigInt(1) << 24) - 1)

  private def floatBits(value: Float): BigInt =
    BigInt(java.lang.Float.floatToRawIntBits(value)) & u32Mask

  private def arithmeticFloatBits(value: Float): BigInt =
    if (value.isNaN) BigInt("7fc00000", 16) else floatBits(value)

  private def bitsFloat(value: BigInt): Float =
    java.lang.Float.intBitsToFloat(u32(value).toInt)

  private def vector(values: BigInt*): Vector[BigInt] =
    Vector.tabulate(laneCount)(lane => u32(values(lane % values.length)))

  private def floatVector(values: Float*): Vector[BigInt] =
    vector(values.map(floatBits): _*)

  private def lanePattern(tag: Int): Vector[BigInt] =
    Vector.tabulate(laneCount)(lane => u32((BigInt(tag) << 16) | lane))

  private def rotateLeft32(value: BigInt, amount: Int): BigInt = {
    val shamt = amount & 31
    val x = u32(value)
    if (shamt == 0) x else u32((x << shamt) | (x >> (32 - shamt)))
  }

  private def roundingIncrement(
    truncated: BigInt,
    remainder: BigInt,
    halfway: BigInt,
    sign: Boolean,
    rm: Int
  ): Boolean = {
    val inexact = remainder != 0
    rm match {
      case 0 => remainder > halfway || (remainder == halfway && truncated.testBit(0))
      case 1 => false
      case 2 => sign && inexact
      case 3 => !sign && inexact
      case 4 => remainder >= halfway
      case _ => false
    }
  }

  private def fp32ToBf16(bits: BigInt, rm: Int): BigInt = {
    val x = u32(bits)
    val upper = x >> 16
    val lower = x & 0xffff
    val isNaN = ((x >> 23) & 0xff) == 0xff && (x & 0x7fffff) != 0
    if (isNaN) (upper | 0x40) & 0xffff
    else {
      val increment = roundingIncrement(upper, lower, 0x8000, x.testBit(31), rm)
      (upper + (if (increment) 1 else 0)) & 0xffff
    }
  }

  private def fp32ToFp16(bits: BigInt, rm: Int): BigInt = {
    val x = u32(bits)
    val sign = (x >> 16) & 0x8000
    val negative = x.testBit(31)
    val exp = ((x >> 23) & 0xff).toInt
    val frac = x & 0x7fffff

    def overflow: BigInt = {
      val toInfinity = rm match {
        case 0 | 4 => true
        case 2     => negative
        case 3     => !negative
        case _     => false
      }
      sign | (if (toInfinity) BigInt(0x7c00) else BigInt(0x7bff))
    }

    if (exp == 0xff) {
      if (frac == 0) sign | 0x7c00
      else sign | 0x7c00 | ((frac >> 13) | 0x200)
    } else if (exp == 0) {
      if (frac == 0) sign
      else {
        val increment = (rm == 2 && negative) || (rm == 3 && !negative)
        sign | (if (increment) BigInt(1) else BigInt(0))
      }
    } else {
      val targetExp = exp - 127 + 15
      if (targetExp > 30) {
        overflow
      } else if (targetExp <= 0) {
        val significand = (BigInt(1) << 23) | frac
        val shift = 14 - targetExp
        val truncated = if (shift >= 64) BigInt(0) else significand >> shift
        val remainder = significand - (truncated << shift)
        val halfway = BigInt(1) << (shift - 1)
        val rounded = truncated +
          (if (roundingIncrement(truncated, remainder, halfway, negative, rm)) 1 else 0)
        sign | rounded
      } else {
        val truncated = frac >> 13
        val remainder = frac & 0x1fff
        val rounded = truncated +
          (if (roundingIncrement(truncated, remainder, 0x1000, negative, rm)) 1 else 0)
        val combined = (BigInt(targetExp) << 10) + rounded
        if (combined >= 0x7c00) overflow else sign | combined
      }
    }
  }

  private def fp16ToFp32(bits: BigInt): BigInt = {
    val x = bits & 0xffff
    val sign = (x & 0x8000) << 16
    val exp = ((x >> 10) & 0x1f).toInt
    val frac = x & 0x3ff
    if (exp == 0) {
      if (frac == 0) sign
      else {
        val top = frac.bitLength - 1
        val fpExp = top - 24 + 127
        val fpFrac = (frac - (BigInt(1) << top)) << (23 - top)
        sign | (BigInt(fpExp) << 23) | fpFrac
      }
    } else if (exp == 0x1f) {
      sign | 0x7f800000L | (frac << 13) | (if (frac != 0) BigInt(0x400000) else BigInt(0))
    } else {
      sign | (BigInt(exp - 15 + 127) << 23) | (frac << 13)
    }
  }

  private def s32ToFp32(bits: BigInt, rm: Int): BigInt = {
    val exact = signed32(bits).toDouble
    val rne = exact.toFloat
    if (rne.toDouble == exact) {
      floatBits(rne)
    } else {
      val (lower, upper) =
        if (rne.toDouble < exact) (rne, java.lang.Math.nextUp(rne))
        else (java.lang.Math.nextDown(rne), rne)
      val rounded = rm match {
        case 0 => rne
        case 1 => if (exact < 0) upper else lower
        case 2 => lower
        case 3 => upper
        case 4 =>
          val lowerDistance = exact - lower.toDouble
          val upperDistance = upper.toDouble - exact
          if (lowerDistance < upperDistance) lower
          else if (upperDistance < lowerDistance) upper
          else if (exact < 0) lower else upper
        case _ => rne
      }
      floatBits(rounded)
    }
  }

  private def packHalves(values: Vector[BigInt]): Vector[BigInt] =
    Vector.tabulate(values.length) { lane =>
      if ((lane & 1) == 0) (values(lane) & 0xffff) | ((values(lane + 1) & 0xffff) << 16)
      else BigInt(0)
    }

  private def packedHalf(words: Vector[BigInt], lane: Int): BigInt = {
    val word = words(lane & ~1)
    if ((lane & 1) == 0) word & 0xffff else (word >> 16) & 0xffff
  }

  private def fp32ToS32(bits: BigInt, rm: Int): BigInt = {
    val x = u32(bits)
    val exp = (x >> 23) & 0xff
    val frac = x & 0x7fffff
    if (exp == 0xff) {
      if (frac != 0 || !x.testBit(31)) BigInt(0x7fffffffL) else BigInt(0x80000000L)
    } else {
      val value = bitsFloat(x).toDouble
      val rounded = rm match {
        case 0 => math.rint(value)
        case 1 => if (value < 0) math.ceil(value) else math.floor(value)
        case 2 => math.floor(value)
        case 3 => math.ceil(value)
        case 4 => if (value < 0) math.ceil(value - 0.5) else math.floor(value + 0.5)
        case _ => math.rint(value)
      }
      val clipped = math.max(Int.MinValue.toDouble, math.min(Int.MaxValue.toDouble, rounded))
      u32(BigInt(clipped.toLong))
    }
  }

  private def bitwiseLut(a: BigInt, b: BigInt, lut: Int): BigInt = {
    var out = BigInt(0)
    for (bit <- 0 until 32) {
      val index = (if (u32(a).testBit(bit)) 2 else 0) | (if (u32(b).testBit(bit)) 1 else 0)
      if (((lut >> index) & 1) != 0) out |= BigInt(1) << bit
    }
    u32(out)
  }

  private def relationMask(a: Vector[BigInt], b: Vector[BigInt], isFloat: Boolean, imm: Int): BigInt = {
    a.zip(b).zipWithIndex.foldLeft(BigInt(0)) { case (mask, ((av, bv), lane)) =>
      val (less, equal, greater) =
        if (isFloat) {
          val af = bitsFloat(av)
          val bf = bitsFloat(bv)
          (!af.isNaN && !bf.isNaN && af < bf,
           !af.isNaN && !bf.isNaN && af == bf,
           !af.isNaN && !bf.isNaN && af > bf)
        } else {
          (signed32(av) < signed32(bv), signed32(av) == signed32(bv), signed32(av) > signed32(bv))
        }
      val selected =
        (((imm >> 2) & 1) != 0 && less) ||
        (((imm >> 1) & 1) != 0 && equal) ||
        ((imm & 1) != 0 && greater)
      if (selected) mask | (BigInt(1) << lane) else mask
    }
  }

  private def expectedFor(request: Request): Either[ExpectedScalar, ExpectedWrite] = {
    val result: ExpectedValue = request.group match {
      case FlexVecALUGroup.MuxMinMaxCompareId =>
        request.op match {
          case 0 =>
            Exact(Vector.tabulate(laneCount) { lane =>
              if (request.scalarMask.testBit(lane)) request.b(lane) else request.a(lane)
            })
          case 3 | 4 | 5 =>
            val isFloat = request.op == 4
            val isUnsigned = request.op == 5
            val wantMax = if (isFloat) (request.imm & 1) == 0 else (request.imm & 1) != 0
            Exact(Vector.tabulate(laneCount) { lane =>
              val selectA = if (isFloat) {
                val af = bitsFloat(request.a(lane))
                val bf = bitsFloat(request.b(lane))
                if (wantMax) af > bf else af < bf
              } else if (isUnsigned) {
                if (wantMax) u32(request.a(lane)) > u32(request.b(lane))
                else u32(request.a(lane)) < u32(request.b(lane))
              } else if (wantMax) {
                signed32(request.a(lane)) > signed32(request.b(lane))
              } else {
                signed32(request.a(lane)) < signed32(request.b(lane))
              }
              if (selectA) request.a(lane) else request.b(lane)
            })
          case other => throw new IllegalArgumentException(s"group0 op $other is scalar-only")
        }

      case FlexVecALUGroup.FPAddSubId =>
        Exact(request.a.zip(request.b).map { case (a, b) =>
          val out = if (request.op == 0) bitsFloat(a) + bitsFloat(b) else bitsFloat(a) - bitsFloat(b)
          arithmeticFloatBits(out)
        })

      case FlexVecALUGroup.MultiplyId =>
        if (request.op == 0) {
          Exact(request.a.zip(request.b).map { case (a, b) => arithmeticFloatBits(bitsFloat(a) * bitsFloat(b)) })
        } else if (request.op == 1) {
          Exact(request.a.zip(request.b).map { case (a, b) => u32(unsigned24(a) * unsigned24(b)) })
        } else {
          Exact(request.a.zip(request.b).map { case (a, b) => u32(signed24(a) * signed24(b)) })
        }

      case FlexVecALUGroup.IntegerId =>
        Exact(request.a.zip(request.b).map { case (a, b) =>
          val vvShamt = (b & 31).toInt
          request.op match {
            case 0 => rotateLeft32(a, vvShamt)
            case 1 => u32(a << vvShamt)
            case 2 => u32(signed32(a) >> vvShamt)
            case 3 => u32(a >> vvShamt)
            case 4 => u32(a + b)
            case 5 => u32(a - b)
            case 6 => bitwiseLut(a, b, request.imm & 0xf)
            case 7 => u32(a << (request.imm & 31))
            case 8 => u32(signed32(a) >> (request.imm & 31))
            case 9 => u32(a >> (request.imm & 31))
          }
        })

      case FlexVecALUGroup.SFUId =>
        Approx(request.a.map { bits =>
          val x = bitsFloat(bits).toDouble
          request.op match {
            case 0 => math.log(x) / math.log(2.0)
            case 1 => math.pow(2.0, x)
            case 2 => math.sin(x)
            case 3 => math.cos(x)
            case 4 => 1.0 / math.sqrt(x)
            case 5 => 1.0 / x
            case 6 => math.tanh(x)
            case 7 => math.sqrt(x)
          }
        }, absTolerance = 0.08, relTolerance = 0.08)

      case FlexVecALUGroup.ConvertId =>
        request.op match {
          case 0 => Exact(request.a.map(a => s32ToFp32(a, request.rm)))
          case 1 => Exact(request.a.map(a => fp32ToS32(a, request.rm)))
          case 2 => Exact(request.a.indices.map(lane => fp16ToFp32(packedHalf(request.a, lane))).toVector)
          case 3 => Exact(request.a.indices.map(lane => u32(packedHalf(request.a, lane) << 16)).toVector)
          case 4 => Packed(packHalves(request.a.map(a => fp32ToFp16(a, request.rm))))
          case 5 => Packed(packHalves(request.a.map(a => fp32ToBf16(a, request.rm))))
        }

      case FlexVecALUGroup.ERUId =>
        val expected = request.a.map { bits =>
          val x = bitsFloat(bits).toDouble
          request.op match {
            case 0 => math.pow(2.0, x)
            case 1 => 1.0 / x
          }
        }
        if (request.op == 0) Approx(expected, absTolerance = 0.08, relTolerance = 0.07)
        else Approx(expected, absTolerance = 0.01, relTolerance = 0.01)
    }
    Right(ExpectedWrite(request.group, request.dstAddr & addrMask, result,
      s"group=${request.group} op=${request.op}"))
  }

  private def expectedScalar(request: Request): ExpectedScalar = {
    val isFloat = request.op == 2
    ExpectedScalar(relationMask(request.a, request.b, isFloat, request.imm),
      s"compare op=${request.op} imm=${request.imm}")
  }

  private def clearRequest(dut: VecALU): Unit = {
    dut.io.req.valid.poke(false.B)
    dut.io.req.bits.cmd.group.poke(0.U)
    dut.io.req.bits.cmd.groupOp.poke(0.U)
    dut.io.req.bits.cmd.rm.poke(0.U)
    dut.io.req.bits.cmd.imm.poke(0.U)
    dut.io.req.bits.cmd.dstAddr.poke(0.U)
    dut.io.req.bits.scalarMask.poke(0.U)
    for (lane <- 0 until laneCount) {
      dut.io.req.bits.vrs1Data(lane).poke(0.U)
      dut.io.req.bits.vrs2Data(lane).poke(0.U)
    }
  }

  private def driveRequest(dut: VecALU, request: Request): Unit = {
    dut.io.req.valid.poke(true.B)
    dut.io.req.bits.cmd.group.poke(request.group.U)
    dut.io.req.bits.cmd.groupOp.poke(request.op.U)
    dut.io.req.bits.cmd.rm.poke(request.rm.U)
    dut.io.req.bits.cmd.imm.poke(request.imm.U)
    dut.io.req.bits.cmd.dstAddr.poke((request.dstAddr & addrMask).U)
    dut.io.req.bits.scalarMask.poke(request.scalarMask.U)
    for (lane <- 0 until laneCount) {
      dut.io.req.bits.vrs1Data(lane).poke(u32(request.a(lane)).U)
      dut.io.req.bits.vrs2Data(lane).poke(u32(request.b(lane)).U)
    }
  }

  private def checkExact(actual: Vec[UInt], expected: Vector[BigInt], label: String): Unit = {
    expected.zipWithIndex.foreach { case (exp, lane) =>
      val got = actual(lane).peek().litValue
      assert(got == u32(exp), s"$label lane $lane: got=0x${got.toString(16)} expected=0x${u32(exp).toString(16)}")
    }
  }

  private def checkPacked(actual: Vec[UInt], expected: Vector[BigInt], label: String): Unit = {
    expected.indices.filter(lane => (lane & 1) == 0).foreach { lane =>
      val got = actual(lane).peek().litValue
      assert(got == u32(expected(lane)), s"$label lane $lane: got=0x${got.toString(16)} expected=0x${u32(expected(lane)).toString(16)}")
    }
  }

  private def checkApprox(
    actual: Vec[UInt],
    expected: Vector[Double],
    absTolerance: Double,
    relTolerance: Double,
    label: String
  ): Unit = {
    expected.zipWithIndex.foreach { case (exp, lane) =>
      val bits = actual(lane).peek().litValue
      val got = bitsFloat(bits).toDouble
      val tolerance = math.max(absTolerance, math.abs(exp) * relTolerance)
      assert(!got.isNaN && math.abs(got - exp) <= tolerance,
        s"$label lane $lane: got=$got expected=$exp tolerance=$tolerance bits=0x${bits.toString(16)}")
    }
  }

  it should "verify directed operations, mixed groups, bubbles, address alignment, special values, and sustained load" in {
    simulate(new VecALU(params)) { dut =>
      val writesByCycle = mutable.Map.empty[Long, mutable.ArrayBuffer[ExpectedWrite]]
      val scalarsByCycle = mutable.Map.empty[Long, ExpectedScalar]
      val coverage = mutable.Map.empty[(Int, Int), Int].withDefaultValue(0)
      var cycle = 0L

      def schedule(request: Request): Unit = {
        if (request.group == FlexVecALUGroup.MuxMinMaxCompareId && (request.op == 1 || request.op == 2)) {
          scalarsByCycle(cycle + groupLatency(request.group)) = expectedScalar(request)
        } else {
          val write = expectedFor(request).toOption.get
          writesByCycle.getOrElseUpdate(cycle + groupLatency(request.group), mutable.ArrayBuffer.empty) += write
        }
        coverage((request.group, request.op)) += 1
      }

      def checkOutputs(): Unit = {
        val expectedWrites = writesByCycle.remove(cycle).getOrElse(mutable.ArrayBuffer.empty)
        val byGroup = expectedWrites.map(write => write.group -> write).toMap
        for (group <- 0 until params.aluGroupCount) {
          val valid = dut.io.writeData(group).valid.peek().litToBoolean
          byGroup.get(group) match {
            case Some(expected) =>
              assert(valid, s"cycle $cycle: missing ${expected.label} response on group $group")
              val addr = dut.io.writeData(group).bits.addr.peek().litValue
              assert(addr == expected.addr, s"cycle $cycle group $group: addr=$addr expected=${expected.addr}")
              expected.value match {
                case Exact(data) => checkExact(dut.io.writeData(group).bits.data, data, s"cycle $cycle ${expected.label}")
                case Packed(data) => checkPacked(dut.io.writeData(group).bits.data, data, s"cycle $cycle ${expected.label}")
                case Approx(data, absTol, relTol) =>
                  checkApprox(dut.io.writeData(group).bits.data, data, absTol, relTol, s"cycle $cycle ${expected.label}")
              }
            case None =>
              assert(!valid, s"cycle $cycle: unexpected response on group $group")
          }
        }

        scalarsByCycle.remove(cycle) match {
          case Some(expected) =>
            assert(dut.io.scalarResult.valid.peek().litToBoolean, s"cycle $cycle: missing ${expected.label}")
            val got = dut.io.scalarResult.bits.peek().litValue
            assert(got == expected.mask, s"cycle $cycle ${expected.label}: got=0x${got.toString(16)} expected=0x${expected.mask.toString(16)}")
          case None =>
            assert(!dut.io.scalarResult.valid.peek().litToBoolean, s"cycle $cycle: unexpected scalar result")
        }
      }

      def tick(request: Option[Request] = None): Unit = {
        request match {
          case Some(req) => driveRequest(dut, req); schedule(req)
          case None      => clearRequest(dut)
        }
        dut.clock.step()
        cycle += 1
        checkOutputs()
      }

      def drain(): Unit = {
        var guard = 0
        while (writesByCycle.nonEmpty || scalarsByCycle.nonEmpty) {
          tick()
          guard += 1
          assert(guard < 64, "timed out draining VecALU pipelines")
        }
      }

      clearRequest(dut)
      dut.reset.poke(true.B)
      dut.clock.step(3)
      dut.reset.poke(false.B)
      checkOutputs()

      // ------------------------------------------------------------------
      // Part 1: Directed coverage of every implemented operation in each group.
      // ------------------------------------------------------------------
      val intA = vector(0, 1, 0xffffffffL, 0x80000000L, 0x7fffffffL, 0x12345678L)
      val intB = vector(1, 2, 1, 0xffffffffL, 0x10, 0x87654321L)
      val fpA = floatVector(-3.5f, -1.0f, -0.0f, 0.5f, 1.0f, 2.25f, 8.0f, 16.0f)
      val fpB = floatVector(2.0f, -2.0f, 0.0f, 1.5f, 3.0f, -4.0f, 0.5f, 2.0f)
      var nextAddr = 1

      def directed(req: Request): Unit = {
        tick(Some(req.copy(dstAddr = nextAddr)))
        nextAddr = (nextAddr + 17) & addrMask
        drain()
      }

      directed(Request(0, 0, lanePattern(0x11), lanePattern(0x22), scalarMask = BigInt("a55a", 16)))
      for (op <- Seq(1, 2); imm <- Seq(4, 2, 1, 7)) directed(Request(0, op, if (op == 1) intA else fpA, if (op == 1) intB else fpB, imm = imm))
      directed(Request(0, 3, intA, intB, imm = 0))
      directed(Request(0, 3, intA, intB, imm = 1))
      directed(Request(0, 4, fpA, fpB, imm = 0))
      directed(Request(0, 4, fpA, fpB, imm = 1))
      directed(Request(0, 5, intA, intB, imm = 0))
      directed(Request(0, 5, intA, intB, imm = 1))

      val fpCornerA = vector(
        0x7fc12345L, 0x7f812345L, 0xffc54321L, 0x00000000L,
        0x80000000L, 0x7f800000L, 0xff800000L, 0x00000001L,
        0x80000001L, 0x3f800000L, 0xbf800000L, 0x7f7fffffL,
        0xff7fffffL, 0x00800000L, 0x80800000L, 0x40400000L
      )
      val fpCornerB = vector(
        0x3f800000L, 0x7fc00001L, 0xff800000L, 0x80000000L,
        0x00000000L, 0x7f7fffffL, 0xff7fffffL, 0x00000002L,
        0x80000002L, 0xbf800000L, 0x3f800000L, 0x7f800000L,
        0xff800000L, 0x007fffffL, 0x807fffffL, 0x40400000L
      )
      for (imm <- Seq(4, 2, 1, 7)) {
        directed(Request(0, 2, fpCornerA, fpCornerB, imm = imm))
      }
      directed(Request(0, 4, fpCornerA, fpCornerB, imm = 0))
      directed(Request(0, 4, fpCornerA, fpCornerB, imm = 1))

      directed(Request(1, 0, fpA, fpB))
      directed(Request(1, 1, fpA, fpB))
      directed(Request(2, 0, fpA, fpB))
      val mul24A = vector(
        BigInt("00ffffff", 16), BigInt("00800000", 16), BigInt("00800001", 16),
        BigInt("007fffff", 16), BigInt("ab000002", 16), BigInt("12fffffe", 16)
      )
      val mul24B = vector(
        BigInt(2), BigInt(1), BigInt(2), BigInt("00ffffff", 16),
        BigInt("cdffffff", 16), BigInt("00800000", 16)
      )
      directed(Request(2, 1, mul24A, mul24B))
      directed(Request(2, 2, mul24A, mul24B))

      for (op <- 0 to 9) {
        if (op == 6) {
          for (lut <- 0 until 16) directed(Request(3, op, intA, intB, imm = lut))
        } else {
          directed(Request(3, op, intA, intB, imm = 31))
        }
      }

      val sfuInputs = Map(
        0 -> floatVector(0.5f, 0.75f, 1.0f, 1.5f, 2.0f, 4.0f),
        1 -> floatVector(-2.0f, -1.0f, -0.5f, 0.0f, 0.5f, 1.0f),
        2 -> floatVector(-1.0f, -0.5f, 0.0f, 0.5f, 1.0f),
        3 -> floatVector(-1.0f, -0.5f, 0.0f, 0.5f, 1.0f),
        4 -> floatVector(0.5f, 1.0f, 2.0f, 4.0f, 8.0f),
        5 -> floatVector(0.5f, 1.0f, 2.0f, 4.0f, 8.0f),
        6 -> floatVector(-8.0f, -2.0f, -0.5f, 0.0f, 0.5f, 2.0f, 8.0f),
        7 -> floatVector(0.0f, 0.25f, 0.5f, 1.0f, 2.0f, 4.0f, 16.0f)
      )
      for (op <- 0 to 7) directed(Request(4, op, sfuInputs(op)))
      directed(Request(6, 0, sfuInputs(1)))
      directed(Request(6, 1, sfuInputs(5)))

      for (rm <- 0 to 4) {
        directed(Request(5, 0,
          vector(0x01000001, 0xfeffffffL, -100, -1, 0, 1, 17, 1024).map(u32), rm = rm))
        directed(Request(5, 1,
          floatVector(2.5f, -2.5f, -100.0f, -1.0f, 0.0f, 1.0f, 17.0f, 1024.0f), rm = rm))
        directed(Request(5, 4,
          floatVector(1.00048828125f, -1.00048828125f, 0.0f, -0.0f, 1.0f, 65504.0f), rm = rm))
        directed(Request(5, 5,
          vector(0x3f808000L, 0xbf808000L, floatBits(0.0f), floatBits(-0.0f),
            floatBits(1.0f), floatBits(3.1415927f)), rm = rm))
      }
      directed(Request(5, 2, vector(0x3c00, 0xc100, 0x0001, 0x7c00, 0xfd55)))
      directed(Request(5, 3, vector(0x3f80, 0xc020, 0x0001, 0x7f80, 0xff81)))
      directed(Request(5, 1,
        vector(0x7fc12345, 0xffc12345L, 0x7f800000, 0xff800000L, 0x4f000000, 0xcf000001L)))
      directed(Request(5, 4, vector(0x7f812345, 0xffc54321L)))
      directed(Request(5, 5, vector(0x7f812345, 0xffc54321L)))

      // ------------------------------------------------------------------
      // Part 2: Constrained random mixed-group execution. Different groups may
      // overlap, but a group is not re-issued until its previous request returns.
      // ------------------------------------------------------------------
      val random = new Random(0x5eedL)
      val busyUntil = Array.fill[Long](params.aluGroupCount)(cycle)

      def randomRequest(group: Int, serial: Int): Request = {
        val op = group match {
          case 0 => random.nextInt(6)
          case 1 => random.nextInt(2)
          case 2 => random.nextInt(3)
          case 3 => random.nextInt(10)
          case 4 => random.nextInt(8)
          case 5 => random.nextInt(6)
          case 6 => random.nextInt(2)
        }
        val a = group match {
          case 1 => Vector.fill(laneCount)(floatBits((random.nextFloat() - 0.5f) * 16.0f))
          case 2 if op == 0 => Vector.fill(laneCount)(floatBits((random.nextFloat() - 0.5f) * 16.0f))
          case 2 => Vector.fill(laneCount)(BigInt(random.nextInt()) & u32Mask)
          case 4 =>
            val domain = if (op == 1 || op == 2 || op == 3 || op == 6) (random.nextFloat() - 0.5f) * 2.0f else 0.25f + random.nextFloat() * 8.0f
            Vector.fill(laneCount)(floatBits(domain))
          case 5 if op == 1 || op == 4 || op == 5 =>
            Vector.fill(laneCount)(floatBits((random.nextFloat() - 0.5f) * 100.0f))
          case 5 if op == 2 =>
            Vector.fill(laneCount)(BigInt(Vector(0x0001, 0x3555, 0x3c00, 0xc100, 0x7bff)(random.nextInt(5))))
          case 5 if op == 3 => Vector.fill(laneCount)(BigInt(random.nextInt(0x10000)))
          case 6 if op == 0 =>
            Vector.fill(laneCount)(floatBits((random.nextFloat() - 0.5f) * 2.0f))
          case 6 =>
            Vector.fill(laneCount)(floatBits(0.25f + random.nextFloat() * 8.0f))
          case _ => Vector.fill(laneCount)(BigInt(random.nextInt()) & u32Mask)
        }
        val b = group match {
          case 0 if op == 2 || op == 4 => Vector.fill(laneCount)(floatBits((random.nextFloat() - 0.5f) * 16.0f))
          case 1 | 2 if op == 0 => Vector.fill(laneCount)(floatBits((random.nextFloat() - 0.5f) * 16.0f))
          case _ => Vector.fill(laneCount)(BigInt(random.nextInt()) & u32Mask)
        }
        Request(group, op, a, b, imm = random.nextInt(32),
          rm = if (group == FlexVecALUGroup.ConvertId) random.nextInt(5) else 0,
          scalarMask = BigInt(laneCount, random), dstAddr = (serial * 37 + group * 11) & addrMask)
      }

      for (serial <- 0 until 180) {
        val available = (0 until params.aluGroupCount).filter(group => cycle >= busyUntil(group))
        if (available.nonEmpty && random.nextDouble() < 0.9) {
          val group = available(random.nextInt(available.length))
          val req = randomRequest(group, serial)
          tick(Some(req))
          busyUntil(group) = cycle - 1 + groupIssueGap(group)
        } else {
          tick()
        }
      }
      drain()

      // ------------------------------------------------------------------
      // Part 2b: Minimum legal same-group issue distance. Each group receives
      // two requests separated by exactly ratio cycles, while the first
      // result may still be in that group's internal pipeline.
      // ------------------------------------------------------------------
      for (group <- 0 until params.aluGroupCount) {
        val first = randomRequest(group, 700 + group * 2)
        val second = randomRequest(group, 701 + group * 2)
        tick(Some(first))
        for (_ <- 1 until groupIssueGap(group)) {
          tick()
        }
        tick(Some(second))
        drain()
      }

      // ------------------------------------------------------------------
      // Part 3: Reset and bubble propagation. No request means no response,
      // and a reset clears every valid pipeline.
      // ------------------------------------------------------------------
      for (_ <- 0 until 12) tick()
      tick(Some(Request(3, 4, intA, intB, dstAddr = 0x55)))
      for (_ <- 0 until 12) tick()
      dut.reset.poke(true.B)
      clearRequest(dut)
      dut.clock.step(2)
      cycle += 2
      writesByCycle.clear()
      scalarsByCycle.clear()
      dut.reset.poke(false.B)
      checkOutputs()
      for (_ <- 0 until 12) tick()

      // ------------------------------------------------------------------
      // Part 4: Address-alignment pressure. Arrange several groups to return on
      // the same cycle with distinct addresses and lane-identifiable data.
      // ------------------------------------------------------------------
      val targetCycle = cycle + 12
      val pressureRequests = Seq(
        Request(4, 5, floatVector(1.0f, 2.0f, 4.0f), dstAddr = 0x21),
        Request(1, 0, fpA, fpB, dstAddr = 0x32),
        Request(5, 0, intA, dstAddr = 0x43),
        Request(3, 4, intA, intB, dstAddr = 0x54)
      )
      val issueByCycle = pressureRequests.map(req => (targetCycle - groupLatency(req.group)) -> req).toMap
      while (cycle < targetCycle) tick(issueByCycle.get(cycle))
      drain()

      // ------------------------------------------------------------------
      // Part 5: Floating-point special values for add, multiply, compare, and
      // conversions. Exact NaN payloads are avoided; infinities and signed zero
      // are checked bit-for-bit where HardFloat has deterministic IEEE results.
      // ------------------------------------------------------------------
      val specialA = vector(floatBits(0.0f), floatBits(-0.0f), floatBits(Float.PositiveInfinity), floatBits(Float.NegativeInfinity))
      val specialB = vector(floatBits(0.0f), floatBits(0.0f), floatBits(2.0f), floatBits(-2.0f))
      directed(Request(1, 0, specialA, specialB))
      directed(Request(2, 0, specialA, specialB))
      directed(Request(0, 2, specialA, specialB, imm = 7))
      directed(Request(5, 5, specialA))

      // ------------------------------------------------------------------
      // Part 6: Sustained constrained load. Run longer than every pipeline and
      // verify that every accepted request produces exactly one expected result.
      // ------------------------------------------------------------------
      java.util.Arrays.fill(busyUntil, cycle)
      for (serial <- 0 until 500) {
        val available = (0 until params.aluGroupCount).filter(group => cycle >= busyUntil(group))
        if (available.nonEmpty) {
          val group = available(serial % available.length)
          val req = randomRequest(group, 1000 + serial)
          tick(Some(req))
          busyUntil(group) = cycle - 1 + groupIssueGap(group)
        } else tick()
      }
      drain()

      val requiredOps = Seq(
        0 -> (0 to 5),
        1 -> (0 to 1),
        2 -> (0 to 2),
        3 -> (0 to 9),
        4 -> (0 to 7),
        5 -> (0 to 5),
        6 -> (0 to 1)
      )
      requiredOps.foreach { case (group, ops) =>
        ops.foreach(op => assert(coverage((group, op)) > 0, s"missing coverage for group $group op $op"))
      }
    }
  }

  it should "honor Convert latency and minimum issue gap for supported ratios" in {
    for (ratio <- Seq(1, 2, 4)) {
      val ratioParams = params.copy(convertRatio = ratio)
      simulate(new ConvertGroup(ratioParams)) { dut =>
        dut.io.req.valid.poke(false.B)
        dut.io.req.bits.poke(0.U.asTypeOf(new VecALUReq(ratioParams)))
        dut.reset.poke(true.B)
        dut.clock.step(2)
        dut.reset.poke(false.B)

        val latency = FlexVecTiming.convertResultLatency(ratio)
        val fpInputs = Vector.tabulate(ratioParams.subRegLaneWidth) { lane =>
          floatBits((lane.toFloat - 7.25f) * 1.375f)
        }
        case class TimedConvert(
          addr: Int,
          op: Int,
          data: Vector[BigInt],
          expected: Vector[BigInt]
        )
        val issues = Map(
          0 -> TimedConvert(
            addr = 3,
            op = 0,
            data = Vector.tabulate(ratioParams.subRegLaneWidth)(lane => BigInt(1 + lane)),
            expected = Vector.tabulate(ratioParams.subRegLaneWidth)(lane => floatBits((1 + lane).toFloat))
          ),
          ratio -> TimedConvert(
            addr = 7,
            op = 0,
            data = Vector.tabulate(ratioParams.subRegLaneWidth)(lane => BigInt(101 + lane)),
            expected = Vector.tabulate(ratioParams.subRegLaneWidth)(lane => floatBits((101 + lane).toFloat))
          ),
          2 * ratio -> TimedConvert(
            addr = 11,
            op = 4,
            data = fpInputs,
            expected = packHalves(fpInputs.map(fp32ToFp16(_, rm = 0)))
          ),
          3 * ratio -> TimedConvert(
            addr = 15,
            op = 5,
            data = fpInputs.reverse,
            expected = packHalves(fpInputs.reverse.map(fp32ToBf16(_, rm = 0)))
          )
        )
        val expectedByCycle = issues.map { case (issueCycle, issue) =>
          (issueCycle + latency) -> issue
        }

        for (cycle <- 0 to (3 * ratio + latency + 1)) {
          dut.io.req.valid.poke(false.B)
          dut.io.req.bits.poke(0.U.asTypeOf(new VecALUReq(ratioParams)))
          issues.get(cycle).foreach { issue =>
            dut.io.req.valid.poke(true.B)
            dut.io.req.bits.cmd.groupOp.poke(issue.op.U)
            dut.io.req.bits.cmd.rm.poke(0.U)
            dut.io.req.bits.cmd.dstAddr.poke(issue.addr.U)
            for (lane <- 0 until ratioParams.subRegLaneWidth) {
              dut.io.req.bits.vrs1Data(lane).poke(issue.data(lane).U)
            }
          }

          dut.clock.step()
          val observedCycle = cycle + 1
          expectedByCycle.get(observedCycle) match {
            case Some(issue) =>
              dut.io.resp.valid.expect(true.B, s"ratio=$ratio cycle=$observedCycle")
              dut.io.resp.bits.addr.expect(issue.addr.U)
              if (issue.op == 4 || issue.op == 5) {
                checkPacked(dut.io.resp.bits.data, issue.expected, s"ratio=$ratio cycle=$observedCycle")
              } else {
                checkExact(dut.io.resp.bits.data, issue.expected, s"ratio=$ratio cycle=$observedCycle")
              }
            case None =>
              dut.io.resp.valid.expect(false.B, s"ratio=$ratio cycle=$observedCycle")
          }
        }
      }
    }
  }

  it should "pack adjacent FP32 narrowing results into even lanes for all ratios" in {
    for (ratio <- Seq(1, 2, 4); op <- Seq(4, 5)) {
      val ratioParams = params.copy(convertRatio = ratio)
      simulate(new ConvertGroup(ratioParams)) { dut =>
        dut.io.req.valid.poke(false.B)
        dut.io.req.bits.poke(0.U.asTypeOf(new VecALUReq(ratioParams)))
        dut.reset.poke(true.B)
        dut.clock.step(2)
        dut.reset.poke(false.B)

        val input = Vector.tabulate(ratioParams.subRegLaneWidth) { lane =>
          floatBits((lane - 7).toFloat / 4.0f)
        }
        val halves = input.map { bits =>
          if (op == 4) fp32ToFp16(bits, 0) else fp32ToBf16(bits, 0)
        }
        val expected = packHalves(halves)
        val latency = FlexVecTiming.convertResultLatency(ratio)

        dut.io.req.valid.poke(true.B)
        dut.io.req.bits.cmd.groupOp.poke(op.U)
        dut.io.req.bits.cmd.rm.poke(0.U)
        dut.io.req.bits.cmd.dstAddr.poke(9.U)
        for (lane <- 0 until ratioParams.subRegLaneWidth) {
          dut.io.req.bits.vrs1Data(lane).poke(input(lane).U)
        }
        dut.clock.step()
        dut.io.req.valid.poke(false.B)

        for (elapsed <- 1 until latency) {
          dut.io.resp.valid.expect(false.B, s"ratio=$ratio op=$op cycle=$elapsed")
          dut.clock.step()
        }
        dut.io.resp.valid.expect(true.B, s"ratio=$ratio op=$op cycle=$latency")
        dut.io.resp.bits.addr.expect(9.U)
        checkPacked(dut.io.resp.bits.data, expected, s"ratio=$ratio op=$op")
      }
    }
  }

  it should "unpack adjacent FP16 and BF16 values from even lanes for all ratios" in {
    for (ratio <- Seq(1, 2, 4); op <- Seq(2, 3)) {
      val ratioParams = params.copy(convertRatio = ratio)
      simulate(new ConvertGroup(ratioParams)) { dut =>
        dut.io.req.valid.poke(false.B)
        dut.io.req.bits.poke(0.U.asTypeOf(new VecALUReq(ratioParams)))
        dut.reset.poke(true.B)
        dut.clock.step(2)
        dut.reset.poke(false.B)

        val fp32 = Vector.tabulate(ratioParams.subRegLaneWidth) { lane =>
          floatBits((lane - 7).toFloat / 4.0f)
        }
        val halves = fp32.map { bits =>
          if (op == 2) fp32ToFp16(bits, 0) else fp32ToBf16(bits, 0)
        }
        val input = Vector.tabulate(ratioParams.subRegLaneWidth) { lane =>
          if ((lane & 1) == 0) halves(lane) | (halves(lane + 1) << 16)
          else BigInt("dead0000", 16) | lane
        }
        val expected = halves.map { half =>
          if (op == 2) fp16ToFp32(half) else u32(half << 16)
        }
        val latency = FlexVecTiming.convertResultLatency(ratio)

        dut.io.req.valid.poke(true.B)
        dut.io.req.bits.cmd.groupOp.poke(op.U)
        dut.io.req.bits.cmd.rm.poke(0.U)
        dut.io.req.bits.cmd.dstAddr.poke(10.U)
        for (lane <- 0 until ratioParams.subRegLaneWidth) {
          dut.io.req.bits.vrs1Data(lane).poke(input(lane).U)
        }
        dut.clock.step()
        dut.io.req.valid.poke(false.B)

        for (elapsed <- 1 until latency) {
          dut.io.resp.valid.expect(false.B, s"ratio=$ratio op=$op cycle=$elapsed")
          dut.clock.step()
        }
        dut.io.resp.valid.expect(true.B, s"ratio=$ratio op=$op cycle=$latency")
        dut.io.resp.bits.addr.expect(10.U)
        checkExact(dut.io.resp.bits.data, expected, s"ratio=$ratio op=$op")
      }
    }
  }

  it should "convert one K32 BF16 block to MXFP8 and MXFP4 for all ratios" in {
    for (ratio <- Seq(1, 2, 4, 8, 16); fp4 <- Seq(false, true)) {
      val ratioParams = params.copy(convertRatio = ratio)
      simulate(new ConvertGroup(ratioParams)) { dut =>
        dut.io.req.valid.poke(false.B)
        dut.io.req.bits.poke(0.U.asTypeOf(new VecALUReq(ratioParams)))
        dut.reset.poke(true.B)
        dut.clock.step(2)
        dut.reset.poke(false.B)

        dut.io.req.valid.poke(true.B)
        dut.io.req.bits.cmd.groupOp.poke(if (fp4) ConvertGroupOp.BF16ToMXFP4 else ConvertGroupOp.BF16ToMXFP8)
        dut.io.req.bits.cmd.rm.poke(0.U)
        dut.io.req.bits.cmd.dstAddr.poke(11.U)
        for (lane <- 0 until ratioParams.subRegLaneWidth) {
          dut.io.req.bits.vrs1Data(lane).poke("h3f803f80".U)
        }
        dut.clock.step()
        dut.io.req.valid.poke(false.B)

        val latency = FlexVecTiming.convertResultLatency(ratio)
        for (elapsed <- 1 until latency) {
          dut.io.resp.valid.expect(false.B, s"ratio=$ratio cycle=$elapsed")
          dut.clock.step()
        }
        dut.io.resp.valid.expect(true.B, s"ratio=$ratio cycle=$latency")
        dut.io.resp.bits.addr.expect(11.U)
        for (lane <- 0 until ratioParams.subRegLaneWidth) {
          val expected = if (lane < (if (fp4) 4 else 8)) {
            if (fp4) BigInt("66666666", 16) else BigInt("78787878", 16)
          } else if (lane == 8) BigInt(if (fp4) 0x7d else 0x77)
          else BigInt(0)
          dut.io.resp.bits.data(lane).expect(expected.U)
        }
        dut.clock.step()
        dut.io.resp.valid.expect(false.B)
      }
    }
  }

  it should "align mixed MXFP4, MXFP8 and lane conversions with bubbles at every ratio" in {
    case class Conversion(op: Int, input: Vector[BigInt], expected: Vector[BigInt])

    def mxfp(fp4: Boolean, scale: Int): Conversion = {
      val positive = Vector(
        0x0000, 0x3eff, 0x3f00, 0x3f7f, 0x3f80, 0x3fbf, 0x3fc0, 0x3fff,
        0x4000, 0x403f, 0x4040, 0x407f, 0x4080, 0x40c0, 0x7f80, 0x7fc1)
      val magnitudes = if (fp4) Vector(0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 7, 7, 7)
        else Vector(0, 0x5f, 0x60, 0x67, 0x68, 0x6b, 0x6c, 0x6f,
          0x70, 0x73, 0x74, 0x77, 0x78, 0x7c, 0x7e, 0x7f)
      val scaled = positive.map { bits =>
        if (bits == 0 || (bits & 0x7f80) == 0x7f80) bits else bits + (scale << 7)
      }
      val halves = scaled ++ scaled.map(_ | 0x8000)
      val input = halves.grouped(2).map(pair => BigInt(pair(0)) | (BigInt(pair(1)) << 16)).toVector
      val width = if (fp4) 4 else 8
      val values = magnitudes ++ magnitudes.map(_ | (1 << (width - 1)))
      val packed = values.zipWithIndex.foldLeft(BigInt(0)) { case (bits, (value, index)) =>
        bits | (BigInt(value) << (width * index))
      }
      val expected = Vector.tabulate(16) { word =>
        if (word == 8) BigInt((if (fp4) 127 else 121) + scale)
        else (packed >> (32 * word)) & u32Mask
      }
      Conversion(if (fp4) 7 else 6, input, expected)
    }

    val integers = Vector.tabulate(16)(lane => BigInt(lane - 7) & u32Mask)
    val floats = Vector.tabulate(16)(lane => floatBits((lane - 7).toFloat))
    val conversions = Vector(
      mxfp(fp4 = true, scale = -3),
      mxfp(fp4 = false, scale = 2),
      Conversion(0, integers, floats),
      mxfp(fp4 = true, scale = 0),
      Conversion(5, floats, packHalves(floats.map(fp32ToBf16(_, rm = 0)))),
      mxfp(fp4 = false, scale = -1),
      mxfp(fp4 = true, scale = 6),
      mxfp(fp4 = false, scale = 3),
      mxfp(fp4 = true, scale = -5))

    for (ratio <- Seq(1, 2, 4, 8, 16)) {
      val ratioParams = params.copy(convertRatio = ratio)
      simulate(new ConvertGroup(ratioParams)) { dut =>
        dut.io.req.valid.poke(false.B)
        dut.io.req.bits.poke(0.U.asTypeOf(new VecALUReq(ratioParams)))
        dut.reset.poke(true.B)
        dut.clock.step(2)
        dut.reset.poke(false.B)

        val latency = FlexVecTiming.convertResultLatency(ratio)
        val issues = conversions.zipWithIndex.map { case (conversion, index) =>
          (index * ratio + (index / 4) * 2) -> (conversion, index)
        }.toMap
        val returns = issues.map { case (cycle, issue) => (cycle + latency) -> issue }
        for (cycle <- 0 to (issues.keys.max + latency + 2)) {
          dut.io.req.valid.poke(false.B)
          dut.io.req.bits.poke(0.U.asTypeOf(new VecALUReq(ratioParams)))
          issues.get(cycle).foreach { case (conversion, index) =>
            dut.io.req.valid.poke(true.B)
            dut.io.req.bits.cmd.groupOp.poke(conversion.op.U)
            dut.io.req.bits.cmd.rm.poke((index % 5).U)
            dut.io.req.bits.cmd.dstAddr.poke((8 + index).U)
            conversion.input.zipWithIndex.foreach { case (value, lane) =>
              dut.io.req.bits.vrs1Data(lane).poke(value.U)
            }
          }
          dut.clock.step()
          val clue = s"ratio=$ratio cycle=${cycle + 1}"
          returns.get(cycle + 1) match {
            case Some((conversion, index)) =>
              dut.io.resp.valid.expect(true.B, clue)
              dut.io.resp.bits.addr.expect((8 + index).U, clue)
              if (conversion.op == 5) checkPacked(dut.io.resp.bits.data, conversion.expected, clue)
              else checkExact(dut.io.resp.bits.data, conversion.expected, clue)
            case None => dut.io.resp.valid.expect(false.B, clue)
          }
        }
      }
    }
  }
}
