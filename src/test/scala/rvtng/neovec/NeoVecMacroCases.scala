package rvtng.neovec

import NeoVecTestProgram._

/** Independent scalar expectations and a reviewed, explicit instruction matrix. */
private[neovec] object NeoVecMacroCases {
  final case class Format(name: String, code: Int, width: Int)
  val fp32 = Format("fp32", 0, 32)
  val bf16 = Format("bf16", 2, 16)
  val fp16 = Format("fp16", 3, 16)
  val fp8 = Format("fp8e4m3", 4, 8)
  val mx = Format("mxfp8e4m3", 6, 8)
  val s32 = Format("s32", 16, 32)
  val u32 = Format("u32", 17, 32)
  val s16 = Format("s16", 18, 16)
  val s8 = Format("s8", 20, 8)
  val u8 = Format("u8", 21, 8)
  val s4 = Format("s4", 24, 4)
  val u4 = Format("u4", 25, 4)
  val formats32 = Vector(fp32, s32, u32)
  val operations = Vector("add" -> 0, "sub" -> 1, "mul" -> 2, "max" -> 4, "min" -> 5)
  val conversions = Vector(s32 -> fp32, fp32 -> s32, s32 -> s16, fp32 -> bf16,
    fp32 -> fp16, bf16 -> fp32, fp16 -> fp32, s16 -> s32, bf16 -> mx,
    s16 -> s8, s8 -> s16, s8 -> bf16, u8 -> bf16, s4 -> fp8, u4 -> fp8)

  private val outerA = Layout(Vector(512, 2048, 4096))
  private val outerB = Layout(Vector(640, 2304, 4608))
  private val outerC = Layout(Vector(768, 2560, 5120))
  private val profiles = Vector("single" -> Shape(1), "beat" -> Shape(8),
    "tail-4d" -> Shape(19, 2, 2, 2))

  private def scalar(format: Format, i: Int): BigInt = {
    val floats = Vector(1.5f, -2.25f, 4.0f, -8.0f, 0.5f, 3.25f, 16.0f, -0.25f)
    val ints = Vector[BigInt](0, -1, 1, BigInt("80000000", 16), BigInt("7fffffff", 16),
      BigInt("ffffffff", 16), 0x12345678, -32769, 65537, 127, -128)
    if (format == fp32) bits(floats(i % floats.size))
    else ints(i % ints.size) & wordMask
  }

  private def binary(format: Format, op: Int, a: BigInt, b: BigInt): BigInt = {
    if (format == fp32) {
      val x = float(a); val y = float(b)
      bits(op match {
        case 0 => x + y
        case 1 => x - y
        case 2 => x * y
        case 4 => math.max(x, y)
        case 5 => math.min(x, y)
      })
    } else {
      val x = if (format == s32) signed(a, 32) else a & wordMask
      val y = if (format == s32) signed(b, 32) else b & wordMask
      (op match {
        case 0 => x + y
        case 1 => x - y
        case 2 => x * y
        case 4 => x.max(y)
        case 5 => x.min(y)
      }) & wordMask
    }
  }

  private def elementwise: Vector[Scenario] = (for {
    format <- formats32; (opName, op) <- operations; mode <- 0 to 2
    (profile, shape) <- profiles
  } yield {
    val initial = memory()
    val group = (op + mode + shape.n) % 8
    val expected = Vector.newBuilder[Expected]
    val immediate = scalar(format, 1)
    for ((row, r) <- shape.rows.zipWithIndex; i <- 0 until shape.n) {
      val a = scalar(format, r * 3 + i)
      val b = scalar(format, r * 7 + i + 3)
      put(initial, outerA.address(baseA, row, i * 4), a, 4)
      put(initial, outerB.address(baseB, row, i * 4), b, 4)
      val inputA = if (mode == 2) immediate else if (mode == 1) scalar(format, r * 3) else a
      expected += Expected(outerC.address(baseC, row, i * 4), binary(format, op, inputA, b), 4)
    }
    val cmodel = if (format == u32 || (format == s32 && op >= 4)) "unsupported: elementwise format/op" else ""
    Scenario(s"elemwise.${Vector("vv", "sv", "iv")(mode)}.$opName.${format.name}.$profile",
      configure(shape, outerA, outerB, outerC, group) :+
        macroInst(0, format.code, op, mode, group, a = if (mode == 2) immediate else BigInt(baseA)),
      initial, expected.result(), cmodel, seed = group + 1,
      rtlImplemented = format == fp32 || op >= 4)
  }).toVector

  // IEEE binary16/brain-float conversion using real-valued quantization, not
  // the hardware's recoded-float representation. The ISA encoding uses RNE.
  private def narrow(raw: BigInt, exponentBits: Int, fractionBits: Int): BigInt = {
    val sign = if (raw.testBit(31)) 1 << (exponentBits + fractionBits) else 0
    val exponent = ((raw >> 23) & 255).toInt
    val fraction = (raw & 0x7fffff).toInt
    val maxExp = (1 << exponentBits) - 1
    if (exponent == 255) {
      val payload = if (fraction == 0) 0 else (fraction >> (23 - fractionBits)) | (1 << (fractionBits - 1))
      return BigInt(sign | (maxExp << fractionBits) | payload)
    }
    val value = math.abs(float(raw).toDouble)
    if (value == 0) return BigInt(sign)
    val bias = (1 << (exponentBits - 1)) - 1
    val e = math.getExponent(value)
    val quantum = math.pow(2, math.max(e, 1 - bias) - fractionBits)
    val mantissa = math.rint(value / quantum).toInt
    val encoding = if (e < 1 - bias) mantissa
      else ((e + bias - 1) << fractionBits) + mantissa
    BigInt(sign | math.min(maxExp << fractionBits, encoding))
  }

  private def expandHalf(raw: BigInt): BigInt = {
    val value = raw.toInt
    val sign = if ((value & 0x8000) != 0) -1.0 else 1.0
    val e = (value >> 10) & 31
    val f = value & 1023
    if (e == 31) BigInt(((value & 0x8000).toLong << 16) | 0x7f800000L |
      (if (f == 0) 0L else (f.toLong << 13) | 0x400000L))
    else bits((sign * (if (e == 0) f * math.pow(2, -24)
      else (1024 + f) * math.pow(2, e - 25))).toFloat)
  }

  private def fp8Value(raw: Int): Double = {
    val e = (raw >> 3) & 15
    val f = raw & 7
    if (e == 0) f * math.pow(2, -9) else (8 + f) * math.pow(2, e - 10)
  }

  private def toFp8(value: Double, truncate: Boolean = false): BigInt = {
    val negative = java.lang.Double.doubleToRawLongBits(value) < 0
    val magnitude = math.abs(value)
    val candidates = (0 to 126).filter(i => !truncate || fp8Value(i) <= magnitude)
    val chosen = candidates.minBy(i => (math.abs(fp8Value(i) - magnitude), i & 1))
    BigInt(chosen | (if (negative) 128 else 0))
  }

  private def convert(src: Format, dst: Format, raw: BigInt): BigInt = {
    if (src == fp32) {
      if (dst == bf16) narrow(raw, 8, 7)
      else if (dst == fp16) narrow(raw, 5, 10)
      else {
        val f = float(raw).toDouble
        val rounded = if (java.lang.Double.isNaN(f)) 2147483647.0 else math.rint(f)
        BigInt(math.max(-2147483648.0, math.min(2147483647.0, rounded)).toLong) & wordMask
      }
    } else if (src == bf16) raw << 16
    else if (src == fp16) expandHalf(raw)
    else {
      val value = if (src == u8 || src == u4) raw else signed(raw, src.width)
      if (dst == fp32) bits(value.toFloat)
      else if (dst == bf16) narrow(bits(value.toFloat), 8, 7)
      else if (dst == fp8) toFp8(value.toDouble)
      else value.max(-(BigInt(1) << (dst.width - 1))).min((BigInt(1) << (dst.width - 1)) - 1)
    }
  }

  private def conversionInput(src: Format, i: Int): BigInt = {
    val values: Vector[BigInt] = src match {
      case `fp32` => Vector("00000000", "80000000", "3fc00000", "c0200000", "3f808000",
        "3f818000", "3f801800", "477fe000", "33800000", "7f800000", "ff800000",
        "7fc12345", "00010000", "cf000000", "4f000000", "00800000").map(BigInt(_, 16))
      case `bf16` => Vector(0, 0x8000, 0x3f80, 0xc020, 0x0001, 0x7f80, 0xff80, 0x7fc1)
      case `fp16` => Vector(0, 0x8000, 0x3c00, 0xc100, 0x0001, 0x03ff, 0x0400, 0x7bff, 0x7c00, 0xfc00, 0x7e01)
      case `s32` => Vector[BigInt](0, 1, -1, 32767, 32768, -32768, -32769,
        16777217, 16777219, Int.MinValue, Int.MaxValue)
      case `s16` => Vector[BigInt](0, 1, -1, 127, 128, -128, -129, 32767, -32768)
      case `s8` | `u8` => Vector[BigInt](0, 1, 127, 128, 255, 254, 129, 64, 191, 31, 32, 63, 192)
      case _ => Vector.tabulate(1 << src.width)(i => BigInt(i))
    }
    values(i % values.size) & ((BigInt(1) << src.width) - 1)
  }

  private def conversionCases: Vector[Scenario] = conversions.filterNot(_._2 == mx).flatMap { case (src, dst) =>
    val perBeat = if (src.width == 32) 16 else 256 / src.width
    Vector(1, perBeat - 1, perBeat, perBeat + 1, 2 * perBeat + 3).map { n =>
      val shape = Shape(n, 2, 1, 2)
      val initial = memory()
      val expected = Vector.newBuilder[Expected]
      for ((row, r) <- shape.rows.zipWithIndex; i <- 0 until n) {
        val raw = conversionInput(src, i + r * 5)
        val address = outerA.address(baseA, row, i * src.width / 8)
        if (src.width == 4) {
          val shift = (i & 1) * 4
          initial(address) = ((initial(address) & (255 ^ (15 << shift))) | (raw.toInt << shift)).toByte
        } else put(initial, address, raw, src.width / 8)
        expected += Expected(outerC.address(baseC, row, i * dst.width / 8), convert(src, dst, raw), dst.width / 8)
      }
      Scenario(s"convert.${dst.name}.${src.name}.n$n", configure(shape, outerA, outerB, outerC, group = n % 8) :+
        macroInst(1, src.code, dst.code, group = n % 8, b = 0), initial, expected.result(),
        if (src == fp32) "" else "unsupported: conversion pair", seed = n)
    }
  }

  private def mxfp8Cases: Vector[Scenario] = Vector(32, 64, 96).map { n =>
    val shape = Shape(n, 2)
    val initial = memory()
    val expected = Vector.newBuilder[Expected]
    for ((row, r) <- shape.rows.zipWithIndex; block <- 0 until n / 32) {
      // Different maxima in adjacent blocks detect swapped/unaligned scale bytes.
      val scale = block + r - 8
      for (i <- 0 until 32) {
        val x = Vector(1.0, -0.5, 0.25, -1.0, 0.0, 0.125, 0.75, -0.25)(i % 8) * math.pow(2, block + r)
        put(initial, outerA.address(baseA, row, (block * 32 + i) * 2), narrow(bits(x.toFloat), 8, 7), 2)
        expected += Expected(outerC.address(baseC, row, block * 32 + i), toFp8(x / math.pow(2, scale), truncate = true), 1)
      }
      expected += Expected(outerB.address(baseE, row, block), BigInt(scale + 127), 1)
    }
    Scenario(s"convert.mxfp8e4m3.bf16.n$n", configure(shape, outerA, outerB, outerC) :+
      macroInst(1, bf16.code, mx.code, b = baseE), initial, expected.result(), "unsupported: BF16 to MXFP8")
  }

  val sfuNames = Vector("log2", "exp2", "sin", "cos", "rsqrt", "recip", "tanh", "sqrt")
  private def sfuCases: Vector[Scenario] = (for {
    op <- 0 until 8; (profile, shape) <- profiles
  } yield {
    val initial = memory()
    val expected = Vector.newBuilder[Expected]
    for ((row, r) <- shape.rows.zipWithIndex; i <- 0 until shape.n) {
      val t = (i + r * 3) % 8
      val x = if (Set(0, 4, 5, 7)(op)) Vector(0.25, 0.5, 1.0, 2.0, 3.0, 4.0, 8.0, 16.0)(t)
        else Vector(-2.0, -1.0, -0.5, 0.0, 0.25, 0.5, 1.0, 2.0)(t)
      val y = op match {
        case 0 => math.log(x) / math.log(2)
        case 1 => math.pow(2, x)
        case 2 => math.sin(x)
        case 3 => math.cos(x)
        case 4 => 1 / math.sqrt(x)
        case 5 => 1 / x
        case 6 => math.tanh(x)
        case 7 => math.sqrt(x)
      }
      put(initial, outerA.address(baseA, row, i * 4), bits(x.toFloat), 4)
      expected += Expected(outerC.address(baseC, row, i * 4), bits(y.toFloat), 4, tolerance = 0.0002)
    }
    // Operation occupies [39:32]; the obsolete [45:40] encoding is not ISA.
    val instruction = macroInst(2, op, 0, b = 0)
    Scenario(s"sfu.manual.${sfuNames(op)}.$profile",
      configure(shape, outerA, outerB, outerC) :+ instruction, initial, expected.result(),
      if (op >= 6) "unsupported: SFU tanh/sqrt" else "")
  }).toVector

  private def reduceCases: Vector[Scenario] = (for {
    format <- formats32; (opName, op) <- operations.filter(x => Set(0, 4, 5)(x._2))
    index <- (if (op == 0) Vector(false) else Vector(false, true))
    n <- Vector(1, 7, 8, 9, 33); unaligned <- Vector(false, true)
  } yield {
    val shape = Shape(n, 3, 2, 1) // Six rows exercise incomplete four-generator batches.
    val initial = memory()
    val expected = Vector.newBuilder[Expected]
    val dest = Layout(Vector(4, 32, 256))
    val offset = if (unaligned) 4 else 0
    for ((row, r) <- shape.rows.zipWithIndex) {
      val values = Vector.tabulate(n) { i =>
        val x = if (op == 0) (i + r) % 9 - 4 else (i * 7) % (n + 3) - n - 4 - r * 3
        if (format == fp32) bits(x.toFloat)
        else if (format == u32) (BigInt(x.abs) + (if (i == n - 1) BigInt("80000000", 16) else BigInt(0))) & wordMask
        else BigInt(x) & wordMask
      }
      values.zipWithIndex.foreach { case (v, i) => put(initial, outerA.address(baseA, row, i * 4), v, 4) }
      val result = values.tail.foldLeft(values.head)((acc, value) => binary(format, op, acc, value))
      expected += Expected(dest.address(baseC + offset, row), result, 4)
      if (index) {
        // Inputs for indexed cases use unique extrema; tie policy is unspecified.
        val chosen = values.indexOf(result)
        expected += Expected(dest.address(baseE + offset, row), BigInt(chosen), 4)
      }
    }
    Scenario(s"reduce.$opName.${format.name}.${if (index) "index" else "value"}.n$n.${if (unaligned) "offset4" else "aligned"}",
      configure(shape, outerA, dest, dest, group = n % 8) :+
        macroInst(3, format.code, op, if (index) 1 else 0, group = n % 8, b = baseE + offset, c = baseC + offset),
      initial, expected.result(), if (format == u32) "unsupported: U32 reduction" else "", seed = n,
      rtlImplemented = format == fp32 || op != 0)
  }).toVector

  private def addressingCases: Vector[Scenario] = {
    val swizzle = (5 << 16) | (2 << 8) | 3
    val shape = Shape(19, 2, 2, 2)
    val a = outerA.copy(swizzle = swizzle)
    val b = outerB.copy(swizzle = (6 << 16) | (1 << 8) | 3)
    val c = outerC.copy(swizzle = (5 << 16) | (1 << 8) | 2)
    val initial = memory()
    val expected = Vector.newBuilder[Expected]
    for ((row, r) <- shape.rows.zipWithIndex; i <- 0 until shape.n) {
      put(initial, a.address(baseA, row, i * 4), bits((i + r + 1).toFloat), 4)
      put(initial, b.address(baseB, row, i * 4), bits((2 * i - r).toFloat), 4)
      expected += Expected(c.address(baseC, row, i * 4), bits((3 * i + 1).toFloat), 4)
    }
    val elem = Scenario("address.swizzle.elemwise", configure(shape, a, b, c, 7) :+
      macroInst(0, 0, 0, group = 7), initial, expected.result())

    val cvtInitial = memory()
    val cvtExpected = Vector.newBuilder[Expected]
    for ((row, r) <- shape.rows.zipWithIndex; i <- 0 until shape.n) {
      put(cvtInitial, a.address(baseA, row, i * 2), narrow(bits((i + r).toFloat), 8, 7), 2)
      cvtExpected += Expected(c.address(baseC, row, i * 4), bits((i + r).toFloat), 4)
    }
    val cvt = Scenario("address.swizzle.convert-dual-output", configure(shape, a, b, c) :+
      macroInst(1, 2, 0, b = 0), cvtInitial, cvtExpected.result(), "unsupported: conversion pair")

    val indices = Vector(false, true).map { swizzled =>
      val idxInitial = memory()
      val idxShape = Shape(9, 2, 2, 2)
      val idxExpected = Vector.newBuilder[Expected]
      val src = if (swizzled) a else outerA
      val dest = Layout(Vector(4, 32, 256), if (swizzled) c.swizzle else 0)
      for ((row, r) <- idxShape.rows.zipWithIndex) {
        for (i <- 0 until 9) put(idxInitial, src.address(baseA, row, i * 4), bits((i + r).toFloat), 4)
        idxExpected += Expected(dest.address(baseC, row), bits((8 + r).toFloat), 4)
        idxExpected += Expected(dest.address(baseE, row), BigInt(8), 4)
      }
      val name = if (swizzled) "address.swizzle.reduce-index-4d" else "address.reduce-index-destination-strides"
      Scenario(name, configure(idxShape, src, b, dest) :+
        macroInst(3, 0, 4, 1, b = baseE), idxInitial, idxExpected.result())
    }
    val offsets = Vector(4 -> 3, 16 -> 4, 28 -> 1).map { case (offset, n) =>
      val offsetInitial = memory()
      val offsetExpected = Vector.newBuilder[Expected]
      for (i <- 0 until n) {
        put(offsetInitial, baseA + i * 4, bits((i + 1).toFloat), 4)
        put(offsetInitial, baseB + i * 4, bits(2.0f), 4)
        offsetExpected += Expected(baseC + offset + i * 4, bits((i + 3).toFloat), 4)
      }
      Scenario(s"address.elemwise-offset$offset", configure(Shape(n)) :+
        macroInst(0, 0, 0, c = baseC + offset), offsetInitial, offsetExpected.result())
    }
    val halfOffsets = Vector(2 -> 15, 30 -> 1).map { case (offset, n) =>
      val offsetInitial = memory()
      val offsetExpected = Vector.newBuilder[Expected]
      for (i <- 0 until n) {
        val raw = conversionInput(fp32, i + 2)
        put(offsetInitial, baseA + i * 4, raw, 4)
        offsetExpected += Expected(baseC + offset + i * 2, convert(fp32, fp16, raw), 2)
      }
      Scenario(s"address.convert-fp16-offset$offset", configure(Shape(n)) :+
        macroInst(1, fp32.code, fp16.code, b = 0, c = baseC + offset), offsetInitial, offsetExpected.result())
    }
    Vector(elem, cvt) ++ indices ++ offsets ++ halfOffsets
  }

  private def sequenceCases: Vector[Scenario] = {
    val shape = Shape(65)
    val initial = memory()
    val expected = Vector.newBuilder[Expected]
    for (i <- 0 until shape.n) {
      put(initial, baseA + i * 4, bits((i + 1).toFloat), 4)
      put(initial, baseB + i * 4, bits(2.0f), 4)
      expected += Expected(baseC + i * 4, bits((i + 3).toFloat), 4)
      expected += Expected(baseE + i * 4, bits((2 * i + 6).toFloat), 4)
    }
    val dependency = Scenario("sequence.add-mul-dependency", configure(shape) ++ Vector(
      macroInst(0, 0, 0), macroInst(0, 0, 2, a = baseC, c = baseE)), initial, expected.result())
    val snapshotExpected = Vector.tabulate(shape.n)(i => Expected(baseC + i * 4, bits((i + 3).toFloat), 4)) :+
      Expected(baseE, bits(2.0f), 4)
    val snapshot = Scenario("sequence.tcsr-snapshot-and-group7", configure(shape) ++
      configure(Shape(1), group = 7) ++ Vector(macroInst(0, 0, 0)) ++ configure(Shape(1)) :+
      macroInst(0, 0, 2, group = 7, c = baseE), initial.clone(), snapshotExpected)
    Vector(dependency, snapshot)
  }

  lazy val all: Vector[Scenario] = elementwise ++ conversionCases ++ mxfp8Cases ++
    sfuCases ++ reduceCases ++ addressingCases ++ sequenceCases
}
