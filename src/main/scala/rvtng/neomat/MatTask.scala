package rvtng.neomat

import chisel3._
import chisel3.util._
import rvtng.utils.URAMRange

object NeoMatDataType {
  val width = 16
  val operandWidth = 6
  val baseWidth = 5

  // Legacy single-format encodings.  EXT=0 maps each supported value to equal
  // A and B operand descriptors below.
  def fp32: UInt = 0x00.U(width.W)
  def bf16: UInt = 0x02.U(width.W)
  def fp16: UInt = 0x03.U(width.W)
  def fp8E4M3: UInt = 0x04.U(width.W)
  def fp8E5M2: UInt = 0x05.U(width.W)
  def mxfp8E4M3: UInt = 0x06.U(width.W)
  def mxfp8E5M2: UInt = 0x07.U(width.W)
  def fp4: UInt = 0x08.U(width.W)
  def mxfp4: UInt = 0x09.U(width.W)
  def sint8: UInt = 0x14.U(width.W)
  def uint8: UInt = 0x15.U(width.W)
  def sint4: UInt = 0x18.U(width.W)
  def uint4: UInt = 0x19.U(width.W)

  // Paired-mode BaseFormat values.
  def e0m7Base: UInt = 0x00.U(baseWidth.W)
  def e1m6Base: UInt = 0x01.U(baseWidth.W)
  def e2m5Base: UInt = 0x02.U(baseWidth.W)
  def e3m4Base: UInt = 0x03.U(baseWidth.W)
  def e4m3Base: UInt = 0x04.U(baseWidth.W)
  def e5m2Base: UInt = 0x05.U(baseWidth.W)
  def e6m1Base: UInt = 0x06.U(baseWidth.W)
  def sint8Base: UInt = 0x08.U(baseWidth.W)
  def uint8Base: UInt = 0x09.U(baseWidth.W)
  def tf16Base: UInt = 0x0a.U(baseWidth.W)
  def tf32Base: UInt = 0x10.U(baseWidth.W)
  def fp16Base: UInt = 0x11.U(baseWidth.W)
  def bf16Base: UInt = 0x12.U(baseWidth.W)
  def fp4Base: UInt = 0x18.U(baseWidth.W)
  def sint4Base: UInt = 0x19.U(baseWidth.W)
  def uint4Base: UInt = 0x1a.U(baseWidth.W)

  def operand(baseFormat: UInt, mx: Bool = false.B): UInt =
    Cat(mx, baseFormat(baseWidth - 1, 0))

  def paired(aType: UInt, bType: UInt): UInt =
    Cat(1.U(1.W), 0.U(3.W), bType(operandWidth - 1, 0),
      aType(operandWidth - 1, 0))

  def pairedBases(aBase: UInt, bBase: UInt,
                  aMX: Bool = false.B, bMX: Bool = false.B): UInt =
    paired(operand(aBase, aMX), operand(bBase, bMX))

  private def legacyOperand(x: UInt): UInt = MuxLookup(x, 0.U(operandWidth.W))(Seq(
    0x02.U -> operand(bf16Base),
    0x03.U -> operand(fp16Base),
    0x04.U -> operand(e4m3Base),
    0x05.U -> operand(e5m2Base),
    0x06.U -> operand(e4m3Base, true.B),
    0x07.U -> operand(e5m2Base, true.B),
    0x08.U -> operand(fp4Base),
    0x09.U -> operand(fp4Base, true.B),
    0x14.U -> operand(sint8Base),
    0x15.U -> operand(uint8Base),
    0x18.U -> operand(sint4Base),
    0x19.U -> operand(uint4Base)
  ))

  def extended(x: UInt): Bool = x(15)
  def version(x: UInt): UInt = x(14, 12)
  def aType(x: UInt): UInt = Mux(extended(x), x(5, 0), legacyOperand(x(7, 0)))
  def bType(x: UInt): UInt = Mux(extended(x), x(11, 6), legacyOperand(x(7, 0)))

  def baseFormat(x: UInt): UInt = x(4, 0)
  def usesMX(x: UInt): Bool = x(5)
  def is8BitClass(x: UInt): Bool = !baseFormat(x)(4)
  def is16BitClass(x: UInt): Bool = baseFormat(x)(4, 3) === 0x2.U
  def is4BitClass(x: UInt): Bool = baseFormat(x)(4, 3) === 0x3.U
  def sameClass(a: UInt, b: UInt): Bool =
    (is8BitClass(a) && is8BitClass(b)) ||
      (is16BitClass(a) && is16BitClass(b)) ||
      (is4BitClass(a) && is4BitClass(b))

  def isE4M3(x: UInt): Bool = baseFormat(x) === e4m3Base
  def isE5M2(x: UInt): Bool = baseFormat(x) === e5m2Base
  def isSInt8(x: UInt): Bool = baseFormat(x) === sint8Base
  def isUInt8(x: UInt): Bool = baseFormat(x) === uint8Base
  def isINT8(x: UInt): Bool = isSInt8(x) || isUInt8(x)
  def isTF16(x: UInt): Bool = baseFormat(x) === tf16Base
  def isTF32Operand(x: UInt): Bool = baseFormat(x) === tf32Base
  def isFP16Operand(x: UInt): Bool = baseFormat(x) === fp16Base
  def isBF16Operand(x: UInt): Bool = baseFormat(x) === bf16Base
  def isFP4(x: UInt): Bool = baseFormat(x) === fp4Base
  def isSInt4(x: UInt): Bool = baseFormat(x) === sint4Base
  def isUInt4(x: UInt): Bool = baseFormat(x) === uint4Base
  def isINT4(x: UInt): Bool = isSInt4(x) || isUInt4(x)
  def isAllocatedOperand(x: UInt): Bool = {
    val base = baseFormat(x)
    (base <= e6m1Base) || base === sint8Base || base === uint8Base ||
      base === tf16Base || base === tf32Base || base === fp16Base ||
      base === bf16Base || base === fp4Base || base === sint4Base ||
      base === uint4Base
  }

  // Formats with an implemented unpack/compute path.  Allocated formats not in
  // this set are rejected at task admission rather than entering a wrong mode.
  def isSupportedOperand(x: UInt): Bool = {
    val supportedBase = isE4M3(x) || isE5M2(x) || isINT8(x) || isTF16(x) ||
      isTF32Operand(x) || isFP16Operand(x) || isBF16Operand(x) || isFP4(x) || isINT4(x)
    supportedBase && (!is16BitClass(x) || !usesMX(x))
  }

  private def isAllocatedLegacy(code: UInt): Bool =
    code === 0x00.U || code === 0x02.U || code === 0x03.U ||
      code === 0x04.U || code === 0x05.U || code === 0x06.U ||
      code === 0x07.U || code === 0x08.U || code === 0x09.U ||
      code === 0x10.U || code === 0x11.U || code === 0x12.U ||
      code === 0x13.U || code === 0x14.U || code === 0x15.U ||
      code === 0x18.U || code === 0x19.U

  private def isSupportedLegacy(code: UInt): Bool =
    code === 0x02.U || code === 0x03.U || code === 0x04.U ||
      code === 0x05.U || code === 0x06.U || code === 0x07.U ||
      code === 0x08.U || code === 0x09.U || code === 0x14.U ||
      code === 0x15.U || code === 0x18.U || code === 0x19.U

  def isAllocated(x: UInt): Bool = Mux(extended(x),
    version(x) === 0.U && isAllocatedOperand(aType(x)) &&
      isAllocatedOperand(bType(x)) && sameClass(aType(x), bType(x)),
    x(14, 8) === 0.U && isAllocatedLegacy(x(7, 0)))

  def isSupported(x: UInt): Bool = Mux(extended(x),
    version(x) === 0.U && isSupportedOperand(aType(x)) &&
      isSupportedOperand(bType(x)) && sameClass(aType(x), bType(x)),
    x(14, 8) === 0.U && isSupportedLegacy(x(7, 0)))

  // Compatibility helpers for code and tests that operate on a complete
  // DataType value rather than one normalized operand descriptor.
  def isBF16(x: UInt): Bool = isBF16Operand(aType(x)) && isBF16Operand(bType(x))
  def isFP16(x: UInt): Bool = isFP16Operand(aType(x)) && isFP16Operand(bType(x))
  def is16BitFloat(x: UInt): Bool =
    is16BitClass(aType(x)) && is16BitClass(bType(x))
  def isFP8(x: UInt): Bool =
    (isE4M3(aType(x)) || isE5M2(aType(x))) &&
      (isE4M3(bType(x)) || isE5M2(bType(x))) &&
      !usesMX(aType(x)) && !usesMX(bType(x))
  def isFP4Like(x: UInt): Bool = is4BitClass(aType(x)) && is4BitClass(bType(x))
  def is4BitK(x: UInt): Bool = isFP4Like(x)
  def isMXFP8E4M3(x: UInt): Bool =
    isE4M3(aType(x)) && isE4M3(bType(x)) &&
      usesMX(aType(x)) && usesMX(bType(x))
  def isMXFP8E5M2(x: UInt): Bool =
    isE5M2(aType(x)) && isE5M2(bType(x)) &&
      usesMX(aType(x)) && usesMX(bType(x))
  def isMXFP8(x: UInt): Bool =
    is8BitClass(aType(x)) && is8BitClass(bType(x)) &&
      (usesMX(aType(x)) || usesMX(bType(x)))
  def isMXFP4(x: UInt): Bool =
    is4BitClass(aType(x)) && is4BitClass(bType(x)) &&
      (usesMX(aType(x)) || usesMX(bType(x)))

  // TF16 keeps the 8-bit operation-class geometry but stores each element in
  // a 16-bit container.  TF32 has the same double-read requirement relative
  // to its 16-bit-class compute atom.  Keep this orthogonal to class decode.
  def needsDoubleStorageRead(x: UInt): Bool = isTF16(x) || isTF32Operand(x)
}


class MatTask(matParams: MatTaskConfig) extends Bundle {
  val dataType = UInt(NeoMatDataType.width.W)
  val bf16 = Bool()
  val mma = Bool()

  val aBaseAddr = UInt(matParams.addrWidth.W)
  val bBaseAddr = UInt(matParams.addrWidth.W)
  val cBaseAddr = UInt(matParams.addrWidth.W)

  val aScaleBaseAddr = UInt(matParams.addrWidth.W)
  val bScaleBaseAddr = UInt(matParams.addrWidth.W)
  val aScaleBlockStride = UInt(matParams.addrWidth.W)
  val bScaleBlockStride = UInt(matParams.addrWidth.W)

  val hiStride = UInt(matParams.addrWidth.W)
  val wiStride = UInt(matParams.addrWidth.W)

  val coStride = UInt(matParams.addrWidth.W)
  val hkStride = UInt(matParams.addrWidth.W)
  val wkStride = UInt(matParams.addrWidth.W)

  val hoStride = UInt(matParams.addrWidth.W)
  val woStride = UInt(matParams.addrWidth.W)

  // Task dimensions are inclusive last indices (size - 1); taskCi is in logical elements.
  val taskHi = UInt(matParams.MNKWidth.W)
  val taskWi = UInt(matParams.MNKWidth.W)
  val taskCi = UInt(matParams.MNKWidth.W)
  val taskCo = UInt(matParams.MNKWidth.W)
  val taskHk = UInt(matParams.MNKWidth.W)
  val taskWk = UInt(matParams.MNKWidth.W)
  val taskHo = UInt(matParams.MNKWidth.W)
  val taskWo = UInt(matParams.MNKWidth.W)

  val strideH = UInt(matParams.tcsr.convCtrlWidth.W)
  val strideW = UInt(matParams.tcsr.convCtrlWidth.W)
  val dilationH = UInt(matParams.tcsr.convCtrlWidth.W)
  val dilationW = UInt(matParams.tcsr.convCtrlWidth.W)
  val padU = UInt(matParams.tcsr.convCtrlWidth.W)
  val padL = UInt(matParams.tcsr.convCtrlWidth.W)
  val strideDilationH = UInt(matParams.addrWidth.W)
  val strideDilationW = UInt(matParams.addrWidth.W)

  val ASwizzleMBS = UInt(24.W)
  val BSwizzleMBS = UInt(24.W)
  val CSwizzleMBS = UInt(24.W)
  val uramRange = new URAMRange
  val persistentMode = UInt(2.W)
}


class ConvAZeroPadMask(matParams: MatTaskConfig) extends Bundle {
  val hiValid = Bool()
  val wiValidMask = UInt(matParams.cM.W)
}

class MatAProducerTaskGenCmd(matParams: MatTaskConfig) extends Bundle {
  val dataType = UInt(NeoMatDataType.width.W)
  val bf16 = Bool()
  val addr = UInt(matParams.addrWidth.W)
  val scaleBaseAddr = UInt(matParams.addrWidth.W)
  val scaleBlockStride = UInt(matParams.addrWidth.W)
  val hiStride = UInt(matParams.addrWidth.W)
  val wiStride = UInt(matParams.addrWidth.W)
  val swizzle = UInt(24.W)
  val uramRange = new URAMRange

  // Task dimensions are inclusive last indices (size - 1); taskCi is in logical elements.
  val taskHi = UInt(matParams.MNKWidth.W)
  val taskWi = UInt(matParams.MNKWidth.W)
  val taskCi = UInt(matParams.MNKWidth.W)
  val taskHk = UInt(matParams.MNKWidth.W)
  val taskWk = UInt(matParams.MNKWidth.W)
  val taskHo = UInt(matParams.MNKWidth.W)
  val taskWo = UInt(matParams.MNKWidth.W)

  val strideH = UInt(matParams.tcsr.convCtrlWidth.W)
  val strideW = UInt(matParams.tcsr.convCtrlWidth.W)
  val dilationH = UInt(matParams.tcsr.convCtrlWidth.W)
  val dilationW = UInt(matParams.tcsr.convCtrlWidth.W)
  val padU = UInt(matParams.tcsr.convCtrlWidth.W)
  val padL = UInt(matParams.tcsr.convCtrlWidth.W)
  val strideDilationH = UInt(matParams.addrWidth.W)
  val strideDilationW = UInt(matParams.addrWidth.W)
}

class MatBProducerTaskGenCmd(matParams: MatTaskConfig) extends Bundle {
  val dataType = UInt(NeoMatDataType.width.W)
  val bf16 = Bool()
  val addr = UInt(matParams.addrWidth.W)
  val scaleBaseAddr = UInt(matParams.addrWidth.W)
  val scaleBlockStride = UInt(matParams.addrWidth.W)
  val coStride = UInt(matParams.addrWidth.W)
  val hkStride = UInt(matParams.addrWidth.W)
  val wkStride = UInt(matParams.addrWidth.W)
  val swizzle = UInt(24.W)
  val uramRange = new URAMRange

  // Task dimensions are inclusive last indices (size - 1); taskCi is in logical elements.
  val taskCi = UInt(matParams.MNKWidth.W)
  val taskCo = UInt(matParams.MNKWidth.W)
  val taskHk = UInt(matParams.MNKWidth.W)
  val taskWk = UInt(matParams.MNKWidth.W)
  val taskHo = UInt(matParams.MNKWidth.W)
  val taskWo = UInt(matParams.MNKWidth.W)
}

class MatConsumerTaskGenCmd(matParams: MatTaskConfig) extends Bundle {
  val dataType = UInt(NeoMatDataType.width.W)
  val bf16 = Bool()

  // Task dimensions are inclusive last indices (size - 1); taskCi is in logical elements.
  val taskCi = UInt(matParams.MNKWidth.W)
  val taskCo = UInt(matParams.MNKWidth.W)
  val taskHk = UInt(matParams.MNKWidth.W)
  val taskWk = UInt(matParams.MNKWidth.W)
  val taskHo = UInt(matParams.MNKWidth.W)
  val taskWo = UInt(matParams.MNKWidth.W)
}

class MatPostProcessTaskGenCmd(matParams: MatTaskConfig) extends Bundle {
  val dataType = UInt(NeoMatDataType.width.W)
  val addr = UInt(matParams.addrWidth.W)
  val hoStride = UInt(matParams.addrWidth.W)
  val woStride = UInt(matParams.addrWidth.W)
  val swizzle = UInt(24.W)
  val uramRange = new URAMRange

  // Task dimensions are inclusive last indices (size - 1); taskCi is in logical elements.
  val taskCi = UInt(matParams.MNKWidth.W)
  val taskCo = UInt(matParams.MNKWidth.W)
  val taskHk = UInt(matParams.MNKWidth.W)
  val taskWk = UInt(matParams.MNKWidth.W)
  val taskHo = UInt(matParams.MNKWidth.W)
  val taskWo = UInt(matParams.MNKWidth.W)

  val accumulate = Bool()
}
