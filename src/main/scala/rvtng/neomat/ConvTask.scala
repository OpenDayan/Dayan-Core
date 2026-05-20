package rvtng.neomat

import chisel3._

object NeoMatOpType {
  val width = 2
  def gemm: UInt = 0.U(width.W)
  def conv: UInt = 1.U(width.W)
}

object NeoMatDataType {
  val width = 8
  def fp32: UInt = 0.U(width.W)
  def bf16: UInt = 2.U(width.W)
  def fp16: UInt = 3.U(width.W)
  def fp8E4M3: UInt = 4.U(width.W)
  def fp8E5M2: UInt = 5.U(width.W)
  def mxfp8E4M3: UInt = 6.U(width.W)
  def mxfp8E5M2: UInt = 7.U(width.W)
  def isBF16(x: UInt): Bool = x === bf16
  def isFP8(x: UInt): Bool = x === fp8E4M3 || x === fp8E5M2
  def isMXFP8E4M3(x: UInt): Bool = x === mxfp8E4M3
  def isMXFP8E5M2(x: UInt): Bool = x === mxfp8E5M2
  // Current functional MXFP8 support is E4M3-only; E5M2 is a reserved encoding.
  def isMXFP8(x: UInt): Bool = isMXFP8E4M3(x)
}


class ConvTask(params: MatParams) extends Bundle {
  val dataType = UInt(NeoMatDataType.width.W)
  val bf16 = Bool()
  val mma = Bool()

  val aBaseAddr = UInt(params.addrWidth.W)
  val bBaseAddr = UInt(params.addrWidth.W)
  val cBaseAddr = UInt(params.addrWidth.W)

  val scaleEnable = Bool()
  val aScaleBaseAddr = UInt(params.addrWidth.W)
  val bScaleBaseAddr = UInt(params.addrWidth.W)
  val scaleWiStride = UInt(params.addrWidth.W)
  val scaleHiStride = UInt(params.addrWidth.W)
  val scaleWkStride = UInt(params.addrWidth.W)
  val scaleHkStride = UInt(params.addrWidth.W)
  val scaleCoStride = UInt(params.addrWidth.W)

  val hiStride = UInt(params.addrWidth.W)
  val wiStride = UInt(params.addrWidth.W)

  val coStride = UInt(params.addrWidth.W)
  val hkStride = UInt(params.addrWidth.W)
  val wkStride = UInt(params.addrWidth.W)

  val hoStride = UInt(params.addrWidth.W)
  val woStride = UInt(params.addrWidth.W)

  val taskHi = UInt(params.MNKWidth.W)
  val taskWi = UInt(params.MNKWidth.W)
  val taskCi = UInt(params.MNKWidth.W)
  val taskCo = UInt(params.MNKWidth.W)
  val taskHk = UInt(params.MNKWidth.W)
  val taskWk = UInt(params.MNKWidth.W)
  val taskHo = UInt(params.MNKWidth.W)
  val taskWo = UInt(params.MNKWidth.W)

  val strideH = UInt(params.MNKWidth.W)
  val strideW = UInt(params.MNKWidth.W)
  val dilationH = UInt(params.MNKWidth.W)
  val dilationW = UInt(params.MNKWidth.W)
  val padU = UInt(params.MNKWidth.W)
  val padL = UInt(params.MNKWidth.W)

  val ASwizzleMBS = UInt(24.W)
  val BSwizzleMBS = UInt(24.W)
  val CSwizzleMBS = UInt(24.W)
  val persistentMode = UInt(2.W)
}


class ConvAZeroPadMask(params: MatParams) extends Bundle {
  val hiValid = Bool()
  val wiValidMask = UInt(params.cM.W)
}

class ConvAProducerTaskGenCmd(params: MatParams) extends Bundle {
  val dataType = UInt(NeoMatDataType.width.W)
  val bf16 = Bool()
  val addr = UInt(params.addrWidth.W)
  val scaleEnable = Bool()
  val scaleBaseAddr = UInt(params.addrWidth.W)
  val scaleWiStride = UInt(params.addrWidth.W)
  val scaleHiStride = UInt(params.addrWidth.W)
  val hiStride = UInt(params.addrWidth.W)
  val wiStride = UInt(params.addrWidth.W)
  val swizzle = UInt(24.W)

  val taskHi = UInt(params.MNKWidth.W)
  val taskWi = UInt(params.MNKWidth.W)
  val taskCi = UInt(params.MNKWidth.W)
  val taskHk = UInt(params.MNKWidth.W)
  val taskWk = UInt(params.MNKWidth.W)
  val taskHo = UInt(params.MNKWidth.W)
  val taskWo = UInt(params.MNKWidth.W)

  val strideH = UInt(params.MNKWidth.W)
  val strideW = UInt(params.MNKWidth.W)
  val dilationH = UInt(params.MNKWidth.W)
  val dilationW = UInt(params.MNKWidth.W)
  val padU = UInt(params.MNKWidth.W)
  val padL = UInt(params.MNKWidth.W)
}

class ConvBProducerTaskGenCmd(params: MatParams) extends Bundle {
  val dataType = UInt(NeoMatDataType.width.W)
  val bf16 = Bool()
  val addr = UInt(params.addrWidth.W)
  val scaleEnable = Bool()
  val scaleBaseAddr = UInt(params.addrWidth.W)
  val scaleWkStride = UInt(params.addrWidth.W)
  val scaleHkStride = UInt(params.addrWidth.W)
  val scaleCoStride = UInt(params.addrWidth.W)
  val coStride = UInt(params.addrWidth.W)
  val hkStride = UInt(params.addrWidth.W)
  val wkStride = UInt(params.addrWidth.W)
  val swizzle = UInt(24.W)

  val taskCi = UInt(params.MNKWidth.W)
  val taskCo = UInt(params.MNKWidth.W)
  val taskHk = UInt(params.MNKWidth.W)
  val taskWk = UInt(params.MNKWidth.W)
  val taskHo = UInt(params.MNKWidth.W)
  val taskWo = UInt(params.MNKWidth.W)
}

class ConvConsumerTaskGenCmd(params: MatParams) extends Bundle {
  val dataType = UInt(NeoMatDataType.width.W)
  val bf16 = Bool()

  val taskCi = UInt(params.MNKWidth.W)
  val taskCo = UInt(params.MNKWidth.W)
  val taskHk = UInt(params.MNKWidth.W)
  val taskWk = UInt(params.MNKWidth.W)
  val taskHo = UInt(params.MNKWidth.W)
  val taskWo = UInt(params.MNKWidth.W)
}

class ConvPostProcessTaskGenCmd(params: MatParams) extends Bundle {
  val addr = UInt(params.addrWidth.W)
  val hoStride = UInt(params.addrWidth.W)
  val woStride = UInt(params.addrWidth.W)
  val swizzle = UInt(24.W)

  val taskCi = UInt(params.MNKWidth.W)
  val taskCo = UInt(params.MNKWidth.W)
  val taskHk = UInt(params.MNKWidth.W)
  val taskWk = UInt(params.MNKWidth.W)
  val taskHo = UInt(params.MNKWidth.W)
  val taskWo = UInt(params.MNKWidth.W)

  val accumulate = Bool()
}
