package rvtng.neodma

import chisel3._
import rvtng.utils.URAMRange

object NeoDMAReadSource {
  val dram = 0.U(2.W)
  val uram = 1.U(2.W)
  val padding = 2.U(2.W)
}

class NeoDMASwizzle extends Bundle {
  val s = UInt(8.W)
  val b = UInt(8.W)
  val m = UInt(8.W)
}

class NeoDMATaskControl extends Bundle {
  val block = UInt(8.W)
  val dim0 = UInt(24.W)
  val dim1 = UInt(24.W)
  val dim2 = UInt(24.W)

  val inBlockStride = UInt(28.W)
  val inDim0Stride = UInt(28.W)
  val inDim1Stride = UInt(28.W)
  val inDim2Stride = UInt(28.W)
  val outBlockStride = UInt(28.W)
  val outDim0Stride = UInt(28.W)
  val outDim1Stride = UInt(28.W)
  val outDim2Stride = UInt(28.W)

  val transpose = UInt(3.W)
  val blockPadding = UInt(8.W)
  val requestReadSize = UInt(6.W)
  val paddingValue = UInt(64.W)
  val uramWriteSwizzle = UInt(24.W)
  val uramReadSwizzle = UInt(24.W)

  val requestWriteSize = UInt(6.W)
}

class NeoDMAControl extends NeoDMATaskControl {
  val tableSize = UInt(24.W)
  val tableStride = UInt(28.W)
}

class NeoDMATask(params: NeoDMAParams) extends Bundle {
  val control = new NeoDMATaskControl
  val uramRange = new URAMRange
  val src = UInt(params.addressBits.W)
  val dst = UInt(params.addressBits.W)
  val srcIsDram = Bool()
  val dstIsDram = Bool()
  val notifyCompletion = Bool()
}

class NeoDMASquare(params: NeoDMAParams) extends Bundle {
  val firstId = UInt(params.log2MaxOutStanding.W)
  val rows = UInt(params.rowCountBits.W)
  val transactionCount = UInt(params.rowCountBits.W)
  val transpose = UInt(3.W)
  val requestWriteSize = UInt(6.W)

  val dstBase = UInt(params.addressBits.W)
  val dstStride = UInt(28.W)
  val dstIsDram = Bool()
  val dstSwizzle = new NeoDMASwizzle
  val uramRange = new URAMRange
  val last = Bool()
}

class NeoDMAInputMeta(params: NeoDMAParams) extends Bundle {
  // 前四项保持与旧事务信息存储器相同的语义和排列。
  val requestReadSize = UInt(6.W)
  val paddingValue = Vec(8, UInt(8.W))
  val transpose = UInt(3.W)
  val firstId = UInt(params.log2MaxOutStanding.W)

  // 非对齐输入仅在不转置模式下使用。
  val offset = UInt(params.byteOffsetBits.W)
}

class NeoDMAReadRequest(params: NeoDMAParams) extends Bundle {
  val addr = UInt(params.addressBits.W)
  val beatsMinusOne = UInt(params.burstLenBits.W)
  val firstTransactionId = UInt(params.log2MaxOutStanding.W)
  val meta = new NeoDMAInputMeta(params)
  val source = UInt(2.W)
  val swizzle = new NeoDMASwizzle
  val uramRange = new URAMRange
}

class NeoDMAPhysicalReadRequest(params: NeoDMAParams) extends Bundle {
  val addr = UInt(params.addressBits.W)
  val beatsMinusOne = UInt(params.burstLenBits.W)
  val firstTransactionId = UInt(params.log2MaxOutStanding.W)
  val swizzle = new NeoDMASwizzle
  val uramRange = new URAMRange
}

class NeoDMARawReadTransaction(params: NeoDMAParams) extends Bundle {
  val data = Vec(params.beatBytes, UInt(8.W))
  val id = UInt(params.log2MaxOutStanding.W)
  val padding = Bool()
}

class NeoDMAInputTransaction(params: NeoDMAParams) extends Bundle {
  val data = Vec(params.beatBytes, UInt(8.W))
  val id = UInt(params.log2MaxOutStanding.W)
  val meta = new NeoDMAInputMeta(params)
  val padding = Bool()
}

class NeoDMAROTBInputControl(params: NeoDMAParams) extends Bundle {
  val id = UInt(params.log2MaxOutStanding.W)
  val requestReadSize = UInt(6.W)
  val paddingValue = Vec(8, UInt(8.W))
  val transpose = UInt(3.W)
  val firstId = UInt(params.log2MaxOutStanding.W)
  val offset = UInt(params.byteOffsetBits.W)
  val padding = Bool()
}

class NeoDMAROTBLane extends Bundle {
  val data = UInt(8.W)
  val mask = Bool()
}

class NeoDMAROTBWriteControl(params: NeoDMAParams) extends Bundle {
  val addr = UInt(params.addressBits.W)
  val burstBeats = UInt(params.burstCountBits.W)
  val isDram = Bool()
  val swizzle = new NeoDMASwizzle
  val uramRange = new URAMRange
  val last = Bool()
}

class NeoDMAROTBBufferedBeat(params: NeoDMAParams) extends Bundle {
  val lanes = Vec(params.beatBytes, new NeoDMAROTBLane)
  val amount = UInt(params.byteOffsetBits.W)
  val control = new NeoDMAROTBWriteControl(params)
}

class NeoDMAWriteData(params: NeoDMAParams) extends Bundle {
  val addr = UInt(params.addressBits.W)
  val data = Vec(params.beatBytes, UInt(8.W))
  val mask = UInt(params.beatBytes.W)
  val burstBeats = UInt(params.burstCountBits.W)
  val isDram = Bool()
  val swizzle = new NeoDMASwizzle
  val uramRange = new URAMRange
  val last = Bool()
}

class NeoDMAWriteRequest(params: NeoDMAParams) extends Bundle {
  val addr = UInt(params.addressBits.W)
  val data = Vec(params.beatBytes, UInt(8.W))
  val mask = UInt(params.beatBytes.W)
  val burstBeats = UInt(params.burstCountBits.W)
  val id = UInt(params.log2MaxOutStanding.W)
  val isDram = Bool()
  val swizzle = new NeoDMASwizzle
  val uramRange = new URAMRange
}
