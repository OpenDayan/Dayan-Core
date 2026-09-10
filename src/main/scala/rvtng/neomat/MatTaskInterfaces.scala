package rvtng.neomat

import chisel3._
import rvtng.utils.URAMRange

// Commands shared by ConvTaskGen and the MatExec/MatPostProcess backend.
class DPAScaleLoadInfo(matParams: MatTaskConfig) extends Bundle {
  // Base of one software-packed 8-lane by 4-group owner. MXFP4 binds one
  // payload slot to the complete owner; MXFP8 selects one group.
  val ownerAddr = UInt(matParams.addrWidth.W)
  val ownerId = UInt(matParams.scaleEntryWidth.W)
  val groupSel = UInt(2.W)
  val ownerLast = Bool()
}

class DPALoadCmd(matParams: MatTaskConfig, log2CountXTile: Int) extends Bundle {
  val regId = UInt(log2CountXTile.W)
  val dataType = UInt(NeoMatDataType.width.W)
  val wideK = Bool()
  val addr = UInt(matParams.addrWidth.W)
  val stride = UInt(matParams.addrWidth.W)
  val swizzle = UInt(24.W)
  val uramRange = new URAMRange
  val zeroPad = new ConvAZeroPadMask(matParams)
  val scale = new DPAScaleLoadInfo(matParams)
}

class MatProducerAck(matParams: MatTaskConfig, log2CountXTile: Int) extends Bundle {
  val regId = UInt(log2CountXTile.W)
}

class DPACalcCmd(matParams: MatTaskConfig) extends Bundle {
  val regA = UInt(matParams.log2CountATile.W)
  val regB = UInt(matParams.log2CountBTile.W)
  val regC = UInt(matParams.log2CountCTile.W)
  // Real accumulator slots in the current four-phase systolic cohort.
  // MatExec synthesizes the masked phases without consuming producer or PP
  // resources.
  val cSlotMask = UInt(matParams.countCTile.W)
  val releaseA = Bool() // Release the A tile after its SRAM read is captured.
  val releaseB = Bool() // Release the B tile after its SRAM read is captured.
  val dataType = UInt(NeoMatDataType.width.W)
  val bf16 = Bool()
  val clear = Bool()
  val writeback = Bool()
}

class DPAPostProcessCmd(matParams: MatTaskConfig) extends Bundle {
  val addr = UInt(matParams.addrWidth.W)
  val stride = UInt(matParams.addrWidth.W)
  val swizzle = UInt(24.W)
  val uramRange = new URAMRange
  val clear = Bool() // Skip reading and accumulating the previous C value.
  val last = Bool() // Final store command of the task.
  val slotInCohort = UInt(matParams.log2CountCTile.W)
  val cohortLast = Bool()
  val activeMask = UInt(matParams.countCTile.W)
}
