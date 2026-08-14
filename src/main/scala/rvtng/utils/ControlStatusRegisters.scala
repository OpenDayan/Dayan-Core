package rvtng.utils

import chisel3._
import chisel3.util._
import rvtng.top.{TensorInst, TensorResp}

class ContextTCSRMap extends Bundle {
  val tcsrCnt = UInt(4.W)
  val tcsrBase = UInt(6.W)
}

class ContextTMapSelect extends Bundle {
  val lsu = Bool()
  val mat = Bool()
  val vec = Bool()
  val macroUnit = Bool()
}

class Context extends Bundle {
  val uramLo = UInt(8.W)
  val uramHi = UInt(8.W)
  val lsuTMap = new ContextTCSRMap
  val matTMap = new ContextTCSRMap
  val vecTMap = new ContextTCSRMap
  val macroTMap = new ContextTCSRMap
}

object Context {
  val address = 0x010
  val logicalTcsrGroups = 8
  val width = 56

  private def tcsrMapValue(count: Int, base: Int): BigInt =
    BigInt(count) | (BigInt(base) << 4)

  val defaultValue: BigInt =
    (BigInt(48) << 8) |
      (tcsrMapValue(count = 8, base = 0) << 16) |
      (tcsrMapValue(count = 8, base = 0) << 26) |
      (tcsrMapValue(count = 1, base = 0) << 36) |
      (tcsrMapValue(count = 8, base = 0) << 46)

  def default: Context = decode(defaultValue.U(64.W))

  // Bits 55:0 hold MACRO, VEC, MAT, LSU maps, URAMHi, and URAMLo in that order.
  def decode(data: UInt): Context = {
    require(data.getWidth >= width, s"Context write data must be at least $width bits")
    val context = Wire(new Context)
    context.uramLo := data(7, 0)
    context.uramHi := data(15, 8)
    context.lsuTMap.tcsrCnt := data(19, 16)
    context.lsuTMap.tcsrBase := data(25, 20)
    context.matTMap.tcsrCnt := data(29, 26)
    context.matTMap.tcsrBase := data(35, 30)
    context.vecTMap.tcsrCnt := data(39, 36)
    context.vecTMap.tcsrBase := data(45, 40)
    context.macroTMap.tcsrCnt := data(49, 46)
    context.macroTMap.tcsrBase := data(55, 50)
    context
  }

  def encode(context: Context): UInt = Cat(
    0.U((64 - width).W),
    context.macroTMap.tcsrBase,
    context.macroTMap.tcsrCnt,
    context.vecTMap.tcsrBase,
    context.vecTMap.tcsrCnt,
    context.matTMap.tcsrBase,
    context.matTMap.tcsrCnt,
    context.lsuTMap.tcsrBase,
    context.lsuTMap.tcsrCnt,
    context.uramHi,
    context.uramLo
  )
}

/**
  * Generic Control Status Registers module
  * @param tcsrBanks Number of physical TCSR banks
  * @param csrPrototype CSR storage bundle prototype
  * @param enableCksum Enable checksum register at subAddr 31
  * @tparam T Type of CSR storage bundle
  */
class ControlStatusRegistersCore[T <: Bundle](
  val tcsrBanks: Int,
  val csrPrototype: T,
  val enableCksum: Boolean = false
) extends Module {
  require(tcsrBanks >= Context.logicalTcsrGroups && tcsrBanks <= 64)
  require(isPow2(tcsrBanks), "TCSR bank count must be a power of two")

  private val logicalGroupBits = log2Ceil(Context.logicalTcsrGroups)
  private val physicalGroupBits = log2Ceil(tcsrBanks)

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))

  val groupCtrlAddr = IO(Input(UInt(logicalGroupBits.W)))
  val groupCtrlOut = IO(Output(csrPrototype.cloneType))

  val contextTMapSelect = IO(Input(new ContextTMapSelect))
  val context = IO(Output(new Context))

  private val contextReg = RegInit(Context.default)
  context := contextReg

  private val selectedTMap = Mux1H(Seq(
    contextTMapSelect.lsu -> contextReg.lsuTMap,
    contextTMapSelect.mat -> contextReg.matTMap,
    contextTMapSelect.vec -> contextReg.vecTMap,
    contextTMapSelect.macroUnit -> contextReg.macroTMap
  ))
  chisel3.assert(PopCount(contextTMapSelect.asUInt) === 1.U)

  private val instRespRaw = Wire(DecoupledIO(new TensorResp))
  instResp <> Queue(instRespRaw, 2, false, false)

  private val read = instReq.bits.instWord(12)
  private val rd = instReq.bits.instWord(11, 7)
  private val addr = instReq.bits.instWord(22, 13)
  private val logicalGroup = addr(7, 5)
  private val subAddr = addr(4, 0)
  private val isContext = instReq.bits.instWord(26, 23) === 0.U && addr === Context.address.U
  private val writeFire = instReq.fire && !read
  private val tcsrWriteFire = writeFire && !isContext

  private val requestPhysicalGroupWide = logicalGroup +& selectedTMap.tcsrBase
  private val requestPhysicalGroup = requestPhysicalGroupWide(physicalGroupBits - 1, 0)
  private val fetchPhysicalGroupWide = groupCtrlAddr +& selectedTMap.tcsrBase
  private val fetchPhysicalGroup = fetchPhysicalGroupWide(physicalGroupBits - 1, 0)

  instReq.ready := !read || instRespRaw.ready

  instRespRaw.bits.rd := rd
  instRespRaw.bits.data := 0.U
  instRespRaw.valid := instReq.valid && read

  when(isContext) {
    instRespRaw.bits.data := Context.encode(contextReg)
  }

  when(writeFire && isContext) {
    contextReg := Context.decode(instReq.bits.rdData)
  }

  private val cksumArray = if (enableCksum) {
    Some(VecInit.tabulate(tcsrBanks)(i => {
      val writeCount = RegInit(0.U(20.W))
      when(tcsrWriteFire && i.U === requestPhysicalGroup) {
        writeCount := writeCount + 1.U
      }
      writeCount
    }))
  } else {
    None
  }

  csrPrototype.elements.toSeq.reverse.zipWithIndex.foreach {
    case ((name, fieldGen), idx) =>
      val mem = Mem(tcsrBanks, fieldGen)
      groupCtrlOut.elements(name) := mem(fetchPhysicalGroup)
      when(!isContext && subAddr === idx.U) {
        instRespRaw.bits.data := mem(requestPhysicalGroup)
        when(tcsrWriteFire) {
          mem(requestPhysicalGroup) := instReq.bits.rdData
        }
      }
  }

  when(!isContext && enableCksum.B && subAddr === 31.U) {
    cksumArray.foreach(array => instRespRaw.bits.data := array(requestPhysicalGroup))
  }
}
