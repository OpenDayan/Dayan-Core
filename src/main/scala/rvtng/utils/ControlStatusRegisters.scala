package rvtng.utils

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.top.{TensorInst, TensorResp}

/**
  * Generic Control Status Registers module
  * @param tcsrBanks Number of TCSR banks
  * @param csrPrototype CSR storage bundle prototype
  * @param enableCksum Enable checksum register at subAddr 31
  * @tparam T Type of CSR storage bundle
  */
class ControlStatusRegistersCore[T <: Bundle](
  val tcsrBanks: Int,
  val csrPrototype: T,
  val enableCksum: Boolean = false
) extends Module {
  val instReq = IO(Flipped(Decoupled(new TensorInst())))
  val instResp = IO(Decoupled(new TensorResp()))

  // Group control interface - raw signals
  val groupCtrlAddr = IO(Input(UInt(log2Ceil(tcsrBanks).W)))
  val groupCtrlOut = IO(Output(csrPrototype.cloneType))

  private val instRespRaw = Wire(DecoupledIO(new TensorResp()))
  instResp <> Queue(instRespRaw, 2, false, false)

  private val instDecode = new Bundle {
    val re      = instReq.valid &  instReq.bits.instWord(12)
    val we      = instReq.valid & !instReq.bits.instWord(12)
    val rd      = instReq.bits.instWord(11,  7)
    val addr    = instReq.bits.instWord(22, 13)
    val bank    = addr(9, 5)
    val wData   = instReq.bits.rdData
    val subAddr = addr(4, 0)
  }
  instReq.ready := instRespRaw.ready | !instDecode.re

  instRespRaw.bits.rd  := instDecode.rd
  instRespRaw.bits.data := DontCare

  instRespRaw.valid    := instReq.valid & instDecode.re

  // Checksum array (optional)
  private val cksumArray = if (enableCksum) {
    Some(VecInit.tabulate(tcsrBanks)(i => {
      val wSum = RegInit(0.U(20.W))
      when(instDecode.we && i.U === instDecode.bank) {
        wSum := wSum + 1.U
      }
      wSum
    }))
  } else {
    None
  }

  when(enableCksum.B && instDecode.subAddr === 31.U) {
    cksumArray.foreach(arr => instRespRaw.bits.data := arr(instDecode.bank(log2Ceil(tcsrBanks) - 1, 0)))
  }

  // CSR storage elements
  csrPrototype.elements.toSeq.reverse.zipWithIndex.foreach {
    case ((name, fieldGen), idx) =>
      val mem = Module(new RF1R1RWAsyncRamGen(log2Ceil(tcsrBanks), 0, fieldGen))
      mem.raddr := groupCtrlAddr
      groupCtrlOut.elements(name) := mem.rdata
      mem.waddr := instDecode.bank
      mem.we    := instDecode.we & instDecode.subAddr === idx.U
      mem.wdata := instDecode.wData
      when(instDecode.subAddr === idx.U) {
        instRespRaw.bits.data := mem.rwdata
      }
  }
}
