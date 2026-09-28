package rvtng.neomat

import chisel3._
import chisel3.util._
import rvtng.top.{TensorInst, TensorResp}
import rvtng.utils.{Context, ControlStatusRegistersCore}

class MatCSRStorage(matParams: MatTaskConfig) extends Bundle {
  // GEMM and Conv dimensions are inclusive logical last indices (size - 1).
  // Zero encodes one element; all ones encodes 2^mnkWidth elements, not an empty task.
  // spec Table 4.1 对应的新寄存器实现，用别名保留原有命名
  val C = UInt(matParams.tcsr.mnkWidth.W)                // offset 0
  val Wi = UInt(matParams.tcsr.mnkWidth.W)               // offset 1
  val Hi = UInt(matParams.tcsr.mnkWidth.W)               // offset 2
  val Wo = UInt(matParams.tcsr.mnkWidth.W)               // offset 3
  val Ho = UInt(matParams.tcsr.mnkWidth.W)               // offset 4
  val Wk = UInt(matParams.tcsr.mnkWidth.W)               // offset 5
  val Hk = UInt(matParams.tcsr.mnkWidth.W)               // offset 6
  val Co = UInt(matParams.tcsr.mnkWidth.W)               // offset 7
  val WiStride = UInt(matParams.tcsr.strideWidth.W)        // offset 8
  val HiStride = UInt(matParams.tcsr.strideWidth.W)        // offset 9
  val WkStride = UInt(matParams.tcsr.strideWidth.W)        // offset 10
  val HkStride = UInt(matParams.tcsr.strideWidth.W)        // offset 11
  val CoStride = UInt(matParams.tcsr.strideWidth.W)        // offset 12
  val WoStride = UInt(matParams.tcsr.strideWidth.W)        // offset 13
  val HoStride = UInt(matParams.tcsr.strideWidth.W)        // offset 14
  val ISwizzleMBS = UInt(24.W)                   // offset 15
  val KSwizzleMBS = UInt(24.W)                   // offset 16
  val OSwizzleMBS = UInt(24.W)                   // offset 17
  val DataType = UInt(NeoMatDataType.width.W)    // offset 18
  val AScaleBlockStride = UInt(matParams.tcsr.strideWidth.W) // offset 19
  val Reserved20 = UInt(matParams.tcsr.strideWidth.W)        // offset 20
  val Reserved21 = UInt(matParams.tcsr.strideWidth.W)        // offset 21
  val Reserved22 = UInt(matParams.tcsr.strideWidth.W)        // offset 22
  val BScaleBlockStride = UInt(matParams.tcsr.strideWidth.W) // offset 23
  val PadL = UInt(matParams.tcsr.convCtrlWidth.W)             // offset 24
  val PadU = UInt(matParams.tcsr.convCtrlWidth.W)             // offset 25
  val DilationW = UInt(matParams.tcsr.convCtrlWidth.W)        // offset 26
  val DilationH = UInt(matParams.tcsr.convCtrlWidth.W)        // offset 27
  val StrideW = UInt(matParams.tcsr.convCtrlWidth.W)          // offset 28
  val StrideH = UInt(matParams.tcsr.convCtrlWidth.W)          // offset 29
  val StrideDilationW = UInt(matParams.tcsr.strideWidth.W) // offset 30
  val StrideDilationH = UInt(matParams.tcsr.strideWidth.W) // offset 31

  // GEMM aliase
  def K: UInt = C
  def M: UInt = Wo
  def N: UInt = Co
  def AStride: UInt = WiStride
  def BStride: UInt = CoStride
  def CStride: UInt = WoStride
  def ASwizzleMBS: UInt = ISwizzleMBS
  def BSwizzleMBS: UInt = KSwizzleMBS
  def CSwizzleMBS: UInt = OSwizzleMBS
  // CONV aliase
  def taskCi: UInt = C
  def taskWi: UInt = Wi
  def taskHi: UInt = Hi
  def taskWo: UInt = Wo
  def taskHo: UInt = Ho
  def taskWk: UInt = Wk
  def taskHk: UInt = Hk
  def taskCo: UInt = Co
  def wiStride: UInt = WiStride
  def hiStride: UInt = HiStride
  def wkStride: UInt = WkStride
  def hkStride: UInt = HkStride
  def coStride: UInt = CoStride
  def woStride: UInt = WoStride
  def hoStride: UInt = HoStride
  def padL: UInt = PadL
  def padU: UInt = PadU
  def dilationW: UInt = DilationW
  def dilationH: UInt = DilationH
  def strideW: UInt = StrideW
  def strideH: UInt = StrideH
  def strideDilationW: UInt = StrideDilationW
  def strideDilationH: UInt = StrideDilationH
}

class MatCSRGroupFetchIF(matParams: MatTaskConfig) extends Bundle {
  val addr = Input(UInt(log2Ceil(Context.logicalTcsrGroups).W))
  val read = Input(Bool())
  val info = Input(UInt(32.W))
  val ctrl = Output(new MatCSRStorage(matParams))
}

/*
* 需求：
*    Mat 模块的 TCSR。由 MatTop 读取配置并构造 MatTaskGen 命令，同时接收指令直接控制。
*
* 端口：
*    张量指令请求接口：流式接口，用于接收 TCSR 读 / 写请求
*    张量指令返回接口：流式接口，用于返回 TCSR 请求结果（如果有）
*    组配置端口：1R，读取一组张量配置信息，供指令发射逻辑逻辑使用。
* */
class MatControlStatusRegisters(matParams: MatTaskConfig) extends Module {
  val io = IO(new Bundle{
      val instReq = Flipped(Decoupled(new TensorInst()))
      val instResp = Decoupled(new TensorResp())
      val sel = new MatCSRGroupFetchIF(matParams)
      val context = Output(new Context)
  })

  private val csr = Module(new ControlStatusRegistersCore(
    tcsrBanks = matParams.tcsrBanks,
    csrPrototype = new MatCSRStorage(matParams),
    tcsrAccessErrorName = "neomat_tcsr_access_error",
    enableCksum = false
  ))

  csr.instReq <> io.instReq
  io.instResp <> csr.instResp

  csr.groupCtrlAddr := io.sel.addr
  csr.groupCtrlRead.valid := io.sel.read
  csr.groupCtrlRead.bits := io.sel.info
  io.sel.ctrl := csr.groupCtrlOut
  csr.contextTMap := csr.context.matTMap
  io.context := csr.context

}
