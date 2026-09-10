package rvtng.neomat

import chisel3._
import chisel3.util._
import rvtng.utils.{PartialAssign, URAMRange}
import rvtng.neouram.{URAMAccessChecker, URAMIf, URAMChannelParms, SwizzleAddr}

/** One C row block; all write ports are accepted as one transaction. */
class MatCWriteReq(matParams: MatTaskConfig) extends Bundle {
  val addr = Vec(matParams.resultRowsPerBlock, UInt(matParams.addrWidth.W))
  val data = Vec(matParams.resultRowsPerBlock, Vec(matParams.channelWidth, UInt(8.W)))
  val swizzle = UInt(24.W)
  val uramRange = new URAMRange
  val last = Bool()
}

/** Completion of one C write transaction; the response cannot be stalled. */
class MatCWriteResp extends Bundle {
  val valid = Bool()
  val last = Bool()
}

class MatMemStoreTaskIssue(
    matParams: MatTaskConfig,
    resultParams: MatResultParams,
    interruptSource: String = "neomat_uram_c_write"
) extends Module {
  require(resultParams.cols == matParams.cN && resultParams.wordBytes == matParams.channelWidth &&
    resultParams.wordBytes == matParams.uramParms.uramWord && resultParams.rowsPerBlock == matParams.resultRowsPerBlock)
  private val channelParams = URAMChannelParms(
    matParams.resultRowsPerBlock, matParams.channelWidth, matParams.uramParms,
    false, true, 1, 16
  )

  val io = IO(new Bundle{
    val busWReq = Flipped(Decoupled(new MatCWriteReq(matParams)))
    val busWResp = Output(new MatCWriteResp)

    // 四个 32B 写端口组成一个原子 URAM channel。
    val uramIf = new URAMIf(channelParams)
  })
  private val uramChecker = Module(new URAMAccessChecker(channelParams, interruptSource))
  io.uramIf <> uramChecker.io.out
  uramChecker.io.range := io.busWReq.bits.uramRange
  private val checkedUram = uramChecker.io.in

  checkedUram.a.valid := io.busWReq.valid
  checkedUram.a.bits.id := io.busWReq.bits.last.asUInt
  io.busWReq.ready := checkedUram.a.ready
  when(checkedUram.a.fire) {
    chisel3.assert(io.busWReq.fire,
      "NeoMat C-write atomic request and URAM request diverged.")
  }

  for (c <- 0 until matParams.resultRowsPerBlock) {
    val port = checkedUram.a.bits.port(c)
    port.valid := true.B
    port.bits.address := SwizzleAddr(io.busWReq.bits.addr(c), io.busWReq.bits.swizzle)
    port.bits.byteEnable := Fill(matParams.channelWidth, 1.U(1.W))
    port.bits.data.foreach(_ := io.busWReq.bits.data(c).asUInt)
  }
  io.busWResp.valid := checkedUram.d.valid
  io.busWResp.last := checkedUram.d.bits.id.asBool
  checkedUram.d.ready := 1.B
}
