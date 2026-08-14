package rvtng.neomat

import chisel3._
import chisel3.util._
import rvtng.utils.PartialAssign
import rvtng.neouram.{URAMAccessChecker, URAMIf, URAMChannelParms, SwizzleAddr}

class MatMemStoreTaskIssue(
    params: MatParams,
    interruptSource: String = "neomat_uram_c_write"
) extends Module {
  require(params.busWriteChannel == 4,
    "NeoMat C-write requires one dedicated four-port URAM channel.")

  private val channelParams = URAMChannelParms(
    params.busWriteChannel, params.channelWidth, params.uramParms,
    false, true, 1, 16
  )

  val io = IO(new Bundle{
    val busWReq = Flipped(Decoupled(new MatAtomicCWriteReq(params)))
    val busWResp = Output(new MatInnerTileChannelWriteResp)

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

  for(c <- 0 until params.busWriteChannel) {
    val swizzledAddr = SwizzleAddr(io.busWReq.bits.addr(c), io.busWReq.bits.swizzle)
    checkedUram.a.bits.port(c).valid := 1.B
    checkedUram.a.bits.port(c).bits.address := swizzledAddr
    checkedUram.a.bits.port(c).bits.byteEnable := VecInit.tabulate(params.channelWidth)(i => 1.B).asUInt
    checkedUram.a.bits.port(c).bits.data.foreach(data =>
      data := io.busWReq.bits.data(c).asUInt
    )
  }
  io.busWResp.valid := checkedUram.d.valid
  io.busWResp.last := checkedUram.d.bits.id.asBool
  checkedUram.d.ready := 1.B
}
