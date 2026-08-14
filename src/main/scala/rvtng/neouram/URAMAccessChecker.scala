package rvtng.neouram

import chisel3._
import chisel3.util._
import rvtng.utils.{Context, RVTComplexIntRequest, RVTIntHandler}

/**
  * Checks one URAM A channel without changing its handshake timing.
  * Faulting requests still issue, but all byte enables are cleared so that
  * PartialURAM returns an empty response without accessing a memory bank.
  */
class URAMAccessChecker(params: URAMChannelParms, interruptSource: String) extends Module {
  require(interruptSource.nonEmpty, "URAM interrupt source name must not be empty")
  require(params.uramParams.addrWidth > 20, "URAM range checking requires address bit 20")
  require(
    params.uramParams.addrWidth <= RVTIntHandler.InfoWidth,
    s"URAM fault address must fit in ${RVTIntHandler.InfoWidth} interrupt info bits"
  )

  val io = IO(new Bundle {
    val in = Flipped(new URAMIf(params))
    val out = new URAMIf(params)
    val context = Input(new Context)
  })

  private val portRangeErrors = Wire(Vec(params.portCount, Bool()))
  private val portAlignErrors = Wire(Vec(params.portCount, Bool()))

  for (index <- 0 until params.portCount) {
    val port = io.in.a.bits.port(index)
    val rangeIndex = port.bits.address(20, 15).pad(io.context.uramLo.getWidth)
    val inRange = rangeIndex >= io.context.uramLo && rangeIndex < io.context.uramHi
    val aligned = if (params.log2PortBytes == 0) {
      true.B
    } else {
      !port.bits.address(params.log2PortBytes - 1, 0).orR
    }

    portRangeErrors(index) := port.valid && !inRange
    portAlignErrors(index) := port.valid && !aligned
  }

  private val rangeError = portRangeErrors.asUInt.orR
  private val alignError = portAlignErrors.asUInt.orR
  private val accessError = rangeError || alignError

  io.out.a.valid := io.in.a.valid
  io.in.a.ready := io.out.a.ready
  io.out.a.bits := io.in.a.bits
  io.out.a.bits.port.zip(io.in.a.bits.port).foreach { case (out, in) =>
    out.bits.byteEnable := Mux(accessError, 0.U, in.bits.byteEnable)
  }

  io.in.d <> io.out.d

  private val portAccessErrors = VecInit(
    portRangeErrors.zip(portAlignErrors).map { case (range, align) => range || align }
  )
  private val errorAddress = Mux1H(
    PriorityEncoderOH(portAccessErrors.asUInt),
    io.in.a.bits.port.map(_.bits.address)
  )

  private val interruptRequest = Wire(new RVTComplexIntRequest(reasonCount = 2))
  interruptRequest.valid(0) := io.in.a.fire && rangeError
  interruptRequest.valid(1) := io.in.a.fire && alignError
  interruptRequest.info := errorAddress

  RVTIntHandler(
    Seq(s"${interruptSource}_range", s"${interruptSource}_align"),
    interruptRequest
  )
}
