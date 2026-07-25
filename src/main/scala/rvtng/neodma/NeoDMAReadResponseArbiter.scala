package rvtng.neodma

import chisel3._
import chisel3.util._

class NeoDMAReadResponseArbiter(params: NeoDMAParams, sourceCount: Int = 3) extends Module {
  require(sourceCount >= 2)

  val in = IO(Vec(sourceCount, Flipped(Decoupled(new NeoDMARawReadTransaction(params)))))
  val latestIssuedId = IO(Input(UInt(params.log2MaxOutStanding.W)))
  val out = IO(Decoupled(new NeoDMARawReadTransaction(params)))

  // 环形距离越大，请求发射得越早。
  private val ages = VecInit(in.map { response =>
    (latestIssuedId - response.bits.id)(params.log2MaxOutStanding - 1, 0)
  })

  private var selected = 0.U(log2Ceil(sourceCount).W)
  private var selectedValid = in.head.valid
  private var selectedAge = ages.head
  for (source <- 1 until sourceCount) {
    val take = in(source).valid && (!selectedValid || ages(source) > selectedAge)
    selected = Mux(take, source.U, selected)
    selectedValid = selectedValid || in(source).valid
    selectedAge = Mux(take, ages(source), selectedAge)
  }

  out.valid := selectedValid
  out.bits := in(selected).bits
  in.zipWithIndex.foreach { case (response, source) =>
    response.ready := out.ready && selectedValid && selected === source.U
  }

  for {
    left <- 0 until sourceCount
    right <- left + 1 until sourceCount
  } {
    when(in(left).valid && in(right).valid) {
      assert(in(left).bits.id =/= in(right).bits.id)
    }
  }
}
