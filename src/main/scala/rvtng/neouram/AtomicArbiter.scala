package rvtng.neouram

import chisel3._
import chisel3.experimental.hierarchy.{instantiable, public}
import chisel3.util._
import freechips.rocketchip.util.SeqToAugmentedSeq

private object ArbiterCtrl {
  def apply(request: Seq[Bool]): Seq[Bool] = request.length match {
    case 0 => Seq()
    case 1 => Seq(true.B)
    case _ => true.B +: request.tail.init.scanLeft(request.head)(_ || _).map(!_)
  }
}

class UniCtrlRRArbiter[T <: Data](
  gen:           T,
  n:             Int
) extends LockingArbiterLike[T](gen, n, 1, None) {
  lazy val lastGrant = IO(Input(UInt(log2Ceil(n).W)))
  lazy val grantMask = (0 until n).map(_.asUInt > lastGrant)
  lazy val validMask = io.in.zip(grantMask).map { case (in, g) => in.valid && g }

  override def grant: Seq[Bool] = {
    val ctrl = ArbiterCtrl((0 until n).map(i => validMask(i)) ++ io.in.map(_.valid))
    (0 until n).map(i => ctrl(i) && grantMask(i) || ctrl(i + n))
  }

  override lazy val choice = WireDefault((n - 1).asUInt)
  for (i <- n - 2 to 0 by -1)
    when(io.in(i).valid) { choice := i.asUInt }
  for (i <- n - 1 to 1 by -1)
    when(validMask(i)) { choice := i.asUInt }
}

// 注意： 由于 URAM 设计约束，Arbiter 每周期仅内从输入中选择一个有效信号。因此推翻之前的 Multi-stage 设计，转而使用更固定的一种 Multi-stage 方案
// Stage-1: RRArbiter 选择输入后被延迟一个周期，输出选择结果
// Stage-2: 根据 Stage-1 的选择结果，从inDelay中选择对应数据，延迟一个周期输出
@instantiable
class AtomicArbiter[T <: Data](gen: T, N: Int) extends Module {
    @public val io = IO(new Bundle {
        val in = Vec(N, Flipped(Decoupled(gen)))
        val inQosOH = Input(Vec(N, UInt(4.W)))
        val inDelay = Input(Vec(N, gen))
        val out = Decoupled(gen)
        val inGrantSel = Input(UInt(log2Ceil(N).W))
    })

    // argent mask
    val rawQosArgentMask = VecInit(io.inQosOH.map(_(2).asBool))
    val rawArgentReqMask = VecInit(io.in.map(_.valid).zip(rawQosArgentMask).map{ case(v, qos) => {
      v && qos
    }})
    val hasArgent = rawArgentReqMask.asUInt.orR
    val validMask = Mux(hasArgent, rawArgentReqMask, VecInit(io.in.map(_.valid)))

    // val arb = Module(new UniCtrlRRArbiter(gen, N))
    // arb.lastGrant := io.inGrantSel
    val arb = Module(new RRArbiter(Bool(), N, initLastGrant = true))
    for (i <- 0 until N) {
      arb.io.in(i).valid := validMask(i)
      arb.io.in(i).bits := 0.U
      io.in(i).ready := (!hasArgent || rawQosArgentMask(i)) && arb.io.in(i).ready
    }
    arb.io.out.ready := true.B

    val s1 = Wire(Valid(UInt(log2Ceil(N).W)))
    s1.valid := RegNext(arb.io.out.fire, false.B)
    s1.bits  := RegEnable(arb.io.chosen, arb.io.out.fire)

    val s2 = Wire(Valid(gen))
    s2.valid := RegNext(s1.valid, false.B)
    s2.bits  := RegEnable(io.inDelay(s1.bits), s1.valid)

    io.out.valid := s2.valid
    io.out.bits := s2.bits

    assert(!io.out.valid || io.out.ready , "Output must be ready when valid is high")
}
