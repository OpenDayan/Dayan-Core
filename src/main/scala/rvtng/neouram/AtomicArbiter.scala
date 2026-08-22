package rvtng.neouram

import chisel3._
import chisel3.experimental.hierarchy.{instantiable, public}
import chisel3.util._

private object ArbiterCtrl {
  def apply(request: Seq[Bool]): Seq[Bool] = request.length match {
    case 0 => Seq()
    case 1 => Seq(true.B)
    case _ => true.B +: request.tail.init.scanLeft(request.head)(_ || _).map(!_)
  }
}

private[neouram] object AtomicArbiterQos {
  val LevelCount = 3
  val UrgentLevel = 3
}

class UniCtrlRRArbiter[T <: Data](gen: T, n: Int)
    extends LockingArbiterLike[T](gen, n, 1, None) {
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

class AtomicArbiterIO[T <: Data](gen: T, n: Int) extends Bundle {
  private val indexWidth = math.max(1, log2Ceil(n))

  val in = Vec(n, Flipped(Decoupled(gen)))
  val inQosThresholds = Input(Vec(n, UInt(AtomicArbiterQos.LevelCount.W)))
  val inDelay = Input(Vec(n, gen))
  val out = Decoupled(gen)
  val inGrantSel = Input(UInt(indexWidth.W))
}

private object UrgentRequestFilter {
  def apply(valid: Seq[Bool], qosThresholds: Seq[UInt]): (Vec[Bool], Bool, Vec[Bool]) = {
    require(valid.nonEmpty)
    require(valid.length == qosThresholds.length)

    val urgentPorts = VecInit(qosThresholds.map(_(AtomicArbiterQos.UrgentLevel - 1)))
    val urgentRequests = VecInit(valid.zip(urgentPorts).map { case (v, urgent) => v && urgent })
    val hasUrgent = urgentRequests.asUInt.orR
    val eligibleValid = Mux(hasUrgent, urgentRequests, VecInit(valid))
    (urgentPorts, hasUrgent, eligibleValid)
  }
}

/**
  * Fixed-priority encoder with bounded local fan-in. Input bit 0 has highest priority.
  * A 49-entry request vector becomes seven parallel 7-entry encoders followed by one
  * 7-entry group encoder instead of one 49-entry PriorityMux chain.
  */
private object HierarchicalPriorityEncoderOH {
  private val MaxFanIn = 7

  def apply(request: UInt): UInt = {
    val width = request.getWidth
    require(width > 0)

    if (width == 1) {
      request
    } else if (width <= MaxFanIn) {
      PriorityEncoderOH(request)
    } else {
      val groups = (0 until width by MaxFanIn).map { start =>
        request(math.min(start + MaxFanIn, width) - 1, start)
      }
      val winningGroupOH = apply(VecInit(groups.map(_.orR)).asUInt)
      val selectedGroups = groups.zipWithIndex.map { case (group, groupIdx) =>
        PriorityEncoderOH(group) & Fill(group.getWidth, winningGroupOH(groupIdx))
      }
      Cat(selectedGroups.reverse)
    }
  }
}

/** Original implementation retained for RTL and timing comparison. */
@instantiable
class LegacyAtomicArbiter[T <: Data](gen: T, N: Int) extends Module {
  require(N > 0)

  @public val io = IO(new AtomicArbiterIO(gen, N))

  val (urgentPorts, hasUrgent, eligibleValid) =
    UrgentRequestFilter(io.in.map(_.valid), io.inQosThresholds)

  val arb = Module(new RRArbiter(Bool(), N, initLastGrant = true))
  for (i <- 0 until N) {
    arb.io.in(i).valid := eligibleValid(i)
    arb.io.in(i).bits := false.B
    io.in(i).ready := (!hasUrgent || urgentPorts(i)) && arb.io.in(i).ready
  }
  arb.io.out.ready := true.B

  val s1 = Wire(Valid(UInt(math.max(1, log2Ceil(N)).W)))
  s1.valid := RegNext(arb.io.out.fire, false.B)
  s1.bits := RegEnable(arb.io.chosen, arb.io.out.fire)

  val s2 = Wire(Valid(gen))
  s2.valid := RegNext(s1.valid, false.B)
  s2.bits := RegEnable(if (N == 1) io.inDelay.head else io.inDelay(s1.bits), s1.valid)

  io.out.valid := s2.valid
  io.out.bits := s2.bits

  assert(!io.out.valid || io.out.ready, "Output must be ready when valid is high")
}

/**
  * Always-ready atomic arbiter with the same QoS and round-robin policy as the legacy
  * implementation. Arbitration is one cycle and payload selection is one further cycle.
  */
@instantiable
class AtomicArbiter[T <: Data](gen: T, N: Int) extends Module {
  require(N > 0)

  private val indexWidth = math.max(1, log2Ceil(N))
  @public val io = IO(new AtomicArbiterIO(gen, N))

  val (_, _, eligibleValid) = UrgentRequestFilter(io.in.map(_.valid), io.inQosThresholds)
  val eligibleBits = eligibleValid.asUInt

  val lastGrant = RegInit(0.U(indexWidth.W))
  val afterLastMask = VecInit.tabulate(N)(i => i.U(indexWidth.W) > lastGrant).asUInt
  val afterLastValid = eligibleBits & afterLastMask

  val afterLastGrantOH = HierarchicalPriorityEncoderOH(afterLastValid)
  val wrappedGrantOH = HierarchicalPriorityEncoderOH(eligibleBits)
  val grantOH = Mux(afterLastValid.orR, afterLastGrantOH, wrappedGrantOH)
  val grantValid = eligibleBits.orR
  val chosen = if (N == 1) 0.U(indexWidth.W) else OHToUInt(grantOH)

  for (i <- 0 until N) {
    io.in(i).ready := grantOH(i)
  }

  when(grantValid) {
    lastGrant := chosen
  }

  val s1 = Wire(Valid(UInt(indexWidth.W)))
  s1.valid := RegNext(grantValid, false.B)
  s1.bits := RegEnable(chosen, grantValid)

  val s2 = Wire(Valid(gen))
  s2.valid := RegNext(s1.valid, false.B)
  s2.bits := RegEnable(if (N == 1) io.inDelay.head else io.inDelay(s1.bits), s1.valid)

  io.out.valid := s2.valid
  io.out.bits := s2.bits

  assert(!io.out.valid || io.out.ready, "Output must be ready when valid is high")
}

/** Side-by-side 49-input harness for functional and synthesized RTL comparison. */
class ArbTestHarness extends Module {
  private val N = 49
  private val indexWidth = log2Ceil(N)

  val io = IO(new Bundle {
    val inValid = Input(Vec(N, Bool()))
    val inQosThresholds = Input(Vec(N, UInt(AtomicArbiterQos.LevelCount.W)))
    val legacyReady = Output(Vec(N, Bool()))
    val optimizedReady = Output(Vec(N, Bool()))
    val legacyOut = Output(Valid(UInt(indexWidth.W)))
    val optimizedOut = Output(Valid(UInt(indexWidth.W)))
  })

  val legacy = Module(new LegacyAtomicArbiter(UInt(indexWidth.W), N))
  val optimized = Module(new AtomicArbiter(UInt(indexWidth.W), N))

  for (i <- 0 until N) {
    legacy.io.in(i).valid := io.inValid(i)
    legacy.io.in(i).bits := i.U
    legacy.io.inQosThresholds(i) := io.inQosThresholds(i)
    legacy.io.inDelay(i) := i.U
    io.legacyReady(i) := legacy.io.in(i).ready

    optimized.io.in(i).valid := io.inValid(i)
    optimized.io.in(i).bits := i.U
    optimized.io.inQosThresholds(i) := io.inQosThresholds(i)
    optimized.io.inDelay(i) := i.U
    io.optimizedReady(i) := optimized.io.in(i).ready
  }

  legacy.io.inGrantSel := 0.U
  legacy.io.out.ready := true.B
  optimized.io.inGrantSel := 0.U
  optimized.io.out.ready := true.B

  io.legacyOut.valid := legacy.io.out.valid
  io.legacyOut.bits := legacy.io.out.bits
  io.optimizedOut.valid := optimized.io.out.valid
  io.optimizedOut.bits := optimized.io.out.bits
}
