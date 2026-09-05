package rvtng.top

import chisel3._
import chisel3.util._
import rvtng.res.ResourceToken

/** 普通 Produce 与 Resource Wait 共用的 Produce/Bar[0] 出口。
  * 普通完成保存在各单元队列，Resource token 使用 LocalScheduler 已预留的输出队列。
  * 只有读操作实际弹出有效项时才更新 TOKEN_EXT；空读保持原角色，写操作无副作用。
  */
class RVTNGScoreBoard(queueSz: Int = 16, N: Int = 3) extends Module {
  val sbComp  = IO(Vec(N, Flipped(Decoupled(new ScoreboardComp()))))
  val instReq = IO(Flipped(Decoupled(new TensorInst())))
  val instResp = IO(Decoupled(new TensorResp()))
  val resourceToken = IO(Flipped(Decoupled(new ResourceToken)))
  val tokenExt = IO(Output(UInt(2.W)))

  // 分布式队列共同构成全局 token 出口，Resource 端不再增加会提前释放预留额度的缓冲。
  private val Q = VecInit(sbComp.map(Queue(_, queueSz)))
  private val arb = Module(new RRArbiter(new ResourceToken, N + 1, initLastGrant = true)).io
  for (i <- 0 until N) {
    arb.in(i).valid := Q(i).valid
    arb.in(i).bits.token := Q(i).bits.entryId
    arb.in(i).bits.role := 0.U
    Q(i).ready := arb.in(i).ready
    when(sbComp(i).valid) { assert(!sbComp(i).bits.isResource) }
  }
  arb.in(N) <> resourceToken

  instResp.bits.rd   := instReq.bits.instWord(11, 7)
  instResp.bits.data := Mux(arb.out.valid, arb.out.bits.token, 0.U)
  instResp.valid := instReq.valid && instReq.bits.instWord(12)
  instReq.ready  := !instReq.bits.instWord(12) || instResp.ready
  arb.out.ready := instResp.fire

  // token 值为零也可能是有效项，必须用握手而非数据值判断是否发生了弹出。
  private val lastRole = RegInit(0.U(2.W))
  when(arb.out.fire) { lastRole := arb.out.bits.role }
  tokenExt := lastRole
}
