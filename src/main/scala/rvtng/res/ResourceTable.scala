package rvtng.res

import chisel3._
import chisel3.util._

/** Local 完整资源表和 Shared 状态副本使用相同的 Wait 就绪判定。 */
object ResourceTable {
  def waitStatus(ready: UInt, free: UInt, phase: Bool, state: ResourceSnapshot): (Bool, UInt) = {
    val election = ready & free
    val occupied = state.valid | state.busy
    // 同一生命周期内，FREE 候选可成为生产者，READY 候选可成为消费者。
    // phase 失配的旧生命周期候选继续等待，不能误用当前生命周期的结果。
    val samePhase = (election & state.phase).orR === phase
    val producer = !(election & occupied).orR && samePhase
    val consumer = !(election & ~state.valid).orR && samePhase
    // 选举资源单独判定，其余输入必须 READY、输出必须 FREE。
    val available = !(ready & ~election & ~state.valid).orR &&
      !(free & ~election & occupied).orR &&
      (!election.orR || producer || consumer)
    val role = Mux(!election.orR, ResourceRole.normal,
      Mux(producer, ResourceRole.producer, ResourceRole.consumer))
    (available, role)
  }
}

/** 32 项资源表，由 ResourceLocalScheduler 和 ResourceGlobalMgr 分别例化。
  *
  * 组合计算整组操作的合法性和下一状态；仅在所有检查通过且 commit 拉高时整体更新。
  * result.state 是提交后的候选快照，供 GlobalMgr 随响应返回；state 始终是当前状态。
  * clear 的每个置位 bit 将对应项的 valid、busy、消费者计数和 phase 清零，且不能与 commit 同拍。
  */
class ResourceTable extends Module {
  val io = IO(new Bundle {
    val command = Input(new ResourceCommand)
    val commit = Input(Bool())
    val clear = Input(UInt(32.W))
    val state = Output(new ResourceSnapshot)
    val result = Output(new ResourceResult)
  })

  // 计数器仅保存在资源的权威表内；对外快照只传递调度检查需要的状态位。
  private val entries = RegInit(0.U.asTypeOf(Vec(32, new ResourceEntry)))
  private val next = WireDefault(entries)
  io.state.valid := VecInit(entries.map(_.valid)).asUInt
  io.state.busy := VecInit(entries.map(_.busy)).asUInt
  io.state.phase := VecInit(entries.map(_.phase)).asUInt

  // 先检查整组输入/输出，再决定是否生成更新，避免一次操作只修改部分资源。
  private val cmd = io.command
  private val election = cmd.ready & cmd.free
  private val (waitReady, role) = ResourceTable.waitStatus(cmd.ready, cmd.free, cmd.phase, io.state)
  private val consumeEmpty = VecInit(entries.map(_.consumers === 0.U)).asUInt
  private val produceError = PopCount(cmd.publish) > 1.U ||
    (cmd.publish.orR =/= cmd.consumers.orR) ||
    (cmd.publish & ~io.state.busy).orR ||
    (cmd.ready & (~io.state.valid | consumeEmpty)).orR ||
    (cmd.ready & cmd.publish).orR
  // Try-Alloc 因依赖未满足而失败属于正常竞争；多个选举资源或非法 Produce 才置 error。
  // snapshot 不修改资源且总能成功，掩码和计数不参与检查。
  io.result.error := Mux(cmd.op === ResourceOp.tryAlloc, PopCount(election) > 1.U,
    cmd.op === ResourceOp.produce && produceError)
  io.result.success := !io.result.error && (cmd.op =/= ResourceOp.tryAlloc || waitReady)
  io.result.role := Mux(cmd.op === ResourceOp.tryAlloc, role, ResourceRole.normal)

  // 选举消费者不再次预留选举资源；其余 FREE 输出在同一次 Try-Alloc 中全部变为 BUSY。
  private val reserve = cmd.free & Mux(role === ResourceRole.consumer, ~election, "hffffffff".U)
  for (i <- 0 until 32) {
    when(io.result.success) {
      when(cmd.op === ResourceOp.tryAlloc && reserve(i)) {
        next(i).busy := true.B
        next(i).valid := false.B
      }
      // Wait 只检查输入；直到 Produce 完成才递减计数。最后一次消费结束生命周期并翻转 phase。
      when(cmd.op === ResourceOp.produce) {
        when(cmd.ready(i)) {
          next(i).consumers := entries(i).consumers - 1.U
          next(i).valid := entries(i).consumers =/= 1.U
          when(entries(i).consumers === 1.U) {
            next(i).phase := !entries(i).phase
          }
        }
        when(cmd.publish(i)) {
          next(i).consumers := cmd.consumers
          next(i).busy := false.B
          next(i).valid := true.B
        }
      }
    }
  }
  // 同时生成响应快照和提交数据，保证响应描述的正是本次原子操作的结果。
  io.result.state.valid := VecInit(next.map(_.valid)).asUInt
  io.result.state.busy := VecInit(next.map(_.busy)).asUInt
  io.result.state.phase := VecInit(next.map(_.phase)).asUInt
  when(io.commit) {
    assert(io.result.success, "Resource table committed a failed transaction")
    entries := next
  }
  when(io.clear.orR) {
    assert(!io.commit, "Resource clear overlapped a transaction")
    for (i <- 0 until 32) {
      when(io.clear(i)) {
        entries(i) := 0.U.asTypeOf(new ResourceEntry)
      }
    }
  }
}
