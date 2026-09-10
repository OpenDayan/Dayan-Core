package rvtng.res

import chisel3._
import chisel3.util._

/** Local 完整资源表和 Shared 状态副本使用相同的 Wait 就绪判定。 */
object ResourceTable {
  // 只判断是否多于一位，不生成完整 PopCount 的加法树；每层归约 (multiple, any)。
  def hasMultipleBits(mask: UInt): Bool = VecInit(mask.asBools.map(bit => Cat(false.B, bit)))
    .reduceTree { (a, b) => Cat(a(1) || b(1) || (a(0) && b(0)), a(0) || b(0)) }(1)

  def waitStatus(ready: UInt, free: UInt, phase: UInt, state: ResourceSnapshot): (Bool, UInt) = {
    val election = ready & free
    val occupied = state.valid | state.busy
    // 同一生命周期内，FREE 候选可成为生产者，READY 候选可成为消费者。
    // 所有 READY 输入（含选举资源）均须匹配软件指定的期望 phase。
    val samePhase = !(ready & (state.phase ^ phase)).orR
    val producer = !(election & occupied).orR
    val consumer = !(election & ~state.valid).orR
    // 选举资源单独判定，其余输入必须 READY、输出必须 FREE，普通输出不比较 phase。
    val available = !(ready & ~election & ~state.valid).orR &&
      !(free & ~election & occupied).orR &&
      samePhase && (!election.orR || producer || consumer)
    val role = Mux(!election.orR, ResourceRole.normal,
      Mux(producer, ResourceRole.producer, ResourceRole.consumer))
    (available, role)
  }
}

/** 32 项资源表，由 ResourceLocalScheduler 和 ResourceGlobalMgr 分别例化。
  *
  * 并行计算整组操作的合法性和候选更新；调用方只对已检查成功的操作拉高 commit。
  * 提交数据不再经过整表 success 门控，允许调用方在检查与提交之间插入流水。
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

  // 整组检查决定事务能否提交，逐项候选更新独立计算。
  private val cmd = io.command
  private val election = cmd.ready & cmd.free
  private val (waitReady, role) = ResourceTable.waitStatus(cmd.ready, cmd.free, cmd.phase, io.state)
  private val consumeEmpty = VecInit(entries.map(_.consumers === 0.U)).asUInt
  private val produceError = ResourceTable.hasMultipleBits(cmd.publish) ||
    (cmd.publish.orR =/= cmd.consumers.orR) ||
    (cmd.publish & ~io.state.busy).orR ||
    (cmd.ready & (~io.state.valid | consumeEmpty)).orR ||
    (cmd.ready & cmd.publish).orR
  // Try-Alloc 因依赖未满足而失败属于正常竞争；多个选举资源或非法 Produce 才置 error。
  // snapshot 不修改资源且总能成功，掩码和计数不参与检查。
  io.result.error := Mux(cmd.op === ResourceOp.tryAlloc, ResourceTable.hasMultipleBits(election),
    cmd.op === ResourceOp.produce && produceError)
  io.result.success := !io.result.error && (cmd.op =/= ResourceOp.tryAlloc || waitReady)
  io.result.role := Mux(cmd.op === ResourceOp.tryAlloc, role, ResourceRole.normal)

  // 选举消费者不再次预留已 READY 的选举资源；逐位判断，不把整表 role 反馈到更新路径。
  private val reserve = cmd.free & ~(cmd.ready & io.state.valid)
  for (i <- 0 until 32) {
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
  // 失败响应仍返回原状态；success 只选择响应快照，不级联进寄存器更新数据。
  io.result.state.valid := Mux(io.result.success, VecInit(next.map(_.valid)).asUInt, io.state.valid)
  io.result.state.busy := Mux(io.result.success, VecInit(next.map(_.busy)).asUInt, io.state.busy)
  io.result.state.phase := Mux(io.result.success, VecInit(next.map(_.phase)).asUInt, io.state.phase)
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
