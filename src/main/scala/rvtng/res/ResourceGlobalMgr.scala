package rvtng.res

import chisel3._
import chisel3.util._

/** Cluster 级 Shared Resource 管理器，持有全部 32 项共享资源的权威状态和消费计数。
  *
  * 每个 ResourceLocalScheduler 通过独立 req/resp 流式端口提交请求。
  * 每拍轮询选中一核，原子检查并更新整组资源，随后返回成功/失败及更新后的状态快照。
  * Try-Alloc 竞争失败不修改任何资源；成功请求以 req.fire 为全局串行化点。
  * 本模块在 Cluster 层例化，不在 RVTNGTop 或 ResourceLocalScheduler 内例化。
  * clear 由 Cluster 在资源使用者和已接受事务全部排空后以 32 位掩码拉高。
  */
class ResourceGlobalMgr(nCores: Int = 4) extends Module {
  require(nCores > 0)

  val io = IO(new Bundle {
    val clients = Vec(nCores, Flipped(new ShareResourcePort))
    val clear = Input(UInt(32.W))
  })

  // 所有客户端共用一张资源表；每核独立保留一个响应槽，避免响应背压阻塞其他核。
  private val table = Module(new ResourceTable)
  private val arb = Module(new RRArbiter(new ResourceCommand, nCores, initLastGrant = true)).io
  private val responses = Seq.fill(nCores)(Module(new Queue(new ResourceResult, 1)).io)

  // 只有能存下响应的客户端才参与请求仲裁。请求握手、全掩码检查和响应入队同拍完成。
  for (i <- 0 until nCores) {
    arb.in(i).valid := io.clients(i).req.valid && responses(i).enq.ready
    arb.in(i).bits := io.clients(i).req.bits
    io.clients(i).req.ready := arb.in(i).ready && responses(i).enq.ready
    responses(i).enq.valid := arb.out.fire && arb.chosen === i.U
    responses(i).enq.bits := table.io.result
    io.clients(i).resp <> responses(i).deq
  }

  // 失败操作只返回结果；成功操作才提交整张表的下一状态。非零 clear 掩码当拍禁止新请求握手。
  arb.out.ready := !io.clear.orR
  table.io.command := arb.out.bits
  table.io.commit := arb.out.fire && table.io.result.success
  table.io.clear := io.clear
}
