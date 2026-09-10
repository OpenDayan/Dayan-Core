package rvtng.res

import chisel3._
import chisel3.util._
import rvtng.top.{TensorInst, TensorResp}
import rvtng.utils.InstScoreboard

/** 两核资源调度测试环境；连接真实 InstScoreboard，并可独立阻塞共享请求或响应链路。 */
class ResourceClusterHarness(waitEntries: Int = 64, issueEntries: Int = 16) extends Module {
  val io = IO(new Bundle {
    val instReq = Vec(2, Flipped(Decoupled(new TensorInst)))
    val instResp = Vec(2, Decoupled(new TensorResp))
    val token = Vec(2, Decoupled(new ResourceToken))
    val issue = Input(Vec(2, Vec(2, Bool())))
    val commit = Input(Vec(2, Vec(2, Bool())))
    val clear = Input(Vec(2, Bool()))
    val sharedReqEnable = Input(Vec(2, Bool()))
    val sharedRespEnable = Input(Vec(2, Bool()))
    val sharedReq = Output(Vec(2, Valid(new ResourceCommand)))
    val completionFire = Output(Vec(2, Vec(2, Bool())))
    val error = Output(Vec(2, Bool()))
    val errorAddr = Output(Vec(2, UInt(10.W)))
    val busy = Output(Vec(2, Bool()))
  })
  // GlobalMgr 位于 Cluster 层，两核只通过流式接口访问共享资源。
  private val globalMgr = Module(new ResourceGlobalMgr(2))
  globalMgr.io.clear := 0.U
  for (i <- 0 until 2) {
    val core = Module(new ResourceLocalScheduler(
      unitIds = Seq(1, 2), waitEntries = waitEntries, issueEntries = issueEntries, tokenEntries = 2))
    core.io.instReq <> io.instReq(i)
    io.instResp(i) <> core.io.instResp
    io.token(i) <> core.io.token
    // 同时门控一条链路的 valid/ready，模拟传输背压而不让两端对握手产生分歧。
    globalMgr.io.clients(i).req.valid := core.io.shared.req.valid && io.sharedReqEnable(i)
    globalMgr.io.clients(i).req.bits := core.io.shared.req.bits
    core.io.shared.req.ready := globalMgr.io.clients(i).req.ready && io.sharedReqEnable(i)
    core.io.shared.resp.valid := globalMgr.io.clients(i).resp.valid && io.sharedRespEnable(i)
    core.io.shared.resp.bits := globalMgr.io.clients(i).resp.bits
    globalMgr.io.clients(i).resp.ready := core.io.shared.resp.ready && io.sharedRespEnable(i)
    io.sharedReq(i).valid := core.io.shared.req.valid
    io.sharedReq(i).bits := core.io.shared.req.bits
    core.io.clear := io.clear(i)
    io.error(i) := core.io.error
    io.errorAddr(i) := core.io.errorAddr
    io.busy(i) := core.io.busy
    // 测试中 token 握手代表软件弹出，只有此时才更新 TOKEN_EXT。
    val tokenExt = RegInit(0.U(2.W))
    when(io.token(i).fire) { tokenExt := io.token(i).bits.role }
    core.io.tokenExt := tokenExt
    // 两个单元各自跟踪指令完成水位，验证 Produce 描述符与完成事件的配对。
    val units = Seq.fill(2)(Module(new InstScoreboard(maxOnTheFlyInst = 8)))
    val chosen = core.io.produceReq.bits.instWord(16, 13)
    core.io.produceReq.ready := Mux(chosen === 1.U, units(0).io.instReq.ready, units(1).io.instReq.ready)
    for (u <- 0 until 2) {
      units(u).io.instReq.valid := core.io.produceReq.valid && chosen === (u + 1).U
      units(u).io.instReq.bits := core.io.produceReq.bits
      units(u).io.instResp.ready := true.B
      units(u).io.instIssue := io.issue(i)(u)
      units(u).io.instCommit := io.commit(i)(u)
      core.io.sbComp(u) <> units(u).io.sbComp
      io.completionFire(i)(u) := core.io.sbComp(u).fire
    }
  }
}
