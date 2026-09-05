package rvtng.res

import chisel3._
import chisel3.util._
import rvtng.bus.AXI4URAMUser
import rvtng.flexvec.VecParams
import rvtng.neodma.NeoDMAParams
import rvtng.neomat.NeoMatTestSupport
import rvtng.neouram.URAMParms
import rvtng.neovec.{VecParams => MacroParams}
import rvtng.top.{RVTNGTop, RVTNGTopConfig, TensorInst, TensorResp}
import rvtng.utils.RVTIntPlacer

/** 通过真实 RVTNGTop 指令口验证资源调度；GlobalMgr 在核外例化，链路可独立施加背压。
  * 执行单元和记分牌均使用实际模块，存储器总线保持空闲，本测试只发送 CSR 和完成标记。
  */
class ResourceIntegrationHarness(configs: Seq[RVTNGTopConfig]) extends Module with RequireAsyncReset {
  val io = IO(new Bundle {
    val instReq = Vec(configs.size, Flipped(Decoupled(new TensorInst)))
    val instResp = Vec(configs.size, Decoupled(new TensorResp))
    val interrupt = Output(Vec(configs.size, Bool()))
    val clear = Input(Vec(configs.size, Bool()))
    val reqEnable = Input(Vec(configs.size, Bool()))
    val respEnable = Input(Vec(configs.size, Bool()))
    val sharedReq = Output(Vec(configs.size, Valid(new ResourceCommand)))
    val sharedResp = Output(Vec(configs.size, Valid(new ResourceResult)))
    val allocationFailures = Output(Vec(configs.size, UInt(16.W)))
  })

  private val globalMgr = Module(new ResourceGlobalMgr(configs.size))
  globalMgr.io.clear := false.B
  private val uram = URAMParms(uramBankSize = 4096)
  private val mat = NeoMatTestSupport.smallMatTopParams.copy(addrWidth = uram.addrWidth, uramParms = uram)
  private val dma = NeoDMAParams(log2MaxOutStanding = 6, maxBurstLen = 2, uramParams = uram)
  private val vec = VecParams(maxInstCount = 16, maxThreadCount = 4, maxVecGroup = 1, uramParms = uram)
  private val macroParams = MacroParams(uramParms = uram)
  private val axi = AXI4URAMUser.bundleParameters(dma.addressBits, dma.dataBits, dma.log2MaxOutStanding)

  // 中断编号由实际启用单元的注册顺序决定，测试按每个核的真实 source map 检查错误来源。
  val resourceErrorIds: Seq[Int] = configs.zipWithIndex.map { case (config, i) =>
    val core = Module(new RVTNGTop(mat, dma, vec, macroParams, axi, uram, config))
    core.instReq <> io.instReq(i)
    io.instResp(i) <> core.instResp
    io.interrupt(i) := core.interrupt
    core.resourceClear := io.clear(i)

    globalMgr.io.clients(i).req.valid := core.sharedResource.req.valid && io.reqEnable(i)
    globalMgr.io.clients(i).req.bits := core.sharedResource.req.bits
    core.sharedResource.req.ready := globalMgr.io.clients(i).req.ready && io.reqEnable(i)
    core.sharedResource.resp.valid := globalMgr.io.clients(i).resp.valid && io.respEnable(i)
    core.sharedResource.resp.bits := globalMgr.io.clients(i).resp.bits
    globalMgr.io.clients(i).resp.ready := core.sharedResource.resp.ready && io.respEnable(i)
    io.sharedReq(i).valid := core.sharedResource.req.valid
    io.sharedReq(i).bits := core.sharedResource.req.bits
    io.sharedResp(i).valid := core.sharedResource.resp.valid
    io.sharedResp(i).bits := core.sharedResource.resp.bits
    val failures = RegInit(0.U(16.W))
    when(core.sharedResource.resp.fire && !core.sharedResource.resp.bits.success &&
      !core.sharedResource.resp.bits.error) { failures := failures + 1.U }
    io.allocationFailures(i) := failures

    core.axi4.foreach { bus =>
      bus.ar.ready := true.B
      bus.aw.ready := true.B
      bus.w.ready := true.B
      bus.r.valid := false.B
      bus.r.bits := 0.U.asTypeOf(bus.r.bits)
      bus.b.valid := false.B
      bus.b.bits := 0.U.asTypeOf(bus.b.bits)
    }
    core.axi4s.ar.valid := false.B
    core.axi4s.ar.bits := 0.U.asTypeOf(core.axi4s.ar.bits)
    core.axi4s.aw.valid := false.B
    core.axi4s.aw.bits := 0.U.asTypeOf(core.axi4s.aw.bits)
    core.axi4s.w.valid := false.B
    core.axi4s.w.bits := 0.U.asTypeOf(core.axi4s.w.bits)
    core.axi4s.r.ready := true.B
    core.axi4s.b.ready := true.B
    RVTIntPlacer.placed.indexOf("resource_scheduler_error")
  }
}
