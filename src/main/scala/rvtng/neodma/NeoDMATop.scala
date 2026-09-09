package rvtng.neodma

import chisel3._
import chisel3.util._
import freechips.rocketchip.amba.axi4._
import rvtng.bus.AXI4URAMUser
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}
import rvtng.res.ResourceTcsr
import rvtng.utils.{ClockGate, Context, ControlStatusRegistersCore, InstScoreboard, RVTIntPlacer}
import xs.utils.mbist.MbistPipeline

class NeoDMATop(params: NeoDMAParams = NeoDMAParams()) extends Module with RequireAsyncReset {
  private val axiParams = AXI4URAMUser.bundleParameters(
    params.addressBits,
    params.dataBits,
    params.log2MaxOutStanding
  )

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val sbComp = IO(Decoupled(new ScoreboardComp))
  val taskDone = IO(Valid(UInt(1.W)))
  val axi = IO(new AXI4Bundle(axiParams))

  private val csr = Module(new ControlStatusRegistersCore(
    tcsrBanks = params.tcsrBanks,
    csrPrototype = new NeoDMAControl,
    tcsrAccessErrorName = "neodma_tcsr_access_error",
    enableCksum = false
  ))
  csr.contextTMap := csr.context.lsuTMap
  private val scoreboard = Module(new InstScoreboard(params.maxOutStanding * 2)) // Extra guarded scoreboard

  // Any instruction request opens the engine clock. Once a task fires,
  // InstScoreboard keeps it enabled until the final write completion retires.
  val engineClockEnable = instReq.valid || scoreboard.io.busy
  dontTouch(engineClockEnable)
  private val engineClock = ClockGate(ClockGate.genTeSink.cgen, engineClockEnable, clock)

  private val dispatcher = withClock(engineClock) { Module(new NeoDMATaskDispatcher(params)) }
  private val taskGen = withClock(engineClock) { Module(new NeoDMATaskGen(params)) }
  // 先让 RTBuffer 收拢 64 个 bank；随后注册的 square queue 与 metadata 归入 ControlBlock。
  private val rotb = withClock(engineClock) { Module(new NeoDMAROTB(params)) }
  private val reader = withClock(engineClock) { Module(new NeoDMAReader(params)) }
  private val writeController = withClock(engineClock) { Module(new NeoDMAWriteController(params)) }
  private val axiWriter = withClock(engineClock) { Module(new NeoDMAAXIWriter(params)) }
  private val uramWriter = withClock(engineClock) { Module(new NeoDMAURAMWriter(params)) }

  MbistPipeline.PlaceMbistPipeline(2, "ControlBlock", true)
  MbistPipeline.PlaceMbistPipeline(3, "RVT_DMA", true)

  val uram = IO(MixedVec(Seq(reader.uram.cloneType, uramWriter.uram.cloneType, dispatcher.uram.cloneType)))

  // Top-level decode is still required to route the shared instruction port.
  private val instruction = instReq.bits.instWord
  private val decodeTask = instruction(31, 25) === 0b0000100.U
  private val decodeCsr = instruction(31, 23) === 0b000000001.U
  private val decodeScoreboard = ResourceTcsr.isUnitScoreboard(instruction, 1)
  private val decodeContextWrite = instruction(31, 23) === 0.U &&
    instruction(22, 13) === Context.address.U && !instruction(12)
  private val decodeIllegal = !(decodeTask || decodeCsr || decodeScoreboard || decodeContextWrite)

  dispatcher.instReq.bits := instReq.bits
  dispatcher.instReq.valid := instReq.valid && decodeTask // && !scoreboard.io.instStall
  dispatcher.control := csr.groupCtrlOut
  dispatcher.uramRange := csr.context.uramRange
  csr.groupCtrlAddr := instruction(params.tcsrBankBits + 19, 20)
  csr.groupCtrlRead.valid := instReq.fire && decodeTask
  csr.groupCtrlRead.bits := instruction(31, 0)

  csr.instReq.bits := instReq.bits
  csr.instReq.valid := instReq.valid && (decodeCsr || decodeContextWrite)
  scoreboard.io.instReq.bits := instReq.bits
  scoreboard.io.instReq.valid := instReq.valid && decodeScoreboard
  instReq.ready := decodeTask && dispatcher.instReq.ready /* && !scoreboard.io.instStall */ ||
    (decodeCsr || decodeContextWrite) && csr.instReq.ready ||
    decodeScoreboard && scoreboard.io.instReq.ready || decodeIllegal
  RVTIntPlacer("neodma_decode_error", instReq.fire && decodeIllegal, instruction(31, 0))

  scoreboard.io.instIssue := dispatcher.instReq.fire
  scoreboard.io.instCommit := writeController.taskDone.valid
  scoreboard.io.sbComp <> sbComp

  private val responseArbiter = Module(new RRArbiter(new TensorResp, 2, initLastGrant = true))
  responseArbiter.io.in(0) <> csr.instResp
  responseArbiter.io.in(1) <> scoreboard.io.instResp
  instResp <> responseArbiter.io.out

  // 任务、读事务、方阵数据和写事务依次通过各级流水接口。
  taskGen.taskIn <> dispatcher.taskOut

  // 两项非穿透队列隔离跨模块的 ready/valid 组合路径，同时保持每周期一项的吞吐。
  private val squarePipe = withClock(engineClock) {
    Module(new Queue(new NeoDMASquare(params), 2, pipe = false, flow = false))
  }.io
  squarePipe.enq <> taskGen.squareOut
  rotb.squareIn <> squarePipe.deq
  taskGen.release <> rotb.release
  reader.readReq <> taskGen.readOut

  private val transactionPipe = withClock(engineClock) {
    Module(new Queue(new NeoDMAInputTransaction(params), 2, pipe = false, flow = false))
  }.io
  transactionPipe.enq <> reader.transactionOut
  rotb.transactionIn <> transactionPipe.deq

  writeController.writeIn <> rotb.writeOut

  private val writeRequestPipe = withClock(engineClock) {
    Module(new Queue(new NeoDMAWriteRequest(params), 2, pipe = false, flow = false))
  }.io
  writeRequestPipe.enq <> writeController.writeOut
  private val writeRequest = writeRequestPipe.deq
  axiWriter.writeReq.bits := writeRequest.bits
  axiWriter.writeReq.valid := writeRequest.valid && writeRequest.bits.isDram
  uramWriter.writeReq.bits := writeRequest.bits
  uramWriter.writeReq.valid := writeRequest.valid && !writeRequest.bits.isDram
  writeRequest.ready := Mux(
    writeRequest.bits.isDram,
    axiWriter.writeReq.ready,
    uramWriter.writeReq.ready
  )

  private val completionArbiter = withClock(engineClock) {
    Module(new RRArbiter(UInt(params.log2MaxOutStanding.W), 2, initLastGrant = true))
  }
  completionArbiter.io.in(0) <> axiWriter.completion
  completionArbiter.io.in(1) <> uramWriter.completion
  writeController.completion <> completionArbiter.io.out
  taskDone := writeController.taskDone

  uram(0) <> reader.uram
  uram(1) <> uramWriter.uram
  uram(2) <> dispatcher.uram

  reader.axi.aw.ready := true.B
  reader.axi.w.ready := true.B
  reader.axi.b.valid := false.B
  reader.axi.b.bits := DontCare
  axiWriter.axi.ar.ready := true.B
  axiWriter.axi.r.valid := false.B
  axiWriter.axi.r.bits := DontCare

  // NeoDMA 的 AXI 边界不传播组合 ready/valid。两个表项既吸收短时反压，
  // 又保持各通道每周期一拍的持续吞吐。
  private val arQueue = withClock(engineClock) {
    Module(new Queue(new AXI4BundleAR(axiParams), 2, pipe = false, flow = false))
  }.io
  private val rQueue = withClock(engineClock) {
    Module(new Queue(new AXI4BundleR(axiParams), 2, pipe = false, flow = false))
  }.io
  private val awQueue = withClock(engineClock) {
    Module(new Queue(new AXI4BundleAW(axiParams), 2, pipe = false, flow = false))
  }.io
  private val wQueue = withClock(engineClock) {
    Module(new Queue(new AXI4BundleW(axiParams), 2, pipe = false, flow = false))
  }.io
  private val bQueue = withClock(engineClock) {
    Module(new Queue(new AXI4BundleB(axiParams), 2, pipe = false, flow = false))
  }.io

  arQueue.enq <> reader.axi.ar
  axi.ar <> arQueue.deq
  rQueue.enq <> axi.r
  reader.axi.r <> rQueue.deq
  awQueue.enq <> axiWriter.axi.aw
  axi.aw <> awQueue.deq
  wQueue.enq <> axiWriter.axi.w
  axi.w <> wQueue.deq
  bQueue.enq <> axi.b
  axiWriter.axi.b <> bQueue.deq

  // All legal AXI/URAM responses belong to an issued task. Keep this invariant
  // explicit so the scoreboard remains the single engine-liveness owner.
  private val externalResponse = axi.r.valid || axi.b.valid ||
    VecInit(uram.map(_.d.valid)).asUInt.orR
  when(!reset.asBool && externalResponse) {
    assert(scoreboard.io.busy, "NeoDMA received a response without an inflight task")
  }

  // Preserve the project-wide DFT hook while keeping functional enable minimal.
  private val clockGateTest = ClockGate.genTeSrc
  dontTouch(clockGateTest)
  clockGateTest.cgen := false.B
}
