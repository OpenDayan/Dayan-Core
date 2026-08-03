package rvtng.neodma

import chisel3._
import chisel3.util._
import freechips.rocketchip.amba.axi4._
import rvtng.bus.AXI4URAMUser
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}
import rvtng.utils.{ControlStatusRegistersCore, InstScoreboard}
import xs.utils.mbist.MbistPipeline

class NeoDMATop(params: NeoDMAParams = NeoDMAParams()) extends Module {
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
    enableCksum = false
  ))
  private val scoreboard = Module(new InstScoreboard(params.maxOutStanding))
  private val dispatcher = Module(new NeoDMATaskDispatcher(params))
  private val taskGen = Module(new NeoDMATaskGen(params))
  // 先让 RTBuffer 收拢 64 个 bank；随后注册的 square queue 与 metadata 归入 ControlBlock。
  private val rotb = Module(new NeoDMAROTB(params))
  private val reader = Module(new NeoDMAReader(params))
  private val writeController = Module(new NeoDMAWriteController(params))
  private val axiWriter = Module(new NeoDMAAXIWriter(params))
  private val uramWriter = Module(new NeoDMAURAMWriter(params))

  MbistPipeline.PlaceMbistPipeline(1, "ControlBlock", true)
  MbistPipeline.PlaceMbistPipeline(5, "RVT_DMA", true)

  val uram = IO(MixedVec(Seq(reader.uram.cloneType, uramWriter.uram.cloneType, dispatcher.uram.cloneType)))

  private val instruction = instReq.bits.instWord
  private val decodeTask = instruction(31, 25) === 0b0000100.U
  private val decodeCsr = instruction(31, 23) === 0b000000001.U
  private val decodeScoreboard = instruction(31, 23) === 0b000000000.U
  private val decodeIllegal = !(decodeTask || decodeCsr || decodeScoreboard)

  dispatcher.instReq.bits := instReq.bits
  dispatcher.instReq.valid := instReq.valid && decodeTask
  dispatcher.control := csr.groupCtrlOut
  csr.groupCtrlAddr := instruction(params.tcsrBankBits + 19, 20)

  csr.instReq.bits := instReq.bits
  csr.instReq.valid := instReq.valid && decodeCsr
  scoreboard.io.instReq.bits := instReq.bits
  scoreboard.io.instReq.valid := instReq.valid && decodeScoreboard
  instReq.ready := decodeTask && dispatcher.instReq.ready ||
    decodeCsr && csr.instReq.ready ||
    decodeScoreboard && scoreboard.io.instReq.ready || decodeIllegal
  assert(!(instReq.valid && decodeIllegal))

  scoreboard.io.instIssue := dispatcher.instReq.fire
  scoreboard.io.instCommit := writeController.taskDone.valid
  scoreboard.io.sbComp <> sbComp

  private val responseArbiter = Module(new RRArbiter(new TensorResp, 2))
  responseArbiter.io.in(0) <> csr.instResp
  responseArbiter.io.in(1) <> scoreboard.io.instResp
  instResp <> responseArbiter.io.out

  // 任务、读事务、方阵数据和写事务依次通过各级流水接口。
  taskGen.taskIn <> dispatcher.taskOut
  taskGen.squareOut <> rotb.squareIn
  taskGen.release <> rotb.release
  reader.readReq <> taskGen.readOut
  rotb.transactionIn <> reader.transactionOut

  writeController.writeIn <> rotb.writeOut
  axiWriter.writeReq.bits := writeController.writeOut.bits
  axiWriter.writeReq.valid := writeController.writeOut.valid && writeController.writeOut.bits.isDram
  uramWriter.writeReq.bits := writeController.writeOut.bits
  uramWriter.writeReq.valid := writeController.writeOut.valid && !writeController.writeOut.bits.isDram
  writeController.writeOut.ready := Mux(
    writeController.writeOut.bits.isDram,
    axiWriter.writeReq.ready,
    uramWriter.writeReq.ready
  )

  private val completionArbiter = Module(new RRArbiter(UInt(params.log2MaxOutStanding.W), 2))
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

  axi.ar <> reader.axi.ar
  axi.r <> reader.axi.r
  axi.aw <> axiWriter.axi.aw
  axi.w <> axiWriter.axi.w
  axi.b <> axiWriter.axi.b
}
