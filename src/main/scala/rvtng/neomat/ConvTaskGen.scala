package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

class ConvTaskGen(params: MatParams) extends Module {
  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvTask(params)))
    val ldA = Decoupled(new DPALoadCmd(params, params.log2CountATile))
    val ldAAck = Input(Bool())
    val ldARelease = Input(Bool())
    val ldB = Decoupled(new DPALoadCmd(params, params.log2CountBTile))
    val ldBAck = Input(Bool())
    val ldBRelease = Input(Bool())
    val calc = Decoupled(new DPACalcCmd(params))
    val pp = Decoupled(new DPAPostProcessCmd(params))
    val ppAlloc = Flipped(Decoupled(Bool()))
  })

  val pA = Module(new ConvAProducerTaskGen(params))
  val pB = Module(new ConvBProducerTaskGen(params))
  val c = Module(new ConvConsumerTaskGen(params))
  val pp = Module(new ConvPostProcessTaskGen(params))

  io.ldA <> Queue(pA.io.cmdOut, 2)
  pA.io.ackIn := io.ldAAck
  pA.io.releaseIn := io.ldARelease

  io.ldB <> Queue(pB.io.cmdOut, 2)
  pB.io.ackIn := io.ldBAck
  pB.io.releaseIn := io.ldBRelease

  c.io.aAck <> pA.io.ackOut
  c.io.bAck <> pB.io.ackOut
  c.io.ppAlloc <> io.ppAlloc
  io.calc <> Queue(c.io.cmdOut, 2)
  io.pp <> Queue(pp.io.cmdOut, 2)

  val aCmd = Wire(DecoupledIO(new ConvAProducerTaskGenCmd(params)))
  aCmd.valid := io.cmdIn.fire
  aCmd.bits.dataType := io.cmdIn.bits.dataType
  aCmd.bits.bf16 := io.cmdIn.bits.bf16
  aCmd.bits.addr := io.cmdIn.bits.aBaseAddr
  aCmd.bits.scaleEnable := io.cmdIn.bits.scaleEnable
  aCmd.bits.scaleBaseAddr := io.cmdIn.bits.aScaleBaseAddr
  aCmd.bits.scaleWiStride := io.cmdIn.bits.scaleWiStride
  aCmd.bits.scaleHiStride := io.cmdIn.bits.scaleHiStride
  aCmd.bits.hiStride := io.cmdIn.bits.hiStride
  aCmd.bits.wiStride := io.cmdIn.bits.wiStride
  aCmd.bits.swizzle := io.cmdIn.bits.ASwizzleMBS
  aCmd.bits.uramRange := io.cmdIn.bits.uramRange
  aCmd.bits.taskHi := io.cmdIn.bits.taskHi
  aCmd.bits.taskWi := io.cmdIn.bits.taskWi
  aCmd.bits.taskCi := io.cmdIn.bits.taskCi
  aCmd.bits.taskHk := io.cmdIn.bits.taskHk
  aCmd.bits.taskWk := io.cmdIn.bits.taskWk
  aCmd.bits.taskHo := io.cmdIn.bits.taskHo
  aCmd.bits.taskWo := io.cmdIn.bits.taskWo
  aCmd.bits.strideH := io.cmdIn.bits.strideH
  aCmd.bits.strideW := io.cmdIn.bits.strideW
  aCmd.bits.dilationH := io.cmdIn.bits.dilationH
  aCmd.bits.dilationW := io.cmdIn.bits.dilationW
  aCmd.bits.padU := io.cmdIn.bits.padU
  aCmd.bits.padL := io.cmdIn.bits.padL

  val bCmd = Wire(DecoupledIO(new ConvBProducerTaskGenCmd(params)))
  bCmd.valid := io.cmdIn.fire
  bCmd.bits.dataType := io.cmdIn.bits.dataType
  bCmd.bits.bf16 := io.cmdIn.bits.bf16
  bCmd.bits.addr := io.cmdIn.bits.bBaseAddr
  bCmd.bits.scaleEnable := io.cmdIn.bits.scaleEnable
  bCmd.bits.scaleBaseAddr := io.cmdIn.bits.bScaleBaseAddr
  bCmd.bits.scaleWkStride := io.cmdIn.bits.scaleWkStride
  bCmd.bits.scaleHkStride := io.cmdIn.bits.scaleHkStride
  bCmd.bits.scaleCoStride := io.cmdIn.bits.scaleCoStride
  bCmd.bits.coStride := io.cmdIn.bits.coStride
  bCmd.bits.hkStride := io.cmdIn.bits.hkStride
  bCmd.bits.wkStride := io.cmdIn.bits.wkStride
  bCmd.bits.swizzle := io.cmdIn.bits.BSwizzleMBS
  bCmd.bits.uramRange := io.cmdIn.bits.uramRange
  bCmd.bits.taskCi := io.cmdIn.bits.taskCi
  bCmd.bits.taskCo := io.cmdIn.bits.taskCo
  bCmd.bits.taskHk := io.cmdIn.bits.taskHk
  bCmd.bits.taskWk := io.cmdIn.bits.taskWk
  bCmd.bits.taskHo := io.cmdIn.bits.taskHo
  bCmd.bits.taskWo := io.cmdIn.bits.taskWo

  val cCmd = Wire(DecoupledIO(new ConvConsumerTaskGenCmd(params)))
  cCmd.valid := io.cmdIn.fire
  cCmd.bits.dataType := io.cmdIn.bits.dataType
  cCmd.bits.bf16 := io.cmdIn.bits.bf16
  cCmd.bits.taskCi := io.cmdIn.bits.taskCi
  cCmd.bits.taskCo := io.cmdIn.bits.taskCo
  cCmd.bits.taskHk := io.cmdIn.bits.taskHk
  cCmd.bits.taskWk := io.cmdIn.bits.taskWk
  cCmd.bits.taskHo := io.cmdIn.bits.taskHo
  cCmd.bits.taskWo := io.cmdIn.bits.taskWo

  val ppCmd = Wire(DecoupledIO(new ConvPostProcessTaskGenCmd(params)))
  ppCmd.valid := io.cmdIn.fire
  ppCmd.bits.dataType := io.cmdIn.bits.dataType
  ppCmd.bits.addr := io.cmdIn.bits.cBaseAddr
  ppCmd.bits.hoStride := io.cmdIn.bits.hoStride
  ppCmd.bits.woStride := io.cmdIn.bits.woStride
  ppCmd.bits.swizzle := io.cmdIn.bits.CSwizzleMBS
  ppCmd.bits.uramRange := io.cmdIn.bits.uramRange
  ppCmd.bits.taskCi := io.cmdIn.bits.taskCi
  ppCmd.bits.taskCo := io.cmdIn.bits.taskCo
  ppCmd.bits.taskHk := io.cmdIn.bits.taskHk
  ppCmd.bits.taskWk := io.cmdIn.bits.taskWk
  ppCmd.bits.taskHo := io.cmdIn.bits.taskHo
  ppCmd.bits.taskWo := io.cmdIn.bits.taskWo
  ppCmd.bits.accumulate := io.cmdIn.bits.mma

  pA.io.cmdIn <> Queue(aCmd, 2)
  pB.io.cmdIn <> Queue(bCmd, 2)
  c.io.cmdIn <> Queue(cCmd, 2)
  pp.io.cmdIn <> Queue(ppCmd, 2)

  io.cmdIn.ready := aCmd.ready & bCmd.ready & cCmd.ready & ppCmd.ready
}

object ConvTaskGen extends App {
  ChiselStage.emitSystemVerilog(
    new ConvTaskGen(MatParams(
      sM = 2, sN = 2, sK = 16
    )),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/ConvTaskGen"
    )
  )
}
