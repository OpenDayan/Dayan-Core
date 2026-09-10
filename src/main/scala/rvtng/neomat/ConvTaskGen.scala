package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

class ConvTaskGen(matParams: MatTaskConfig) extends Module {
  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvTask(matParams)))
    val ldA = Decoupled(new DPALoadCmd(matParams, matParams.log2CountATile))
    val ldAAck = Input(Bool())
    val ldARelease = Input(Bool())
    val ldB = Decoupled(new DPALoadCmd(matParams, matParams.log2CountBTile))
    val ldBAck = Input(Bool())
    val ldBRelease = Input(Bool())
    val calc = Decoupled(new DPACalcCmd(matParams))
    val pp = Decoupled(new DPAPostProcessCmd(matParams))
    val ppAlloc = Flipped(Decoupled(Bool()))
  })

  private val cmdIn = Queue(io.cmdIn, 8)

  val pA = Module(new ConvAProducerTaskGen(matParams))
  val pB = Module(new ConvBProducerTaskGen(matParams))
  val c = Module(new ConvConsumerTaskGen(matParams))
  val pp = Module(new ConvPostProcessTaskGen(matParams))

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

  val aCmd = Wire(DecoupledIO(new ConvAProducerTaskGenCmd(matParams)))
  aCmd.valid := cmdIn.fire
  aCmd.bits.dataType := cmdIn.bits.dataType
  aCmd.bits.bf16 := cmdIn.bits.bf16
  aCmd.bits.addr := cmdIn.bits.aBaseAddr
  aCmd.bits.scaleBaseAddr := cmdIn.bits.aScaleBaseAddr
  aCmd.bits.scaleBlockStride := cmdIn.bits.aScaleBlockStride
  aCmd.bits.hiStride := cmdIn.bits.hiStride
  aCmd.bits.wiStride := cmdIn.bits.wiStride
  aCmd.bits.swizzle := cmdIn.bits.ASwizzleMBS
  aCmd.bits.uramRange := cmdIn.bits.uramRange
  aCmd.bits.taskHi := cmdIn.bits.taskHi
  aCmd.bits.taskWi := cmdIn.bits.taskWi
  aCmd.bits.taskCi := cmdIn.bits.taskCi
  aCmd.bits.taskHk := cmdIn.bits.taskHk
  aCmd.bits.taskWk := cmdIn.bits.taskWk
  aCmd.bits.taskHo := cmdIn.bits.taskHo
  aCmd.bits.taskWo := cmdIn.bits.taskWo
  aCmd.bits.strideH := cmdIn.bits.strideH
  aCmd.bits.strideW := cmdIn.bits.strideW
  aCmd.bits.dilationH := cmdIn.bits.dilationH
  aCmd.bits.dilationW := cmdIn.bits.dilationW
  aCmd.bits.padU := cmdIn.bits.padU
  aCmd.bits.padL := cmdIn.bits.padL
  aCmd.bits.strideDilationH := cmdIn.bits.strideDilationH
  aCmd.bits.strideDilationW := cmdIn.bits.strideDilationW

  val bCmd = Wire(DecoupledIO(new ConvBProducerTaskGenCmd(matParams)))
  bCmd.valid := cmdIn.fire
  bCmd.bits.dataType := cmdIn.bits.dataType
  bCmd.bits.bf16 := cmdIn.bits.bf16
  bCmd.bits.addr := cmdIn.bits.bBaseAddr
  bCmd.bits.scaleBaseAddr := cmdIn.bits.bScaleBaseAddr
  bCmd.bits.scaleBlockStride := cmdIn.bits.bScaleBlockStride
  bCmd.bits.coStride := cmdIn.bits.coStride
  bCmd.bits.hkStride := cmdIn.bits.hkStride
  bCmd.bits.wkStride := cmdIn.bits.wkStride
  bCmd.bits.swizzle := cmdIn.bits.BSwizzleMBS
  bCmd.bits.uramRange := cmdIn.bits.uramRange
  bCmd.bits.taskCi := cmdIn.bits.taskCi
  bCmd.bits.taskCo := cmdIn.bits.taskCo
  bCmd.bits.taskHk := cmdIn.bits.taskHk
  bCmd.bits.taskWk := cmdIn.bits.taskWk
  bCmd.bits.taskHo := cmdIn.bits.taskHo
  bCmd.bits.taskWo := cmdIn.bits.taskWo

  val cCmd = Wire(DecoupledIO(new ConvConsumerTaskGenCmd(matParams)))
  cCmd.valid := cmdIn.fire
  cCmd.bits.dataType := cmdIn.bits.dataType
  cCmd.bits.bf16 := cmdIn.bits.bf16
  cCmd.bits.taskCi := cmdIn.bits.taskCi
  cCmd.bits.taskCo := cmdIn.bits.taskCo
  cCmd.bits.taskHk := cmdIn.bits.taskHk
  cCmd.bits.taskWk := cmdIn.bits.taskWk
  cCmd.bits.taskHo := cmdIn.bits.taskHo
  cCmd.bits.taskWo := cmdIn.bits.taskWo

  val ppCmd = Wire(DecoupledIO(new ConvPostProcessTaskGenCmd(matParams)))
  ppCmd.valid := cmdIn.fire
  ppCmd.bits.dataType := cmdIn.bits.dataType
  ppCmd.bits.addr := cmdIn.bits.cBaseAddr
  ppCmd.bits.hoStride := cmdIn.bits.hoStride
  ppCmd.bits.woStride := cmdIn.bits.woStride
  ppCmd.bits.swizzle := cmdIn.bits.CSwizzleMBS
  ppCmd.bits.uramRange := cmdIn.bits.uramRange
  ppCmd.bits.taskCi := cmdIn.bits.taskCi
  ppCmd.bits.taskCo := cmdIn.bits.taskCo
  ppCmd.bits.taskHk := cmdIn.bits.taskHk
  ppCmd.bits.taskWk := cmdIn.bits.taskWk
  ppCmd.bits.taskHo := cmdIn.bits.taskHo
  ppCmd.bits.taskWo := cmdIn.bits.taskWo
  ppCmd.bits.accumulate := cmdIn.bits.mma

  pA.io.cmdIn <> Queue(aCmd, 2)
  pB.io.cmdIn <> Queue(bCmd, 2)
  c.io.cmdIn <> Queue(cCmd, 2)
  pp.io.cmdIn <> Queue(ppCmd, 2)

  cmdIn.ready := aCmd.ready & bCmd.ready & cCmd.ready & ppCmd.ready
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
