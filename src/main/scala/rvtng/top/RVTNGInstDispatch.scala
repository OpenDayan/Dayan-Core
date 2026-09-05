package rvtng.top

import chisel3._
import chisel3.util._
import rvtng.res.ResourceTcsr
import rvtng.utils.{Context, RVTGlobalControlStatusRegisters, RVTIntPlacer}

class RVTNGInstDispatch(
  enableMat: Boolean = true,
  enableLSU: Boolean = true,
  enableVec: Boolean = true,
  enableMacro: Boolean = true
) extends Module {

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))

  val matReq = IO(Decoupled(new TensorInst))
  val matResp = IO(Flipped(Decoupled(new TensorResp)))
  val dmaReq = IO(Decoupled(new TensorInst))
  val dmaResp = IO(Flipped(Decoupled(new TensorResp)))
  val vecReq = IO(Decoupled(new TensorInst))
  val vecResp = IO(Flipped(Decoupled(new TensorResp)))
  val macroReq = IO(Decoupled(new TensorInst))
  val macroResp = IO(Flipped(Decoupled(new TensorResp)))
  val sbReq = IO(Decoupled(new TensorInst))
  val sbResp = IO(Flipped(Decoupled(new TensorResp)))
  val intReq = IO(Decoupled(new TensorInst))
  val intResp = IO(Flipped(Decoupled(new TensorResp)))
  val resourceReq = IO(Decoupled(new TensorInst))
  val resourceResp = IO(Flipped(Decoupled(new TensorResp)))

  private val instQ = Queue(instReq, 2)

  // Decoder Logic here
  private val inst = instQ.bits.instWord
  private val decodeIsTCSRorScoreboard = inst(31, 27) === 0.U
  private val decodeUnit = inst(26, 23)
  private val decodeUnitSb = inst(22, 13)

  private val decodeIs64B = inst(6, 0) === "h3f".U
  private val decodeIs32B = inst(6, 0) === "h0b".U

  private val decodeIsScoreboard = decodeIsTCSRorScoreboard && decodeUnit === 0.U && decodeUnitSb === 0.U && decodeIs32B
  // Context2 与全部 Resource TCSR 先交给 LocalScheduler，Produce 写登记成功后再送执行单元。
  private val decodeIsResource = ResourceTcsr.handles(inst)
  private val decodeIsContext = decodeIsTCSRorScoreboard && decodeUnit === 0.U &&
    inst(22, 13) === Context.address.U && decodeIs32B
  private val decodeIsContextRead = decodeIsContext && inst(12)
  private val decodeIsContextWrite = decodeIsContext && !inst(12)
  private val decodeIsGlobalCsr = decodeIsTCSRorScoreboard &&
    decodeUnit === RVTGlobalControlStatusRegisters.UnitId.U && decodeIs32B
  private val decodeIsDmaTcsr = decodeIsTCSRorScoreboard && (decodeUnit === 1.U || decodeUnit === 0.U && decodeUnitSb === 1.U) && decodeIs32B
  private val decodeIsDmaInst = (inst & "hff00007f".U) === "h0800000b".U
  private val decodeIsDma = decodeIsDmaTcsr || decodeIsDmaInst
  private val decodeIsMatTcsr = decodeIsTCSRorScoreboard && (decodeUnit === 2.U || decodeUnit === 0.U && decodeUnitSb === 2.U) && decodeIs32B
  private val decodeIsMatInst = decodeIs32B && inst(31, 29) === 1.U && (inst(14, 13) === 0.U || inst(14, 13) === 1.U || inst(14, 12) === 4.U)
  private val decodeIsMat = decodeIsMatTcsr || decodeIsMatInst
  private val decodeIsVecTcsr = decodeIsTCSRorScoreboard && (decodeUnit === 3.U || decodeUnit === 0.U && decodeUnitSb === 3.U) && decodeIs32B
  private val decodeIsVecInst = decodeIs32B && !decodeIsTCSRorScoreboard && !decodeIsDma && !decodeIsMat
  private val decodeIsVec = decodeIsVecTcsr || decodeIsVecInst
  private val decodeIsMacro = (decodeIsTCSRorScoreboard && (decodeUnit === 4.U || decodeUnit === 0.U && decodeUnitSb === 4.U) && decodeIs32B) || decodeIs64B
  private val illegal = !(decodeIsScoreboard | decodeIsContext | decodeIsGlobalCsr | decodeIsResource |
    decodeIsMat | decodeIsDma | decodeIsVec | decodeIsMacro)

  sbReq.bits    := instQ.bits
  matReq.bits   := instQ.bits
  dmaReq.bits   := instQ.bits
  vecReq.bits   := instQ.bits
  macroReq.bits := instQ.bits
  intReq.bits   := instQ.bits
  resourceReq.bits := instQ.bits
  private val contextWriteValid = instQ.valid && decodeIsContextWrite
  private val matContextReady = if (enableMat) matReq.ready else true.B
  private val dmaContextReady = if (enableLSU) dmaReq.ready else true.B
  private val vecContextReady = if (enableVec) vecReq.ready else true.B
  private val macroContextReady = if (enableMacro) macroReq.ready else true.B
  private val allContextTargetsReady = matContextReady && dmaContextReady &&
    vecContextReady && macroContextReady

  sbReq.valid := instQ.valid && decodeIsScoreboard
  intReq.valid := instQ.valid && decodeIsGlobalCsr
  resourceReq.valid := instQ.valid && decodeIsResource
  matReq.valid := instQ.valid && decodeIsMat ||
    (if (enableMat) contextWriteValid && dmaContextReady && vecContextReady && macroContextReady else false.B)
  dmaReq.valid := instQ.valid && decodeIsDma ||
    (if (enableLSU) contextWriteValid && matContextReady && vecContextReady && macroContextReady else false.B)
  vecReq.valid := instQ.valid && decodeIsVec ||
    (if (enableVec) contextWriteValid && matContextReady && dmaContextReady && macroContextReady else false.B)
  macroReq.valid := instQ.valid && decodeIsMacro ||
    (if (enableMacro) contextWriteValid && matContextReady && dmaContextReady && vecContextReady else false.B)

  RVTIntPlacer("instruction_decode_error", instQ.fire && illegal, inst(31, 0))

  private val contextReg = RegInit(Context.default)
  private val contextResp = Wire(Decoupled(new TensorResp))
  contextResp.valid := instQ.valid && decodeIsContextRead
  contextResp.bits.rd := inst(11, 7)
  contextResp.bits.data := Context.encode(contextReg)

  instQ.ready := (sbReq.ready  & decodeIsScoreboard) | (matReq.ready & decodeIsMat) |
                 (dmaReq.ready & decodeIsDma)        | (vecReq.ready & decodeIsVec)     |
                 (macroReq.ready & decodeIsMacro)    |
                 (intReq.ready & decodeIsGlobalCsr)  |
                 (resourceReq.ready & decodeIsResource) |
                 (allContextTargetsReady & decodeIsContextWrite) |
                 (contextResp.ready & decodeIsContextRead) |
                  illegal

  when(instQ.fire && decodeIsContextWrite) {
    contextReg := Context.decode(instQ.bits.rdData)
  }

  // RR-Arbiter of write-back
  private val arb = Module(new RRArbiter(instResp.bits.cloneType, 8, initLastGrant = true)).io
  arb.in(0) <> sbResp
  arb.in(1) <> matResp
  arb.in(2) <> dmaResp
  arb.in(3) <> vecResp
  arb.in(4) <> macroResp
  arb.in(5) <> contextResp
  arb.in(6) <> intResp
  arb.in(7) <> resourceResp
  instResp <> Queue(arb.out, 2)

}
