package rvtng.top

import chisel3._
import chisel3.util._

class RVTNGInstDispatch extends Module {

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

  private val instQ = Queue(instReq, 2)

  // Decoder Logic here
  private val inst = instQ.bits.instWord
  private val decodeIsTCSRorScoreboard = inst(31, 27) === 0.U
  private val decodeUnit = inst(26, 23)
  private val decodeUnitSb = inst(16, 13)

  private val decodeIs64B = inst(6, 0) === "h3f".U
  private val decodeIs32B = inst(6, 0) === "h0b".U

  private val decodeIsScoreboard = decodeIsTCSRorScoreboard && decodeUnit === 0.U && decodeUnitSb === 0.U && decodeIs32B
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
  private val illegal = !(decodeIsScoreboard | decodeIsMat | decodeIsDma | decodeIsVec | decodeIsMacro)
  chisel3.assert(!(illegal & instQ.valid))

  sbReq.bits    := instQ.bits
  matReq.bits   := instQ.bits
  dmaReq.bits   := instQ.bits
  vecReq.bits   := instQ.bits
  macroReq.bits := instQ.bits
  sbReq.valid  := instQ.valid & decodeIsScoreboard
  matReq.valid := instQ.valid & decodeIsMat
  dmaReq.valid := instQ.valid & decodeIsDma
  vecReq.valid := instQ.valid & decodeIsVec
  macroReq.valid := instQ.valid & decodeIsMacro

  instQ.ready := (sbReq.ready  & decodeIsScoreboard) | (matReq.ready & decodeIsMat) |
                 (dmaReq.ready & decodeIsDma)        | (vecReq.ready & decodeIsVec)     |
                 (macroReq.ready & decodeIsMacro)    |
                  illegal

  // RR-Arbiter of write-back
  private val arb = Module(new RRArbiter(instResp.bits.cloneType, 5, initLastGrant = true)).io
  arb.in(0) <> sbResp
  arb.in(1) <> matResp
  arb.in(2) <> dmaResp
  arb.in(3) <> vecResp
  arb.in(4) <> macroResp
  instResp <> arb.out

}
