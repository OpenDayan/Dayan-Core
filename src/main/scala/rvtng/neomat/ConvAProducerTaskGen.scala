package rvtng.neomat

import chisel3._
import chisel3.util._

//  A producer 循环:
// r -> s -> h -> ciTile -> wTile -> subCiTile -> subWTile
// 每个 leaf 产出一次 A load。
class ConvAProducerTaskGen(params: MatParams) extends Module {
  private val cW = params.cM
  private val wBlock = params.sM * cW
  private val baseCiStep = params.cK
  private val baseCiBlock = params.sK * baseCiStep
  private val fp4CiStep = baseCiStep * 4
  private val fp4CiBlock = baseCiBlock * 4

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvAProducerTaskGenCmd(params)))
    val cmdOut = Decoupled(new DPALoadCmd(params, params.log2CountATile))
    val ackIn = Input(Bool())
    val ackOut = Decoupled(new MatProducerAck(params, params.log2CountATile))
    val releaseIn = Input(Bool())
  })

  val valid = RegInit(false.B)
  val finish = Wire(Bool())
  io.cmdIn.ready := !valid || finish
  val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)
  val wideK = NeoMatDataType.is4BitK(cmd.dataType)
  val ciStep = Mux(wideK, fp4CiStep.U(params.MNKWidth.W), baseCiStep.U(params.MNKWidth.W))
  val ciBlock = Mux(wideK, fp4CiBlock.U(params.MNKWidth.W), baseCiBlock.U(params.MNKWidth.W))

  val trFreeCount = RegInit((1 << params.log2CountATile).U)
  val trRdyCount = RegInit(0.U((params.log2CountATile + 1).W))
  val trAllocHead = RegInit(0.U(params.log2CountATile.W))
  val trAckHead = RegInit(0.U(params.log2CountATile.W))

  when(io.cmdOut.fire) {
    trAllocHead := trAllocHead + 1.U
  }
  when(io.ackOut.fire) {
    trAckHead := trAckHead + 1.U
  }

  io.cmdOut.valid := valid & (trFreeCount =/= 0.U)
  io.cmdOut.bits.regId := trAllocHead
  io.ackOut.valid := trRdyCount =/= 0.U
  io.ackOut.bits.regId := trAckHead

  trFreeCount := trFreeCount + io.releaseIn.asUInt - io.cmdOut.fire.asUInt
  trRdyCount := trRdyCount + io.ackIn.asUInt - io.ackOut.fire.asUInt

  val curR = Reg(UInt(params.MNKWidth.W))
  val curS = Reg(UInt(params.MNKWidth.W))
  val curH = Reg(UInt(params.MNKWidth.W))
  val curCiTile = Reg(UInt(params.MNKWidth.W))
  val curWTile = Reg(UInt(params.MNKWidth.W))
  val curSubCiTile = Reg(UInt(params.MNKWidth.W))
  val curSubWTile = Reg(UInt(params.MNKWidth.W))

  val loopState = Wire(new ConvAProducerLoopState(params))
  loopState.r := curR
  loopState.s := curS
  loopState.h := curH
  loopState.ciTile := curCiTile
  loopState.wTile := curWTile
  loopState.subCiTile := curSubCiTile
  loopState.subWTile := curSubWTile

  val addrInfo = ConvAddressGen.aLoad(params, cmd, loopState)
  val ciIndex = curCiTile + curSubCiTile
  val baseScaleCiGroup = ciIndex >> params.log2CK
  val fp4ScaleCiGroup = ciIndex >> (params.log2CK + 2)
  val scaleCiGroup = Mux(NeoMatDataType.isMXFP4(cmd.dataType), fp4ScaleCiGroup, baseScaleCiGroup)
  dontTouch(addrInfo)

  val lastR = curR === (cmd.taskHk - 1.U)
  val lastS = curS === (cmd.taskWk - 1.U)
  val lastH = curH === (cmd.taskHo - 1.U)
  val nextCiTile = curCiTile + ciBlock
  val nextWTile = curWTile + wBlock.U
  val remainingCiTile = Mux(curCiTile < cmd.taskCi, cmd.taskCi - curCiTile, 0.U)
  val remainingWTile = Mux(curWTile < cmd.taskWo, cmd.taskWo - curWTile, 0.U)
  val activeCiBlock = Mux(remainingCiTile > ciBlock, ciBlock, remainingCiTile)
  val activeWBlock = Mux(remainingWTile > wBlock.U, wBlock.U, remainingWTile)
  val lastCiTile = nextCiTile >= cmd.taskCi
  val lastWTile = nextWTile >= cmd.taskWo
  val lastSubCiTile = curSubCiTile + ciStep >= activeCiBlock
  val lastSubWTile = curSubWTile + cW.U >= activeWBlock

  finish := valid & io.cmdOut.fire &
    lastR & lastS & lastH &
    lastCiTile & lastWTile &
    lastSubCiTile & lastSubWTile

  when(io.cmdIn.fire) {
    valid := true.B
  }.elsewhen(finish) {
    valid := false.B
  }

  when(io.cmdIn.fire) {
    curR := 0.U
    curS := 0.U
    curH := 0.U
    curCiTile := 0.U
    curWTile := 0.U
    curSubCiTile := 0.U
    curSubWTile := 0.U
  }.elsewhen(io.cmdOut.fire) {
    when(lastSubWTile) {
      curSubWTile := 0.U
      when(lastSubCiTile) {
        curSubCiTile := 0.U
        when(lastWTile) {
          curWTile := 0.U
          when(lastCiTile) {
            curCiTile := 0.U
            when(lastH) {
              curH := 0.U
              when(lastS) {
                curS := 0.U
                when(lastR) {
                  curR := 0.U
                }.otherwise {
                  curR := curR + 1.U
                }
              }.otherwise {
                curS := curS + 1.U
              }
            }.otherwise {
              curH := curH + 1.U
            }
          }.otherwise {
            curCiTile := nextCiTile
          }
        }.otherwise {
          curWTile := nextWTile
        }
      }.otherwise {
        curSubCiTile := curSubCiTile + ciStep
      }
    }.otherwise {
      curSubWTile := curSubWTile + cW.U
    }
  }

  // A producer 与 GEMM/B producer 一样采用动态 regId 分配，消费者通过
  // ack 阶段记录 subCi/subW -> regId 的映射关系。
  io.cmdOut.bits.dataType := cmd.dataType
  io.cmdOut.bits.wideK := wideK
  io.cmdOut.bits.addr := addrInfo.addr
  io.cmdOut.bits.stride := addrInfo.stride
  io.cmdOut.bits.swizzle := cmd.swizzle
  io.cmdOut.bits.zeroPad.hiValid := addrInfo.hiValid
  io.cmdOut.bits.zeroPad.wiValidMask := addrInfo.wiValidMask
  io.cmdOut.bits.scale.enable := cmd.scaleEnable && addrInfo.tileValid
  io.cmdOut.bits.scale.addr := cmd.scaleBaseAddr +
    addrInfo.hi * cmd.scaleHiStride +
    addrInfo.wi * cmd.scaleWiStride +
    scaleCiGroup
  io.cmdOut.bits.scale.stride := cmd.scaleWiStride
  io.cmdOut.bits.scale.zeroPad.hiValid := addrInfo.hiValid
  io.cmdOut.bits.scale.zeroPad.wiValidMask := addrInfo.wiValidMask
}
