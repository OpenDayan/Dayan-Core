package rvtng.neomat

import chisel3._
import chisel3.util._

class ConvConsumerTaskGen(params: MatParams) extends Module {
  private val coTileStep = params.sN * params.cN
  private val baseCiTileStep = params.sK * params.cK
  private val wTileStep = params.sM * params.cM
  private val subCoStep = params.cN
  private val baseSubCiStep = params.cK
  private val subWStep = params.cM
  private val fp4CiTileStep = baseCiTileStep * 4
  private val fp4SubCiStep = baseSubCiStep * 4

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvConsumerTaskGenCmd(params)))
    val cmdOut = Decoupled(new DPACalcCmd(params))
    val aAck = Flipped(Decoupled(new MatProducerAck(params, params.log2CountATile)))
    val bAck = Flipped(Decoupled(new MatProducerAck(params, params.log2CountBTile)))
    val ppAlloc = Flipped(Decoupled(Bool()))
  })

  val valid = RegInit(false.B)
  val finish = Wire(Bool())
  io.cmdIn.ready := !valid || finish
  val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)
  val wideK = NeoMatDataType.is4BitK(cmd.dataType)
  val ciTileStep = Mux(wideK, fp4CiTileStep.U(params.MNKWidth.W), baseCiTileStep.U(params.MNKWidth.W))
  val subCiStep = Mux(wideK, fp4SubCiStep.U(params.MNKWidth.W), baseSubCiStep.U(params.MNKWidth.W))

  val aScoreBoard = Mem(params.countATile, UInt(params.log2CountATile.W))
  val bScoreBoard = Mem(params.countBTile, UInt(params.log2CountBTile.W))

  val curR = Reg(UInt(params.MNKWidth.W))
  val curS = Reg(UInt(params.MNKWidth.W))
  val curH = Reg(UInt(params.MNKWidth.W))
  val curCiTile = Reg(UInt(params.MNKWidth.W))
  val curWTile = Reg(UInt(params.MNKWidth.W))
  val curCoTile = Reg(UInt(params.MNKWidth.W))
  val curSubCi = Reg(UInt(params.MNKWidth.W))
  val curSubW = Reg(UInt(params.MNKWidth.W))
  val curSubCo = Reg(UInt(params.MNKWidth.W))

  val lastR = curR + 1.U >= cmd.taskHk
  val lastS = curS + 1.U >= cmd.taskWk
  val lastH = curH + 1.U >= cmd.taskHo
  val remainingCiTile = Mux(curCiTile < cmd.taskCi, cmd.taskCi - curCiTile, 0.U)
  val remainingWTile = Mux(curWTile < cmd.taskWo, cmd.taskWo - curWTile, 0.U)
  val remainingCoTile = Mux(curCoTile < cmd.taskCo, cmd.taskCo - curCoTile, 0.U)
  val activeCiBlock = Mux(remainingCiTile > ciTileStep, ciTileStep, remainingCiTile)
  val activeWBlock = Mux(remainingWTile > wTileStep.U, wTileStep.U, remainingWTile)
  val activeCoBlock = Mux(remainingCoTile > coTileStep.U, coTileStep.U, remainingCoTile)
  val lastCiTile = curCiTile + ciTileStep >= cmd.taskCi
  val lastWTile = curWTile + wTileStep.U >= cmd.taskWo
  val lastCoTile = curCoTile + coTileStep.U >= cmd.taskCo
  val lastSubCi = curSubCi + subCiStep >= activeCiBlock
  val lastSubW = curSubW + subWStep.U >= activeWBlock
  val lastSubCo = curSubCo + subCoStep.U >= activeCoBlock

  finish := valid & io.cmdOut.fire &
    lastR & lastS & lastH &
    lastCiTile & lastWTile & lastCoTile &
    lastSubCi & lastSubW & lastSubCo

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
    curCoTile := 0.U
    curSubCi := 0.U
    curSubW := 0.U
    curSubCo := 0.U
  }.elsewhen(io.cmdOut.fire) {
    when(lastSubCo) {
      curSubCo := 0.U
      when(lastSubW) {
        curSubW := 0.U
        when(lastSubCi) {
          curSubCi := 0.U
          when(lastCoTile) {
            curCoTile := 0.U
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
                curCiTile := curCiTile + ciTileStep
              }
            }.otherwise {
              curWTile := curWTile + wTileStep.U
            }
          }.otherwise {
            curCoTile := curCoTile + coTileStep.U
          }
        }.otherwise {
          curSubCi := curSubCi + subCiStep
        }
      }.otherwise {
        curSubW := curSubW + subWStep.U
      }
    }.otherwise {
      curSubCo := curSubCo + subCoStep.U
    }
  }

  val baseSubCiIdx = curSubCi >> params.log2CK
  val fp4SubCiIdx = curSubCi >> (params.log2CK + 2)
  val subCiIdx = Mux(wideK, fp4SubCiIdx, baseSubCiIdx)
  val subWIdx = curSubW / subWStep.U
  val subCoIdx = curSubCo / subCoStep.U
  val aScoreBoardIdx = (subCiIdx << params.log2SM).asUInt | subWIdx
  val bScoreBoardIdx = (subCoIdx << params.log2SK).asUInt | subCiIdx

  val aFetch = curCoTile === 0.U && curSubCo === 0.U
  val bFetch = curSubW === 0.U
  val cClear = curSubCi === 0.U
  val cWriteback = lastSubCi

  io.cmdOut.valid := valid &
    (!aFetch || io.aAck.valid) &
    (!bFetch || io.bAck.valid) &
    (!cWriteback || io.ppAlloc.valid)

  val selectedRegA = Mux(aFetch, io.aAck.bits.regId, aScoreBoard.read(aScoreBoardIdx))
  val selectedRegB = Mux(bFetch, io.bAck.bits.regId, bScoreBoard.read(bScoreBoardIdx))
  io.cmdOut.bits.regA := selectedRegA
  io.cmdOut.bits.regB := selectedRegB
  io.cmdOut.bits.regC := (subWIdx << params.log2SN).asUInt | subCoIdx
  io.cmdOut.bits.cSlotMask := VecInit.tabulate(params.countCTile) { slot =>
    val wSlot = slot / params.sN
    val coSlot = slot % params.sN
    (activeWBlock > (wSlot * params.cM).U) &&
      (activeCoBlock > (coSlot * params.cN).U)
  }.asUInt
  io.cmdOut.bits.releaseA := lastCoTile & lastSubCo
  io.cmdOut.bits.releaseB := lastSubW
  io.cmdOut.bits.dataType := cmd.dataType
  io.cmdOut.bits.bf16 := cmd.bf16
  io.cmdOut.bits.clear := cClear
  io.cmdOut.bits.writeback := cWriteback

  io.aAck.ready := aFetch & io.cmdOut.fire
  io.bAck.ready := bFetch & io.cmdOut.fire
  io.ppAlloc.ready := cWriteback & io.cmdOut.fire

  when(io.aAck.fire) {
    aScoreBoard(aScoreBoardIdx) := io.aAck.bits.regId
  }
  when(io.bAck.fire) {
    bScoreBoard(bScoreBoardIdx) := io.bAck.bits.regId
  }
}
