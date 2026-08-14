package rvtng.neomat

import chisel3._
import chisel3.util._

// Conv post-process 循环:
// r -> s -> h -> ciTile -> wTile -> coTile -> subW -> subCo
// 每个 leaf 产出一次输出 tile 写回请求，对应 O[h, w +: cW, co +: cCo]。
class ConvPostProcessTaskGen(params: MatParams) extends Module {
  private val baseCiTileStep = params.sK * params.cK
  private val fp4CiTileStep = baseCiTileStep * 4
  private val wTileStep = params.sM * params.cM
  private val coTileStep = params.sN * params.cN
  private val subWStep = params.cM
  private val subCoStep = params.cN

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvPostProcessTaskGenCmd(params)))
    val cmdOut = Decoupled(new DPAPostProcessCmd(params))
  })

  val valid = RegInit(false.B)
  val finish = Wire(Bool())
  io.cmdIn.ready := !valid || finish
  val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)
  val wideK = NeoMatDataType.is4BitK(cmd.dataType)
  val ciTileStep = Mux(wideK, fp4CiTileStep.U(params.MNKWidth.W), baseCiTileStep.U(params.MNKWidth.W))

  val curR = Reg(UInt(params.MNKWidth.W))
  val curS = Reg(UInt(params.MNKWidth.W))
  val curH = Reg(UInt(params.MNKWidth.W))
  val curCiTile = Reg(UInt(params.MNKWidth.W))
  val curWTile = Reg(UInt(params.MNKWidth.W))
  val curCoTile = Reg(UInt(params.MNKWidth.W))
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
  val lastSubW = curSubW + subWStep.U >= activeWBlock
  val lastSubCo = curSubCo + subCoStep.U >= activeCoBlock

  val hAddrOffset = Reg(UInt(params.addrWidth.W))
  val wTileAddrOffset = Reg(UInt(params.addrWidth.W))
  val subWAddrOffset = Reg(UInt(params.addrWidth.W))
  val coTileAddrOffset = Reg(UInt(params.addrWidth.W))
  val subCoAddrOffset = Reg(UInt(params.addrWidth.W))
  val wTileAddrStep = cmd.woStride * wTileStep.U
  val subWAddrStep = cmd.woStride * subWStep.U
  private val coTileAddrStep = (coTileStep * 4).U(params.addrWidth.W)
  private val subCoAddrStep = (subCoStep * 4).U(params.addrWidth.W)
  val curAddr = cmd.addr + hAddrOffset + wTileAddrOffset +
    subWAddrOffset + coTileAddrOffset + subCoAddrOffset
  // clear is row-local: when H advances, curCiTile resets back to 0 for the
  // first reduction pass of the next output-row.
  val firstReduction = curR === 0.U && curS === 0.U && curCiTile === 0.U
  val lastCmd = lastR && lastS && lastH && lastCiTile &&
    lastWTile && lastCoTile && lastSubW && lastSubCo

  finish := valid && io.cmdOut.fire && lastCmd

  when(io.cmdIn.fire) {
    valid := true.B
    curR := 0.U
    curS := 0.U
    curH := 0.U
    curCiTile := 0.U
    curWTile := 0.U
    curCoTile := 0.U
    curSubW := 0.U
    curSubCo := 0.U
    hAddrOffset := 0.U
    wTileAddrOffset := 0.U
    subWAddrOffset := 0.U
    coTileAddrOffset := 0.U
    subCoAddrOffset := 0.U
  }.elsewhen(finish) {
    valid := false.B
  }.elsewhen(io.cmdOut.fire) {
    when(lastSubCo) {
      curSubCo := 0.U
      subCoAddrOffset := 0.U
      when(lastSubW) {
        curSubW := 0.U
        subWAddrOffset := 0.U
        when(lastCoTile) {
          curCoTile := 0.U
          coTileAddrOffset := 0.U
          when(lastWTile) {
            curWTile := 0.U
            wTileAddrOffset := 0.U
            when(lastCiTile) {
              curCiTile := 0.U
              when(lastH) {
                curH := 0.U
                hAddrOffset := 0.U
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
                hAddrOffset := hAddrOffset + cmd.hoStride
              }
            }.otherwise {
              curCiTile := curCiTile + ciTileStep
            }
          }.otherwise {
            curWTile := curWTile + wTileStep.U
            wTileAddrOffset := wTileAddrOffset + wTileAddrStep
          }
        }.otherwise {
          curCoTile := curCoTile + coTileStep.U
          coTileAddrOffset := coTileAddrOffset + coTileAddrStep
        }
      }.otherwise {
        curSubW := curSubW + subWStep.U
        subWAddrOffset := subWAddrOffset + subWAddrStep
      }
    }.otherwise {
      curSubCo := curSubCo + subCoStep.U
      subCoAddrOffset := subCoAddrOffset + subCoAddrStep
    }
  }

  io.cmdOut.valid := valid
  io.cmdOut.bits.addr := curAddr
  io.cmdOut.bits.stride := cmd.woStride
  io.cmdOut.bits.swizzle := cmd.swizzle
  io.cmdOut.bits.uramRange := cmd.uramRange
  io.cmdOut.bits.clear := !cmd.accumulate && firstReduction
  io.cmdOut.bits.last := lastCmd
  val subWIdx = curSubW / subWStep.U
  val subCoIdx = curSubCo / subCoStep.U
  io.cmdOut.bits.slotInCohort := (subWIdx << params.log2SN).asUInt | subCoIdx
  io.cmdOut.bits.cohortLast := lastSubW && lastSubCo
  io.cmdOut.bits.activeMask := VecInit.tabulate(params.countCTile) { slot =>
    val wSlot = slot / params.sN
    val coSlot = slot % params.sN
    (activeWBlock > (wSlot * params.cM).U) &&
      (activeCoBlock > (coSlot * params.cN).U)
  }.asUInt

}
