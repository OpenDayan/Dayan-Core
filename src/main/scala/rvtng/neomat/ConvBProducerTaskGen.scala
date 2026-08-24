package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

// B producer 循环:
// r -> s -> h -> ciTile -> wTile -> coTile -> subCi -> subCo
// 每个 leaf 产出一次 B load。
class ConvBProducerTaskGen(params: MatParams) extends Module {
  private val coTileStep = params.sN * params.cN
  private val baseCiTileStep = params.sK * params.cK
  private val wTileStep  = params.sM * params.cM
  private val subCoStep  = params.cN
  private val baseSubCiStep  = params.cK
  private val fp4CiTileStep = baseCiTileStep * 4
  private val fp4SubCiStep = baseSubCiStep * 4

  private def lowAddr(value: UInt): UInt =
    value.pad(params.addrWidth)(params.addrWidth - 1, 0)

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvBProducerTaskGenCmd(params)))
    val cmdOut = Decoupled(new DPALoadCmd(params, params.log2CountBTile))
    val ackIn = Input(Bool())
    val ackOut = Decoupled(new MatProducerAck(params, params.log2CountBTile))
    val releaseIn = Input(Bool())
  })

  val valid = RegInit(0.B)
  val finish = Wire(Bool())
  io.cmdIn.ready := finish | !valid
  val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)
  val wideK = NeoMatDataType.is4BitK(cmd.dataType)
  val usesScale = NeoMatDataType.isMXFP8E4M3(cmd.dataType) ||
    NeoMatDataType.isMXFP4(cmd.dataType)
  val ciByteAddressed = cmd.bf16 || NeoMatDataType.isFP8(cmd.dataType) ||
    NeoMatDataType.isMXFP8E4M3(cmd.dataType) || wideK
  val ciTileStep = Mux(wideK, fp4CiTileStep.U(params.MNKWidth.W), baseCiTileStep.U(params.MNKWidth.W))
  val subCiStep = Mux(wideK, fp4SubCiStep.U(params.MNKWidth.W), baseSubCiStep.U(params.MNKWidth.W))

  val trFreeCount = RegInit((1 << params.log2CountBTile).U)
  val trRdyCount = RegInit(0.U((params.log2CountBTile + 1).W))
  val trAllocHead = RegInit(0.U(params.log2CountBTile.W))
  val trAckHead = RegInit(0.U(params.log2CountBTile.W))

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
  val curCoTile = Reg(UInt(params.MNKWidth.W))
  val curSubCi = Reg(UInt(params.MNKWidth.W))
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
  val lastSubCo = curSubCo + subCoStep.U >= activeCoBlock

  val curCiIndex = curCiTile + curSubCi
  val curCoIndex = curCoTile + curSubCo
  val scaleCiGroup = curCiIndex >> params.log2CK
  val scaleGroup = scaleCiGroup(1, 0)
  val scaleStream = curSubCo >> params.log2CN
  val scaleBlockInWindow = curSubCi >> (params.log2CK + 2)
  val scaleOwner = (scaleStream << params.log2SK) + scaleBlockInWindow
  val mxfp8CiTileBlockAdvanceBytes = if (params.sK >= 4)
    lowAddr(cmd.scaleBlockStride << log2Ceil(params.sK / 4))
  else lowAddr(cmd.scaleBlockStride)
  val ciTileBlockAdvanceBytes = Mux(wideK,
    lowAddr(cmd.scaleBlockStride << params.log2SK),
    mxfp8CiTileBlockAdvanceBytes)
  val ciTileAddrStep = Mux(wideK, (baseCiTileStep * 2).U(params.addrWidth.W),
    Mux(ciByteAddressed, baseCiTileStep.U(params.addrWidth.W), (baseCiTileStep * 4).U(params.addrWidth.W)))
  val subCiAddrStep = Mux(wideK, (baseSubCiStep * 2).U(params.addrWidth.W),
    Mux(ciByteAddressed, baseSubCiStep.U(params.addrWidth.W), (baseSubCiStep * 4).U(params.addrWidth.W)))
  val coTileAddrStep = cmd.coStride * coTileStep.U
  val subCoAddrStep = cmd.coStride * subCoStep.U
  val rAddrOffset = Reg(UInt(params.addrWidth.W))
  val sAddrOffset = Reg(UInt(params.addrWidth.W))
  val ciTileAddrOffset = Reg(UInt(params.addrWidth.W))
  val subCiAddrOffset = Reg(UInt(params.addrWidth.W))
  val coTileAddrOffset = Reg(UInt(params.addrWidth.W))
  val subCoAddrOffset = Reg(UInt(params.addrWidth.W))
  val packedScaleCoTileOffset = Reg(UInt(params.addrWidth.W))
  val packedScaleSubCoOffset = Reg(UInt(params.addrWidth.W))
  val packedScaleCiTileOffset = Reg(UInt(params.addrWidth.W))
  val packedScaleSubCiOffset = Reg(UInt(params.addrWidth.W))

  // B[coTile + subCo, r, s, ciTile + subCi]
  val loadAddr = cmd.addr + coTileAddrOffset + subCoAddrOffset +
    rAddrOffset + sAddrOffset + ciTileAddrOffset + subCiAddrOffset
  val packedScaleAddr = lowAddr(cmd.scaleBaseAddr +
    packedScaleCiTileOffset + packedScaleSubCiOffset +
    packedScaleCoTileOffset + packedScaleSubCoOffset)

  dontTouch(curR)
  dontTouch(curS)
  dontTouch(curH)
  dontTouch(curCiTile)
  dontTouch(curWTile)
  dontTouch(curCoTile)
  dontTouch(curSubCi)
  dontTouch(curSubCo)
  dontTouch(curCiIndex)
  dontTouch(curCoIndex)
  dontTouch(loadAddr)

  finish := lastR & lastS & lastH & lastCiTile & lastWTile & lastCoTile & lastSubCi & lastSubCo & io.cmdOut.fire

  when(io.cmdIn.fire) {
    valid := 1.B
    curR := 0.U
    curS := 0.U
    curH := 0.U
    curCiTile := 0.U
    curWTile := 0.U
    curCoTile := 0.U
    curSubCi := 0.U
    curSubCo := 0.U
    rAddrOffset := 0.U
    sAddrOffset := 0.U
    ciTileAddrOffset := 0.U
    subCiAddrOffset := 0.U
    coTileAddrOffset := 0.U
    subCoAddrOffset := 0.U
    packedScaleCoTileOffset := 0.U
    packedScaleSubCoOffset := 0.U
    packedScaleCiTileOffset := 0.U
    packedScaleSubCiOffset := 0.U
  }.elsewhen(finish) {
    valid := 0.B
  }.elsewhen(io.cmdOut.fire) {
    when(lastSubCo) {
      curSubCo := 0.U
      subCoAddrOffset := 0.U
      packedScaleSubCoOffset := 0.U
      when(lastSubCi) {
        curSubCi := 0.U
        subCiAddrOffset := 0.U
        packedScaleSubCiOffset := 0.U
        when(lastCoTile) {
          curCoTile := 0.U
          coTileAddrOffset := 0.U
          packedScaleCoTileOffset := 0.U
          when(lastWTile) {
            curWTile := 0.U
            when(lastCiTile) {
              curCiTile := 0.U
              ciTileAddrOffset := 0.U
              packedScaleCiTileOffset := 0.U
              when(lastH) {
                curH := 0.U
                when(lastS) {
                  curS := 0.U
                  sAddrOffset := 0.U
                  when(lastR) {
                    curR := 0.U
                    rAddrOffset := 0.U
                  }.otherwise {
                    curR := curR + 1.U
                    rAddrOffset := rAddrOffset + cmd.hkStride
                  }
                }.otherwise {
                  curS := curS + 1.U
                  sAddrOffset := sAddrOffset + cmd.wkStride
                }
              }.otherwise {
                curH := curH + 1.U
              }
            }.otherwise {
              curCiTile := curCiTile + ciTileStep
              ciTileAddrOffset := ciTileAddrOffset + ciTileAddrStep
              packedScaleCiTileOffset := packedScaleCiTileOffset +
                ciTileBlockAdvanceBytes
            }
          }.otherwise {
            curWTile := curWTile + wTileStep.U
          }
        }.otherwise {
          curCoTile := curCoTile + coTileStep.U
          coTileAddrOffset := coTileAddrOffset + coTileAddrStep
          packedScaleCoTileOffset := packedScaleCoTileOffset +
            (params.sN * MatScaleRegisters.WordBytes).U
        }
      }.otherwise {
        curSubCi := curSubCi + subCiStep
        subCiAddrOffset := subCiAddrOffset + subCiAddrStep
        when(wideK || scaleGroup === 3.U) {
          packedScaleSubCiOffset := packedScaleSubCiOffset + cmd.scaleBlockStride
        }
      }
    }.otherwise {
      curSubCo := curSubCo + subCoStep.U
      subCoAddrOffset := subCoAddrOffset + subCoAddrStep
      packedScaleSubCoOffset := packedScaleSubCoOffset + MatScaleRegisters.WordBytes.U
    }
  }

  io.cmdOut.bits.dataType := cmd.dataType
  io.cmdOut.bits.wideK := wideK
  io.cmdOut.bits.addr := loadAddr
  io.cmdOut.bits.stride := cmd.coStride
  io.cmdOut.bits.swizzle := cmd.swizzle
  io.cmdOut.bits.uramRange := cmd.uramRange
  io.cmdOut.bits.zeroPad.hiValid := true.B
  io.cmdOut.bits.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))
  io.cmdOut.bits.scale.ownerAddr := Mux(usesScale, packedScaleAddr, 0.U)
  io.cmdOut.bits.scale.ownerId := Mux(usesScale, scaleOwner, 0.U)
  io.cmdOut.bits.scale.groupSel := Mux(usesScale && !wideK, scaleGroup, 0.U)
  io.cmdOut.bits.scale.ownerLast := usesScale &&
    (wideK || scaleGroup === 3.U || (lastCiTile && lastSubCi))
}

object ConvBProducerTaskGen extends App {
  ChiselStage.emitSystemVerilog(
    new ConvBProducerTaskGen(MatParams(
      sM = 2, sN = 2, sK = 16
    )),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/ConvBProducerTaskGen"
    )
  )
}
