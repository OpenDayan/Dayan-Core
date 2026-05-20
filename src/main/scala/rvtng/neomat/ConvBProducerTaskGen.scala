package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

// B producer 循环:
// r -> s -> h -> ciTile -> wTile -> coTile -> subCi -> subCo
// 每个 leaf 产出一次 B load。
class ConvBProducerTaskGen(params: MatParams) extends Module {
  private val coTileStep = params.sN * params.cN
  private val ciTileStep = params.sK * params.cK
  private val wTileStep  = params.sM * params.cM
  private val subCoStep  = params.cN
  private val subCiStep  = params.cK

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
  val ciByteAddressed = cmd.bf16 || NeoMatDataType.isFP8(cmd.dataType) || NeoMatDataType.isMXFP8E4M3(cmd.dataType)
  val ciAddrStep = Mux(ciByteAddressed, 1.U, 4.U)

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
  val activeCiBlock = Mux(remainingCiTile > ciTileStep.U, ciTileStep.U, remainingCiTile)
  val activeWBlock = Mux(remainingWTile > wTileStep.U, wTileStep.U, remainingWTile)
  val activeCoBlock = Mux(remainingCoTile > coTileStep.U, coTileStep.U, remainingCoTile)
  val lastCiTile = curCiTile + ciTileStep.U >= cmd.taskCi
  val lastWTile = curWTile + wTileStep.U >= cmd.taskWo
  val lastCoTile = curCoTile + coTileStep.U >= cmd.taskCo
  val lastSubCi = curSubCi + subCiStep.U >= activeCiBlock
  val lastSubCo = curSubCo + subCoStep.U >= activeCoBlock

  val curCiIndex = curCiTile + curSubCi
  val curCoIndex = curCoTile + curSubCo
  val ciGroup = curCiIndex >> params.log2CK
  // B[coTile + subCo, r, s, ciTile + subCi]
  val loadAddr = cmd.addr +
    (curCoIndex * cmd.coStride) +
    (curR * cmd.hkStride) +
    (curS * cmd.wkStride) +
    (curCiIndex * ciAddrStep)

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
  }.elsewhen(finish) {
    valid := 0.B
  }.elsewhen(io.cmdOut.fire) {
    when(lastSubCo) {
      curSubCo := 0.U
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
              curCiTile := curCiTile + ciTileStep.U
            }
          }.otherwise {
            curWTile := curWTile + wTileStep.U
          }
        }.otherwise {
          curCoTile := curCoTile + coTileStep.U
        }
      }.otherwise {
        curSubCi := curSubCi + subCiStep.U
      }
    }.otherwise {
      curSubCo := curSubCo + subCoStep.U
    }
  }

  io.cmdOut.bits.addr := loadAddr
  io.cmdOut.bits.stride := cmd.coStride
  io.cmdOut.bits.swizzle := cmd.swizzle
  io.cmdOut.bits.zeroPad.hiValid := true.B
  io.cmdOut.bits.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))
  io.cmdOut.bits.scale.enable := cmd.scaleEnable
  io.cmdOut.bits.scale.addr := cmd.scaleBaseAddr +
    curCoIndex * cmd.scaleCoStride +
    curR * cmd.scaleHkStride +
    curS * cmd.scaleWkStride +
    ciGroup
  io.cmdOut.bits.scale.stride := cmd.scaleCoStride
  io.cmdOut.bits.scale.zeroPad.hiValid := true.B
  io.cmdOut.bits.scale.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))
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
