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
    val idle = Output(Bool())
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
  io.idle := !valid && trRdyCount === 0.U && trFreeCount === (1 << params.log2CountATile).U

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
  val baseWindowScaleCiGroup = curCiTile >> params.log2CK
  val fp4WindowScaleCiGroup = curCiTile >> (params.log2CK + 2)
  val windowScaleCiGroup = Mux(NeoMatDataType.isMXFP4(cmd.dataType),
    fp4WindowScaleCiGroup, baseWindowScaleCiGroup)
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
  val windowStart = curSubCiTile === 0.U && curSubWTile === 0.U
  val windowLast = lastSubCiTile && lastSubWTile

  val baseActiveKGroups = Mux(activeCiBlock === 0.U, 0.U,
    ((activeCiBlock - 1.U) >> params.log2CK) + 1.U)
  val fp4ActiveKGroups = Mux(activeCiBlock === 0.U, 0.U,
    ((activeCiBlock - 1.U) >> (params.log2CK + 2)) + 1.U)
  val activeKGroups = Mux(NeoMatDataType.isMXFP4(cmd.dataType), fp4ActiveKGroups, baseActiveKGroups)
  val activeRows = activeWBlock

  val windowWiBase = curWTile * cmd.strideW + curS * cmd.dilationW
  private val maxScaleRows = math.max(params.sM * params.cM, params.sN * params.cN)
  private val aScaleRows = params.sM * params.cM
  val rowBaseWidth = windowWiBase.getWidth
  val rowBaseScan = (0 until maxScaleRows).scanLeft(windowWiBase) { case (prev, _) =>
    (prev + cmd.strideW)(rowBaseWidth - 1, 0)
  }.take(maxScaleRows)
  val rowValidVec = Wire(Vec(maxScaleRows, Bool()))
  for (row <- 0 until maxScaleRows) {
    if (row < aScaleRows) {
      val rowBase = rowBaseScan(row)
      val rowGePad = rowBase >= cmd.padL
      val rowOffset = Mux(rowGePad, rowBase - cmd.padL, 0.U(params.MNKWidth.W))
      rowValidVec(row) := row.U < activeRows && addrInfo.hiValid && rowGePad && rowOffset < cmd.taskWi
    } else {
      rowValidVec(row) := false.B
    }
  }
  val rowValidMask = rowValidVec.asUInt
  val activeSubMVec = Wire(Vec(params.sM, Bool()))
  for (subM <- 0 until params.sM) {
    val lo = subM * params.cM
    val hi = lo + params.cM - 1
    activeSubMVec(subM) := rowValidMask(hi, lo).orR
  }
  val activeSubMCount = PopCount(activeSubMVec)
  val windowCmdCount = activeSubMCount * activeKGroups
  val scaleActiveKGroups = Mux(cmd.scaleEnable, activeKGroups, 0.U)
  val scaleRowValidMask = Mux(cmd.scaleEnable, rowValidMask, 0.U)
  val scaleWindowCmdCount = Mux(cmd.scaleEnable, windowCmdCount, 0.U)
  val scaleWindowHasData = scaleWindowCmdCount =/= 0.U

  val windowWiBeforePad = windowWiBase < cmd.padL
  val windowWiDelta = Mux(windowWiBeforePad, cmd.padL - windowWiBase, windowWiBase - cmd.padL)
  val windowBaseNoWi = cmd.scaleBaseAddr +
    addrInfo.hi * cmd.scaleHiStride +
    windowScaleCiGroup
  val windowWiOffset = windowWiDelta * cmd.scaleWiStride
  val windowBaseAddr = Mux(windowWiBeforePad,
    windowBaseNoWi - windowWiOffset,
    windowBaseNoWi + windowWiOffset)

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
  io.cmdOut.bits.scale.enable := scaleWindowHasData
  io.cmdOut.bits.scale.addr := cmd.scaleBaseAddr +
    addrInfo.hi * cmd.scaleHiStride +
    addrInfo.wi * cmd.scaleWiStride +
    scaleCiGroup
  io.cmdOut.bits.scale.stride := cmd.scaleWiStride
  io.cmdOut.bits.scale.zeroPad.hiValid := addrInfo.hiValid
  io.cmdOut.bits.scale.zeroPad.wiValidMask := addrInfo.wiValidMask
  io.cmdOut.bits.scale.windowStart := windowStart
  io.cmdOut.bits.scale.windowLast := windowLast
  io.cmdOut.bits.scale.windowBaseAddr := windowBaseAddr
  io.cmdOut.bits.scale.rowStride := cmd.scaleWiStride
  io.cmdOut.bits.scale.activeRows := activeRows
  io.cmdOut.bits.scale.activeKGroups := scaleActiveKGroups
  io.cmdOut.bits.scale.windowCmdCount := scaleWindowCmdCount
  io.cmdOut.bits.scale.rowValidMask := scaleRowValidMask
}
