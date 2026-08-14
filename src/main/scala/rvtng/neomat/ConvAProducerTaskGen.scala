package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

// A producer loop order:
// r -> s -> h -> ciTile -> wTile -> subCiTile -> subWTile
//
// The loop counters remain the canonical iteration state.  Spatial coordinates
// and payload/scale byte offsets are affine shadow state advanced only when a
// command fires.  Task-static products are hoisted to the task admission
// boundary, keeping runtime index-by-stride multipliers out of the leaf path.
class ConvAProducerTaskGen(params: MatParams) extends Module {
  private val cW = params.cM
  private val wBlock = params.sM * cW
  private val baseCiStep = params.cK
  private val baseCiBlock = params.sK * baseCiStep
  private val fp4CiStep = baseCiStep * 4
  private val fp4CiBlock = baseCiBlock * 4
  private val coordWidth = params.MNKWidth * 2

  private def lowAddr(value: UInt): UInt =
    value.pad(params.addrWidth)(params.addrWidth - 1, 0)

  private def addrProduct(lhs: UInt, rhs: UInt): UInt =
    lowAddr(lhs * rhs)

  private def balancedAddrSum(terms: Seq[UInt]): UInt = {
    require(terms.nonEmpty)
    if (terms.length == 1) lowAddr(terms.head)
    else {
      val (left, right) = terms.splitAt(terms.length / 2)
      lowAddr(balancedAddrSum(left) +& balancedAddrSum(right))
    }
  }

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new ConvAProducerTaskGenCmd(params)))
    val cmdOut = Decoupled(new DPALoadCmd(params, params.log2CountATile))
    val ackIn = Input(Bool())
    val ackOut = Decoupled(new MatProducerAck(params, params.log2CountATile))
    val releaseIn = Input(Bool())
  })

  val valid = RegInit(false.B)
  // One normalization cycle registers affine origins after the parallel
  // task-static products captured with cmdIn.fire.
  val setupPending = RegInit(false.B)
  val finish = Wire(Bool())
  io.cmdIn.ready := (!valid && !setupPending) || finish
  val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)
  val wideK = NeoMatDataType.is4BitK(cmd.dataType)
  val ciStep = Mux(wideK, fp4CiStep.U(params.MNKWidth.W), baseCiStep.U(params.MNKWidth.W))
  val ciBlock = Mux(wideK, fp4CiBlock.U(params.MNKWidth.W), baseCiBlock.U(params.MNKWidth.W))

  // Task-static affine products.  Every path from cmdIn to one of these
  // registers contains one multiplier, never the old multiply/scan/multiply
  // chain.  Their common products are reused for every leaf in the task.
  val payloadHStep = Reg(UInt(params.addrWidth.W))
  val payloadRStep = Reg(UInt(params.addrWidth.W))
  val payloadLaneStep = Reg(UInt(params.addrWidth.W))
  val payloadSStep = Reg(UInt(params.addrWidth.W))
  val payloadPadHBytes = Reg(UInt(params.addrWidth.W))
  val payloadPadWBytes = Reg(UInt(params.addrWidth.W))
  val scaleHStep = Reg(UInt(params.addrWidth.W))
  val scaleRStep = Reg(UInt(params.addrWidth.W))
  val scaleLaneStep = Reg(UInt(params.addrWidth.W))
  val scaleSStep = Reg(UInt(params.addrWidth.W))
  val scalePadHBytes = Reg(UInt(params.addrWidth.W))
  val scalePadWBytes = Reg(UInt(params.addrWidth.W))

  val payloadSubWStep = Reg(UInt(params.addrWidth.W))
  val payloadWTileStep = Reg(UInt(params.addrWidth.W))
  val scaleSubWStep = Reg(UInt(params.addrWidth.W))
  val scaleWTileStep = Reg(UInt(params.addrWidth.W))
  val subWCoordStep = Reg(UInt(coordWidth.W))
  val wTileCoordStep = Reg(UInt(coordWidth.W))
  val laneCoordOffsets = Reg(Vec(cW, UInt(coordWidth.W)))

  val payloadOrigin = Reg(UInt(params.addrWidth.W))
  val scaleOrigin = Reg(UInt(params.addrWidth.W))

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

  io.cmdOut.valid := valid && (trFreeCount =/= 0.U)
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

  // Coordinate shadows are deliberately wider than the architectural loop
  // counters, matching the old 16x16 product semantics before padding tests.
  val hiHCoordOffset = Reg(UInt(coordWidth.W))
  val hiRCoordOffset = Reg(UInt(coordWidth.W))
  val wiSCoordOffset = Reg(UInt(coordWidth.W))
  val wiWTileCoordOffset = Reg(UInt(coordWidth.W))
  val wiSubWCoordOffset = Reg(UInt(coordWidth.W))

  val payloadHOffset = Reg(UInt(params.addrWidth.W))
  val payloadROffset = Reg(UInt(params.addrWidth.W))
  val payloadSOffset = Reg(UInt(params.addrWidth.W))
  val payloadWTileOffset = Reg(UInt(params.addrWidth.W))
  val payloadSubWOffset = Reg(UInt(params.addrWidth.W))
  val scaleHOffset = Reg(UInt(params.addrWidth.W))
  val scaleROffset = Reg(UInt(params.addrWidth.W))
  val scaleSOffset = Reg(UInt(params.addrWidth.W))
  val scaleWTileOffset = Reg(UInt(params.addrWidth.W))
  val scaleSubWOffset = Reg(UInt(params.addrWidth.W))

  val hiBase = Wire(UInt(coordWidth.W))
  hiBase := hiHCoordOffset + hiRCoordOffset
  val wiBase = Wire(UInt(coordWidth.W))
  wiBase := wiWTileCoordOffset + wiSubWCoordOffset + wiSCoordOffset
  val padUWide = cmd.padU.pad(coordWidth)
  val padLWide = cmd.padL.pad(coordWidth)
  val taskHiWide = cmd.taskHi.pad(coordWidth)
  val taskWiWide = cmd.taskWi.pad(coordWidth)
  val hiGePad = hiBase >= padUWide
  val hiOffset = Mux(hiGePad, hiBase - padUWide, 0.U(coordWidth.W))
  val hiValid = hiGePad && (hiOffset < taskHiWide)

  val laneWiBase = Wire(Vec(cW, UInt(coordWidth.W)))
  val wiValidVec = Wire(Vec(cW, Bool()))
  for (lane <- 0 until cW) {
    laneWiBase(lane) := wiBase + laneCoordOffsets(lane)
    val laneGePad = laneWiBase(lane) >= padLWide
    val laneWi = Mux(laneGePad, laneWiBase(lane) - padLWide, 0.U(coordWidth.W))
    wiValidVec(lane) := hiValid && laneGePad && (laneWi < taskWiWide)
  }
  val wiValidMask = wiValidVec.asUInt

  val ciIndex = curCiTile + curSubCiTile
  val payloadCiByteOffset = Mux(wideK, ciIndex >> 1, ciIndex)
  // Every scale command names the first K32 group consumed by this payload.
  // MXFP4 gathers the following three groups from this base.
  val scaleCiGroup = ciIndex >> params.log2CK

  val payloadAffineAddr = balancedAddrSum(Seq(
    payloadOrigin,
    payloadROffset,
    payloadSOffset,
    payloadHOffset,
    payloadWTileOffset,
    payloadSubWOffset,
    payloadCiByteOffset
  ))
  val scaleAffineAddr = balancedAddrSum(Seq(
    scaleOrigin,
    scaleROffset,
    scaleSOffset,
    scaleHOffset,
    scaleWTileOffset,
    scaleSubWOffset,
    scaleCiGroup
  ))
  // An all-padding tile still carries an in-footprint dummy payload address.
  // Its mask prevents the returned bytes from becoming architecturally visible.
  val safePayloadAddr = lowAddr(cmd.addr +& payloadCiByteOffset)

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

  finish := valid && io.cmdOut.fire &&
    lastR && lastS && lastH &&
    lastCiTile && lastWTile &&
    lastSubCiTile && lastSubWTile

  when(io.cmdIn.fire) {
    valid := false.B
    setupPending := true.B

    payloadHStep := addrProduct(io.cmdIn.bits.strideH, io.cmdIn.bits.hiStride)
    payloadRStep := addrProduct(io.cmdIn.bits.dilationH, io.cmdIn.bits.hiStride)
    payloadLaneStep := addrProduct(io.cmdIn.bits.strideW, io.cmdIn.bits.wiStride)
    payloadSStep := addrProduct(io.cmdIn.bits.dilationW, io.cmdIn.bits.wiStride)
    payloadPadHBytes := addrProduct(io.cmdIn.bits.padU, io.cmdIn.bits.hiStride)
    payloadPadWBytes := addrProduct(io.cmdIn.bits.padL, io.cmdIn.bits.wiStride)
    scaleHStep := addrProduct(io.cmdIn.bits.strideH, io.cmdIn.bits.scaleHiStride)
    scaleRStep := addrProduct(io.cmdIn.bits.dilationH, io.cmdIn.bits.scaleHiStride)
    scaleLaneStep := addrProduct(io.cmdIn.bits.strideW, io.cmdIn.bits.scaleWiStride)
    scaleSStep := addrProduct(io.cmdIn.bits.dilationW, io.cmdIn.bits.scaleWiStride)
    scalePadHBytes := addrProduct(io.cmdIn.bits.padU, io.cmdIn.bits.scaleHiStride)
    scalePadWBytes := addrProduct(io.cmdIn.bits.padL, io.cmdIn.bits.scaleWiStride)
    subWCoordStep := io.cmdIn.bits.strideW * cW.U
    wTileCoordStep := io.cmdIn.bits.strideW * wBlock.U
    for (lane <- 0 until cW) {
      laneCoordOffsets(lane) := io.cmdIn.bits.strideW * lane.U
    }

    curR := 0.U
    curS := 0.U
    curH := 0.U
    curCiTile := 0.U
    curWTile := 0.U
    curSubCiTile := 0.U
    curSubWTile := 0.U
    hiHCoordOffset := 0.U
    hiRCoordOffset := 0.U
    wiSCoordOffset := 0.U
    wiWTileCoordOffset := 0.U
    wiSubWCoordOffset := 0.U
    payloadHOffset := 0.U
    payloadROffset := 0.U
    payloadSOffset := 0.U
    payloadWTileOffset := 0.U
    payloadSubWOffset := 0.U
    scaleHOffset := 0.U
    scaleROffset := 0.U
    scaleSOffset := 0.U
    scaleWTileOffset := 0.U
    scaleSubWOffset := 0.U
  }.elsewhen(setupPending) {
    setupPending := false.B
    valid := true.B
    payloadOrigin := lowAddr(cmd.addr - payloadPadHBytes - payloadPadWBytes)
    scaleOrigin := lowAddr(cmd.scaleBaseAddr - scalePadHBytes - scalePadWBytes)
    payloadSubWStep := lowAddr(payloadLaneStep * cW.U)
    payloadWTileStep := lowAddr(payloadLaneStep * wBlock.U)
    scaleSubWStep := lowAddr(scaleLaneStep * cW.U)
    scaleWTileStep := lowAddr(scaleLaneStep * wBlock.U)
  }.elsewhen(finish) {
    valid := false.B
  }

  when(!io.cmdIn.fire && !setupPending && io.cmdOut.fire) {
    when(lastSubWTile) {
      curSubWTile := 0.U
      wiSubWCoordOffset := 0.U
      payloadSubWOffset := 0.U
      scaleSubWOffset := 0.U
      when(lastSubCiTile) {
        curSubCiTile := 0.U
        when(lastWTile) {
          curWTile := 0.U
          wiWTileCoordOffset := 0.U
          payloadWTileOffset := 0.U
          scaleWTileOffset := 0.U
          when(lastCiTile) {
            curCiTile := 0.U
            when(lastH) {
              curH := 0.U
              hiHCoordOffset := 0.U
              payloadHOffset := 0.U
              scaleHOffset := 0.U
              when(lastS) {
                curS := 0.U
                wiSCoordOffset := 0.U
                payloadSOffset := 0.U
                scaleSOffset := 0.U
                when(lastR) {
                  curR := 0.U
                  hiRCoordOffset := 0.U
                  payloadROffset := 0.U
                  scaleROffset := 0.U
                }.otherwise {
                  curR := curR + 1.U
                  hiRCoordOffset := hiRCoordOffset + cmd.dilationH
                  payloadROffset := payloadROffset + payloadRStep
                  scaleROffset := scaleROffset + scaleRStep
                }
              }.otherwise {
                curS := curS + 1.U
                wiSCoordOffset := wiSCoordOffset + cmd.dilationW
                payloadSOffset := payloadSOffset + payloadSStep
                scaleSOffset := scaleSOffset + scaleSStep
              }
            }.otherwise {
              curH := curH + 1.U
              hiHCoordOffset := hiHCoordOffset + cmd.strideH
              payloadHOffset := payloadHOffset + payloadHStep
              scaleHOffset := scaleHOffset + scaleHStep
            }
          }.otherwise {
            curCiTile := nextCiTile
          }
        }.otherwise {
          curWTile := nextWTile
          wiWTileCoordOffset := wiWTileCoordOffset + wTileCoordStep
          payloadWTileOffset := payloadWTileOffset + payloadWTileStep
          scaleWTileOffset := scaleWTileOffset + scaleWTileStep
        }
      }.otherwise {
        curSubCiTile := curSubCiTile + ciStep
      }
    }.otherwise {
      curSubWTile := curSubWTile + cW.U
      wiSubWCoordOffset := wiSubWCoordOffset + subWCoordStep
      payloadSubWOffset := payloadSubWOffset + payloadSubWStep
      scaleSubWOffset := scaleSubWOffset + scaleSubWStep
    }
  }

  // A producer uses the same dynamic regId ownership protocol as B/GEMM.
  io.cmdOut.bits.dataType := cmd.dataType
  io.cmdOut.bits.wideK := wideK
  io.cmdOut.bits.addr := Mux(wiValidMask.orR, payloadAffineAddr, safePayloadAddr)
  io.cmdOut.bits.stride := payloadLaneStep
  io.cmdOut.bits.swizzle := cmd.swizzle
  io.cmdOut.bits.uramRange := cmd.uramRange
  io.cmdOut.bits.zeroPad.hiValid := hiValid
  io.cmdOut.bits.zeroPad.wiValidMask := wiValidMask
  io.cmdOut.bits.scale.enable := cmd.scaleEnable
  // Scale and payload commands now share one affine convention: addr names
  // physical lane zero and the mask identifies lanes which may issue.  The
  // ScaleRegister performs compact-port addressing from that common origin.
  io.cmdOut.bits.scale.addr := scaleAffineAddr
  io.cmdOut.bits.scale.stride := scaleLaneStep
  io.cmdOut.bits.scale.zeroPad.hiValid := hiValid
  io.cmdOut.bits.scale.zeroPad.wiValidMask := wiValidMask
}

object ConvAProducerTaskGen extends App {
  ChiselStage.emitSystemVerilog(
    new ConvAProducerTaskGen(MatParams(
      sM = 2, sN = 2, sK = 16
    )),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/ConvAProducerTaskGen"
    )
  )
}
