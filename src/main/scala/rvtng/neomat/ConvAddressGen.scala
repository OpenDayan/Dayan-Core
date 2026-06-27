package rvtng.neomat

import chisel3._
import chisel3.util._

// A producer 循环中的 7 个循环变量:
// r -> s -> h -> ciTile -> wTile -> subCiTile -> subWTile
class ConvAProducerLoopState(params: MatParams) extends Bundle {
  val r = UInt(params.MNKWidth.W)
  val s = UInt(params.MNKWidth.W)
  val h = UInt(params.MNKWidth.W)
  val ciTile = UInt(params.MNKWidth.W)
  val wTile = UInt(params.MNKWidth.W)
  val subCiTile = UInt(params.MNKWidth.W)
  val subWTile = UInt(params.MNKWidth.W)
}

// A producer 每次 leaf 产出的地址/有效性结果。
class ConvAAddressInfo(params: MatParams) extends Bundle {
  val hiBase = UInt(params.MNKWidth.W)
  val wiBase = UInt(params.MNKWidth.W)
  val hi = UInt(params.MNKWidth.W)
  val wi = UInt(params.MNKWidth.W)
  val hiValid = Bool()
  val wiValidMask = UInt(params.cM.W)
  val laneAddr = Vec(params.cM, UInt(params.addrWidth.W))
  val addr = UInt(params.addrWidth.W)
  val stride = UInt(params.addrWidth.W)
  val tileValid = Bool()
}

object ConvAddressGen {
  // hi = h * strideH - padU + r * dilationH
  // wi = w * strideW - padL + s * dilationW
  // 这里把 wTile + subWTile 展开到每个 lane，生成 wiValidMask。
  def aLoad(params: MatParams, cmd: ConvAProducerTaskGenCmd, state: ConvAProducerLoopState): ConvAAddressInfo = {
    val out = Wire(new ConvAAddressInfo(params))

    val hiBase = state.h * cmd.strideH + state.r * cmd.dilationH
    val wiBase = (state.wTile + state.subWTile) * cmd.strideW + state.s * cmd.dilationW
    val ciOffset = state.ciTile + state.subCiTile
    val ciByteOffset = Mux(NeoMatDataType.is4BitK(cmd.dataType), ciOffset >> 1, ciOffset)

    val hiGePad = hiBase >= cmd.padU
    val hiOffset = Mux(hiGePad, hiBase - cmd.padU, 0.U(params.MNKWidth.W))
    val hiValid = hiGePad && (hiOffset < cmd.taskHi)

    val laneAddr = VecInit.tabulate(params.cM) { lane =>
      val laneWiBase = (state.wTile + state.subWTile + lane.U) * cmd.strideW + state.s * cmd.dilationW
      val laneGePad = laneWiBase >= cmd.padL
      val laneOffset = Mux(laneGePad, laneWiBase - cmd.padL, 0.U(params.MNKWidth.W))
      cmd.addr + hiOffset * cmd.hiStride + laneOffset * cmd.wiStride + ciByteOffset
    }

    val wiValidMask = VecInit.tabulate(params.cM) { lane =>
      val laneWiBase = (state.wTile + state.subWTile + lane.U) * cmd.strideW + state.s * cmd.dilationW
      val laneGePad = laneWiBase >= cmd.padL
      val laneOffset = Mux(laneGePad, laneWiBase - cmd.padL, 0.U(params.MNKWidth.W))
      hiValid && laneGePad && (laneOffset < cmd.taskWi)
    }.asUInt

    out.hiBase := hiBase
    out.wiBase := wiBase
    out.hi := hiOffset
    out.wi := Mux(wiBase >= cmd.padL, wiBase - cmd.padL, 0.U(params.MNKWidth.W))
    out.hiValid := hiValid
    out.wiValidMask := Mux(hiValid, wiValidMask, 0.U(params.cM.W))
    out.laneAddr := laneAddr
    out.addr := laneAddr.head
    out.stride := cmd.wiStride
    out.tileValid := hiValid && out.wiValidMask.orR

    out
  }
}
