/*
 * NeoMat Chisel test metadata
 * Tier: Support harness
 * Covers: scripted MatExec BF16 one-hot stimulus used by targeted execution specs.
 * Notes: This file should not contain assertions; keep the public probe surface small.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import rvtng.fpmath.signedFP.FNFromSignedFP

class MatExecBF16OneHotProbe(params: MatParams) extends Module {
  private val aRespT = new MatInnerTileChannelReadResp(params, params.log2CountATile, 1)
  private val bRespT = new MatInnerTileChannelReadResp(params, params.log2CountBTile, 1)

  val io = IO(new Bundle {
    val start = Input(Bool())
    val regC = Input(UInt(params.log2CountCTile.W))
    val aValue = Input(UInt(16.W))
    val bValue = Input(UInt(16.W))
    val done = Output(Bool())
    val out = Output(Vec(params.cM, Vec(params.cN, UInt(32.W))))
    val targetExp = Output(SInt(params.wE.W))
    val targetFrac = Output(SInt(params.wF.W))
  })

  val exe = Module(new MatExec(params))

  val sIdle :: sLoadA :: sLoadB :: sCalc :: sWait :: sDone :: Nil = Enum(6)
  val state = RegInit(sIdle)

  val holdAResp = RegInit(false.B)
  val holdBResp = RegInit(false.B)
  val resultReg = RegInit(VecInit(Seq.fill(params.cM)(VecInit(Seq.fill(params.cN)(0.U(32.W))))))
  val targetExpReg = RegInit(0.S(params.wE.W))
  val targetFracReg = RegInit(0.S(params.wF.W))

  private def disableScale(scale: DPAScaleLoadInfo): Unit = {
    scale.enable := false.B
    scale.addr := 0.U
    scale.stride := 0.U
    scale.zeroPad.hiValid := true.B
    scale.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))
    scale.windowStart := false.B
    scale.windowLast := false.B
    scale.windowBaseAddr := 0.U
    scale.rowStride := 0.U
    scale.activeRows := 0.U
    scale.activeKGroups := 0.U
    scale.windowCmdCount := 0.U
    scale.rowValidMask := 0.U
  }

  exe.io.ldA.valid := state === sLoadA
  exe.io.ldA.bits.regId := 0.U
  exe.io.ldA.bits.dataType := NeoMatDataType.bf16
  exe.io.ldA.bits.wideK := false.B
  exe.io.ldA.bits.addr := 0.U
  exe.io.ldA.bits.stride := 32.U
  exe.io.ldA.bits.swizzle := 0.U
  exe.io.ldA.bits.zeroPad.hiValid := true.B
  exe.io.ldA.bits.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))
  disableScale(exe.io.ldA.bits.scale)

  exe.io.ldB.valid := state === sLoadB
  exe.io.ldB.bits.regId := 0.U
  exe.io.ldB.bits.dataType := NeoMatDataType.bf16
  exe.io.ldB.bits.wideK := false.B
  exe.io.ldB.bits.addr := "h1000".U
  exe.io.ldB.bits.stride := 64.U
  exe.io.ldB.bits.swizzle := 0.U
  exe.io.ldB.bits.zeroPad.hiValid := true.B
  exe.io.ldB.bits.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))
  disableScale(exe.io.ldB.bits.scale)

  exe.io.calc.valid := state === sCalc
  exe.io.calc.bits.regA := 0.U
  exe.io.calc.bits.regB := 0.U
  exe.io.calc.bits.regC := io.regC
  exe.io.calc.bits.scaleASlot := 0.U
  exe.io.calc.bits.scaleBSlot := 0.U
  exe.io.calc.bits.releaseA := false.B
  exe.io.calc.bits.releaseB := false.B
  exe.io.calc.bits.dataType := NeoMatDataType.bf16
  exe.io.calc.bits.bf16 := true.B
  exe.io.calc.bits.clear := true.B
  exe.io.calc.bits.writeback := true.B

  exe.io.result.ready := true.B
  exe.io.busAReq.ready := true.B
  exe.io.busBReq.ready := true.B
  exe.io.busAScaleReq.ready := true.B
  exe.io.busBScaleReq.ready := true.B
  exe.io.busAAck := false.B
  exe.io.busBAck := false.B
  exe.io.busAScaleAck := false.B
  exe.io.busBScaleAck := false.B
  exe.io.flushScale := false.B

  val zeroAResp = 0.U.asTypeOf(Vec(params.busChannel, aRespT))
  val zeroBResp = 0.U.asTypeOf(Vec(params.busChannel, bRespT))
  exe.io.busAResp := zeroAResp
  exe.io.busBResp := zeroBResp
  exe.io.busAScaleResp := 0.U.asTypeOf(exe.io.busAScaleResp)
  exe.io.busBScaleResp := 0.U.asTypeOf(exe.io.busBScaleResp)

  private def driveBf16PayloadMeta(resp: MatInnerTileChannelReadResp): Unit = {
    resp.dataType := NeoMatDataType.bf16
    resp.wideK := false.B
    resp.zeroPad.hiValid := true.B
    resp.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))
    resp.last := true.B
  }

  when(state === sLoadA && exe.io.busAReq.fire) {
    holdAResp := true.B
  }
  when(state === sLoadB && exe.io.busBReq.fire) {
    holdBResp := true.B
  }

  when(holdAResp) {
    for (c <- 0 until params.busChannel) {
      exe.io.busAResp(c).valid := true.B
      exe.io.busAResp(c).regId := 0.U
      exe.io.busAResp(c).position := 0.U
      driveBf16PayloadMeta(exe.io.busAResp(c))
      exe.io.busAResp(c).data := VecInit.tabulate(params.channelWidth) { idx =>
        if (c == 3 && idx == 10) io.aValue(7, 0)
        else if (c == 3 && idx == 11) io.aValue(15, 8)
        else 0.U(8.W)
      }
    }
  }

  when(holdBResp) {
    for (c <- 0 until params.busChannel) {
      exe.io.busBResp(c).valid := true.B
      exe.io.busBResp(c).regId := 0.U
      exe.io.busBResp(c).position := 0.U
      driveBf16PayloadMeta(exe.io.busBResp(c))
      exe.io.busBResp(c).data := VecInit.tabulate(params.channelWidth) { idx =>
        if (c == 7 && idx == 10) io.bValue(7, 0)
        else if (c == 7 && idx == 11) io.bValue(15, 8)
        else 0.U(8.W)
      }
    }
  }

  when(exe.io.result.fire) {
    resultReg := VecInit(
      exe.io.result.bits
        .asTypeOf(Vec(params.cM, Vec(params.cN, MatInnerSingedFP(params))))
        .map(row => VecInit(row.map(FNFromSignedFP(_))))
    )
    targetExpReg := exe.io.result.bits(3 * params.cN + 7).exp
    targetFracReg := exe.io.result.bits(3 * params.cN + 7).frac
  }

  switch(state) {
    is(sIdle) {
      when(io.start) { state := sLoadA }
    }
    is(sLoadA) {
      when(holdAResp) {
        holdAResp := false.B
        state := sLoadB
      }
    }
    is(sLoadB) {
      when(holdBResp) {
        holdBResp := false.B
        state := sCalc
      }
    }
    is(sCalc) {
      when(exe.io.calc.fire) { state := sWait }
    }
    is(sWait) {
      when(exe.io.result.fire) { state := sDone }
    }
    is(sDone) {
      when(!io.start) { state := sIdle }
    }
  }

  io.done := state === sDone
  io.out := resultReg
  io.targetExp := targetExpReg
  io.targetFrac := targetFracReg
}

object MatExecBF16OneHotProbeEmit extends App {
  ChiselStage.emitSystemVerilog(
    new MatExecBF16OneHotProbe(MatParams(
      addrWidth = 20,
      MNKWidth = 16,
      sM = 2,
      sN = 2,
      sK = 16,
      cM = 8,
      cN = 8,
      cK = 32
    )),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/MatExecBF16OneHotProbe"
    )
  )
}
