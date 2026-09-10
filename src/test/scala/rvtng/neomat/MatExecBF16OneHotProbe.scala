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
  private val targetRow = math.min(3, params.cM - 1)
  private val targetCol = params.cN - 1
  private val aPayloadGeometry = params.a
  private val bPayloadGeometry = params.b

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
  val aCmdIssued = RegInit(false.B)
  val bCmdIssued = RegInit(false.B)
  val aRespReq = Reg(new MatTileReadReq(
    params, params.a))
  val bRespReq = Reg(new MatTileReadReq(
    params, params.b))
  val resultReg = RegInit(VecInit(Seq.fill(params.cM)(VecInit(Seq.fill(params.cN)(0.U(32.W))))))
  val targetExpReg = RegInit(0.S(params.wE.W))
  val targetFracReg = RegInit(0.S(params.wF.W))

  exe.io.ldA.valid := state === sLoadA && !aCmdIssued
  exe.io.ldA.bits.regId := 0.U
  exe.io.ldA.bits.dataType := NeoMatDataType.bf16
  exe.io.ldA.bits.wideK := false.B
  exe.io.ldA.bits.addr := 0.U
  exe.io.ldA.bits.stride := 32.U
  exe.io.ldA.bits.swizzle := 0.U
  exe.io.ldA.bits.uramRange.lo := 0.U
  exe.io.ldA.bits.uramRange.hi := 48.U
  exe.io.ldA.bits.zeroPad.hiValid := true.B
  exe.io.ldA.bits.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))
  exe.io.ldA.bits.scale.ownerAddr := 0.U
  exe.io.ldA.bits.scale.ownerId := 0.U
  exe.io.ldA.bits.scale.groupSel := 0.U
  exe.io.ldA.bits.scale.ownerLast := false.B

  exe.io.ldB.valid := state === sLoadB && !bCmdIssued
  exe.io.ldB.bits.regId := 0.U
  exe.io.ldB.bits.dataType := NeoMatDataType.bf16
  exe.io.ldB.bits.wideK := false.B
  exe.io.ldB.bits.addr := "h1000".U
  exe.io.ldB.bits.stride := 64.U
  exe.io.ldB.bits.swizzle := 0.U
  exe.io.ldB.bits.uramRange.lo := 0.U
  exe.io.ldB.bits.uramRange.hi := 48.U
  exe.io.ldB.bits.zeroPad.hiValid := true.B
  exe.io.ldB.bits.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))
  exe.io.ldB.bits.scale.ownerAddr := 0.U
  exe.io.ldB.bits.scale.ownerId := 0.U
  exe.io.ldB.bits.scale.groupSel := 0.U
  exe.io.ldB.bits.scale.ownerLast := false.B

  exe.io.calc.valid := state === sCalc
  exe.io.calc.bits.regA := 0.U
  exe.io.calc.bits.regB := 0.U
  exe.io.calc.bits.regC := io.regC
  exe.io.calc.bits.cSlotMask := (1.U << io.regC)
  exe.io.calc.bits.releaseA := false.B
  exe.io.calc.bits.releaseB := false.B
  exe.io.calc.bits.dataType := NeoMatDataType.bf16
  exe.io.calc.bits.bf16 := true.B
  exe.io.calc.bits.clear := true.B
  exe.io.calc.bits.writeback := true.B

  exe.io.busAReq.ready := !holdAResp
  exe.io.busBReq.ready := !holdBResp
  exe.io.busAScaleReq.ready := true.B
  exe.io.busBScaleReq.ready := true.B
  exe.io.busAResp.valid := false.B
  exe.io.busAResp.bits := 0.U.asTypeOf(exe.io.busAResp.bits)
  exe.io.busBResp.valid := false.B
  exe.io.busBResp.bits := 0.U.asTypeOf(exe.io.busBResp.bits)
  exe.io.busAScaleResp.valid := false.B
  exe.io.busAScaleResp.bits := 0.U.asTypeOf(exe.io.busAScaleResp.bits)
  exe.io.busBScaleResp.valid := false.B
  exe.io.busBScaleResp.bits := 0.U.asTypeOf(exe.io.busBScaleResp.bits)

  private def driveBf16PayloadMeta(
      resp: MatTileReadResp,
      req: MatTileReadReq
  ): Unit = {
    resp.portMask := req.portMask
    resp.regId := req.regId
    resp.position := req.position
    resp.dataType := req.dataType
    resp.wideK := req.wideK
    resp.zeroPad := req.zeroPad
    resp.last := req.last
  }

  when(exe.io.ldA.fire) {
    aCmdIssued := true.B
  }
  when(exe.io.ldB.fire) {
    bCmdIssued := true.B
  }

  when(exe.io.busAReq.fire) {
    aRespReq := exe.io.busAReq.bits
    holdAResp := true.B
  }
  when(exe.io.busBReq.fire) {
    bRespReq := exe.io.busBReq.bits
    holdBResp := true.B
  }

  when(holdAResp) {
    exe.io.busAResp.valid := true.B
    driveBf16PayloadMeta(exe.io.busAResp.bits, aRespReq)
    for (c <- 0 until aPayloadGeometry.portCount) {
      exe.io.busAResp.bits.data(c) := VecInit.tabulate(params.channelWidth) { idx =>
        if (c == targetRow % aPayloadGeometry.portCount && idx == 10)
          Mux(aRespReq.position === (targetRow / aPayloadGeometry.portCount).U,
            io.aValue(7, 0), 0.U)
        else if (c == targetRow % aPayloadGeometry.portCount && idx == 11)
          Mux(aRespReq.position === (targetRow / aPayloadGeometry.portCount).U,
            io.aValue(15, 8), 0.U)
        else 0.U(8.W)
      }
    }
  }

  when(holdBResp) {
    exe.io.busBResp.valid := true.B
    driveBf16PayloadMeta(exe.io.busBResp.bits, bRespReq)
    for (c <- 0 until bPayloadGeometry.portCount) {
      exe.io.busBResp.bits.data(c) := VecInit.tabulate(params.channelWidth) { idx =>
        if (c == targetCol % bPayloadGeometry.portCount && idx == 10)
          Mux(bRespReq.position === (targetCol / bPayloadGeometry.portCount).U,
            io.bValue(7, 0), 0.U)
        else if (c == targetCol % bPayloadGeometry.portCount && idx == 11)
          Mux(bRespReq.position === (targetCol / bPayloadGeometry.portCount).U,
            io.bValue(15, 8), 0.U)
        else 0.U(8.W)
      }
    }
  }

  when(exe.io.busAResp.fire) {
    holdAResp := false.B
  }
  when(exe.io.busBResp.fire) {
    holdBResp := false.B
  }

  when(exe.io.result.valid) {
    for (r <- 0 until 4; n <- 0 until params.cN) {
      resultReg(exe.io.result.bits.rowBase + r.U)(n) :=
        FNFromSignedFP(exe.io.result.bits.data(r)(n))
    }
    when(exe.io.result.bits.rowBase === 0.U) {
      targetExpReg := exe.io.result.bits.data(targetRow)(targetCol).exp
      targetFracReg := exe.io.result.bits.data(targetRow)(targetCol).frac
    }
  }

  switch(state) {
    is(sIdle) {
      when(io.start) {
        aCmdIssued := false.B
        bCmdIssued := false.B
        state := sLoadA
      }
    }
    is(sLoadA) {
      when(exe.io.ldAAck) {
        state := sLoadB
      }
    }
    is(sLoadB) {
      when(exe.io.ldBAck) {
        state := sCalc
      }
    }
    is(sCalc) {
      when(exe.io.calc.fire) { state := sWait }
    }
    is(sWait) {
      when(exe.io.result.valid && exe.io.result.bits.rowBase === 0.U) { state := sDone }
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
      MNKWidth = 16,
      sM = 2,
      sN = 2,
      sK = 16,
      cM = 8,
      cN = 8)),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/MatExecBF16OneHotProbe"
    )
  )
}
