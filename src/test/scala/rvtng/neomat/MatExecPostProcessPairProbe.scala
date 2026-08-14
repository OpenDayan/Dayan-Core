/*
 * NeoMat Chisel test metadata
 * Tier: Support harness
 * Covers: scripted MatExec-to-MatPostProcess pairing stimulus for targeted writeback specs.
 * Notes: This file should stay a harness; assertions belong in the paired Spec.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import rvtng.fpmath.signedFP.FNFromSignedFP

class MatExecPostProcessPairProbe(params: MatParams) extends Module {
  val io = IO(new Bundle {
    val start = Input(Bool())
    val done = Output(Bool())
    val cycle = Output(UInt(8.W))

    val resultValid = Output(Bool())
    val resultR37 = Output(UInt(32.W))
    val ppResultValid = Output(Bool())
    val ppResultR37 = Output(UInt(32.W))
    val ppCmdValid = Output(Bool())
    val ppCmdReady = Output(Bool())
    val ppCmdFire = Output(Bool())
    val ppCmdAddr = Output(UInt(params.addrWidth.W))
    val ppCmdLast = Output(Bool())

    val busWFire = Output(Vec(params.busWriteChannel, Bool()))
    val busWAddr = Output(Vec(params.busWriteChannel, UInt(params.addrWidth.W)))
    val busWData = Output(Vec(params.busWriteChannel, UInt((params.channelWidth * 8).W)))
    val busWLast = Output(Vec(params.busWriteChannel, Bool()))
  })

  val exe = Module(new MatExec(params))
  val pp = Module(new MatPostProcess(params))

  val Seq(
    sIdle, sLdA0, sLdA0Resp, sLdA1, sLdA1Resp,
    sLdB0, sLdB0Resp, sLdB1, sLdB1Resp, sRun, sDone
  ) = Enum(11)
  val state = RegInit(sIdle)
  val scriptCycle = RegInit(0.U(8.W))

  val holdAResp = RegInit(false.B)
  val holdBResp = RegInit(false.B)

  def bf16Lo(hex: String): UInt = hex.U(8.W)
  def bf16Hi(hex: String): UInt = hex.U(8.W)

  val aValLo = VecInit(Seq("h80".U(8.W), "h00".U(8.W))) // 1.0, 2.0
  val aValHi = VecInit(Seq("h3f".U(8.W), "h40".U(8.W)))
  val bValLo = VecInit(Seq("h80".U(8.W), "h80".U(8.W))) // 1.0, 4.0
  val bValHi = VecInit(Seq("h3f".U(8.W), "h40".U(8.W)))

  val curLoadReg = RegInit(0.U(1.W))

  exe.io.busAResp.valid := false.B
  exe.io.busAResp.bits := 0.U.asTypeOf(exe.io.busAResp.bits)
  exe.io.busBResp.valid := false.B
  exe.io.busBResp.bits := 0.U.asTypeOf(exe.io.busBResp.bits)
  exe.io.busAReq.ready := true.B
  exe.io.busBReq.ready := true.B
  exe.io.busAScaleReq.ready := true.B
  exe.io.busBScaleReq.ready := true.B
  exe.io.busAScaleResp.valid := false.B
  exe.io.busAScaleResp.bits := 0.U.asTypeOf(exe.io.busAScaleResp.bits)
  exe.io.busBScaleResp.valid := false.B
  exe.io.busBScaleResp.bits := 0.U.asTypeOf(exe.io.busBScaleResp.bits)

  private def driveBf16PayloadMeta(resp: MatTileReadResp): Unit = {
    resp.portMask := Fill(params.busChannel, 1.U(1.W))
    resp.dataType := NeoMatDataType.bf16
    resp.wideK := false.B
    resp.zeroPad.hiValid := true.B
    resp.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))
    resp.last := true.B
  }

  exe.io.ldA.valid := state === sLdA0 || state === sLdA1
  exe.io.ldA.bits.regId := Mux(state === sLdA0, 0.U, 1.U)
  exe.io.ldA.bits.dataType := NeoMatDataType.bf16
  exe.io.ldA.bits.wideK := false.B
  exe.io.ldA.bits.addr := 0.U
  exe.io.ldA.bits.stride := 32.U
  exe.io.ldA.bits.swizzle := 0.U
  exe.io.ldA.bits.uramRange.lo := 0.U
  exe.io.ldA.bits.uramRange.hi := 48.U
  exe.io.ldA.bits.zeroPad.hiValid := true.B
  exe.io.ldA.bits.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))
  exe.io.ldA.bits.scale.enable := false.B
  exe.io.ldA.bits.scale.addr := 0.U
  exe.io.ldA.bits.scale.stride := 0.U
  exe.io.ldA.bits.scale.zeroPad.hiValid := true.B
  exe.io.ldA.bits.scale.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))

  exe.io.ldB.valid := state === sLdB0 || state === sLdB1
  exe.io.ldB.bits.regId := Mux(state === sLdB0, 0.U, 1.U)
  exe.io.ldB.bits.dataType := NeoMatDataType.bf16
  exe.io.ldB.bits.wideK := false.B
  exe.io.ldB.bits.addr := "h1000".U
  exe.io.ldB.bits.stride := 64.U
  exe.io.ldB.bits.swizzle := 0.U
  exe.io.ldB.bits.uramRange.lo := 0.U
  exe.io.ldB.bits.uramRange.hi := 48.U
  exe.io.ldB.bits.zeroPad.hiValid := true.B
  exe.io.ldB.bits.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))
  exe.io.ldB.bits.scale.enable := false.B
  exe.io.ldB.bits.scale.addr := 0.U
  exe.io.ldB.bits.scale.stride := 0.U
  exe.io.ldB.bits.scale.zeroPad.hiValid := true.B
  exe.io.ldB.bits.scale.zeroPad.wiValidMask := Fill(params.cM, 1.U(1.W))

  val issueCalc = WireDefault(false.B)
  val calcRegA = WireDefault(0.U(params.log2CountATile.W))
  val calcRegB = WireDefault(0.U(params.log2CountBTile.W))
  val calcRegC = WireDefault(0.U(params.log2CountCTile.W))
  val calcPending = RegInit(VecInit(Seq.fill(4)(false.B)))
  val calcPendingIdx = Wire(UInt(2.W))
  calcPendingIdx := PriorityEncoder(calcPending.asUInt)

  when(state === sRun) {
    when(scriptCycle === 3.U) { calcPending(0) := true.B }
    when(scriptCycle === 5.U) { calcPending(1) := true.B }
    when(scriptCycle === 6.U) { calcPending(2) := true.B }
    when(scriptCycle === 7.U) { calcPending(3) := true.B }
  }

  when(calcPending.asUInt =/= 0.U) {
    issueCalc := true.B
    switch(calcPendingIdx) {
      is(0.U) {
        calcRegA := 0.U; calcRegB := 0.U; calcRegC := 0.U
      }
      is(1.U) {
        calcRegA := 0.U; calcRegB := 1.U; calcRegC := 1.U
      }
      is(2.U) {
        calcRegA := 1.U; calcRegB := 0.U; calcRegC := 2.U
      }
      is(3.U) {
        calcRegA := 1.U; calcRegB := 1.U; calcRegC := 3.U
      }
    }
  }

  exe.io.calc.valid := state === sRun && issueCalc
  exe.io.calc.bits.regA := calcRegA
  exe.io.calc.bits.regB := calcRegB
  exe.io.calc.bits.regC := calcRegC
  exe.io.calc.bits.cSlotMask := "b1111".U
  exe.io.calc.bits.releaseA := false.B
  exe.io.calc.bits.releaseB := false.B
  exe.io.calc.bits.dataType := NeoMatDataType.bf16
  exe.io.calc.bits.bf16 := true.B
  exe.io.calc.bits.clear := true.B
  exe.io.calc.bits.writeback := true.B
  when(exe.io.calc.fire) {
    calcPending(calcPendingIdx) := false.B
  }

  val issuePp = WireDefault(false.B)
  val ppAddr = WireDefault(0.U(params.addrWidth.W))
  val ppLast = WireDefault(false.B)
  val ppPending = RegInit(VecInit(Seq.fill(4)(false.B)))
  val ppPendingIdx = Wire(UInt(2.W))
  ppPendingIdx := PriorityEncoder(ppPending.asUInt)

  when(state === sRun) {
    when(scriptCycle === 0.U) { ppPending(0) := true.B }
    when(scriptCycle === 1.U) { ppPending(1) := true.B }
    when(scriptCycle === 2.U) { ppPending(2) := true.B }
    when(scriptCycle === 4.U) { ppPending(3) := true.B }
  }

  when(ppPending.asUInt =/= 0.U) {
    issuePp := true.B
    switch(ppPendingIdx) {
      is(0.U) { ppAddr := "h2000".U }
      is(1.U) { ppAddr := "h2020".U }
      is(2.U) { ppAddr := "h2200".U }
      is(3.U) { ppAddr := "h2220".U; ppLast := true.B }
    }
  }

  pp.io.cmdIn.valid := state === sRun && issuePp
  pp.io.cmdIn.bits.addr := ppAddr
  pp.io.cmdIn.bits.stride := 64.U
  pp.io.cmdIn.bits.swizzle := 0.U
  pp.io.cmdIn.bits.uramRange.lo := 0.U
  pp.io.cmdIn.bits.uramRange.hi := 48.U
  pp.io.cmdIn.bits.clear := true.B
  pp.io.cmdIn.bits.last := ppLast
  pp.io.cmdIn.bits.slotInCohort := ppPendingIdx
  pp.io.cmdIn.bits.cohortLast := ppPendingIdx === 3.U
  pp.io.cmdIn.bits.activeMask := "b1111".U
  when(pp.io.cmdIn.fire) {
    ppPending(ppPendingIdx) := false.B
  }

  pp.io.busRReq.ready := true.B
  pp.io.busRResp.valid := false.B
  pp.io.busRResp.bits := 0.U.asTypeOf(pp.io.busRResp.bits)

  pp.io.busWReq.ready := true.B
  val busWFire = Wire(Vec(params.busWriteChannel, Bool()))
  busWFire := VecInit(Seq.fill(params.busWriteChannel)(pp.io.busWReq.fire))
  pp.io.busWResp.valid := RegNext(pp.io.busWReq.fire, false.B)
  pp.io.busWResp.last := RegNext(pp.io.busWReq.bits.last, false.B)

  pp.io.result <> exe.io.result
  pp.io.ppAlloc.ready := true.B

  when(holdAResp) {
    exe.io.busAResp.valid := true.B
    exe.io.busAResp.bits.regId := curLoadReg
    exe.io.busAResp.bits.position := 0.U
    driveBf16PayloadMeta(exe.io.busAResp.bits)
    for (c <- 0 until params.busChannel) {
      exe.io.busAResp.bits.data(c) := VecInit.tabulate(params.channelWidth) { idx =>
        if (c == 3 && idx == 10) aValLo(curLoadReg)
        else if (c == 3 && idx == 11) aValHi(curLoadReg)
        else 0.U(8.W)
      }
    }
  }

  when(holdBResp) {
    exe.io.busBResp.valid := true.B
    exe.io.busBResp.bits.regId := curLoadReg
    exe.io.busBResp.bits.position := 0.U
    driveBf16PayloadMeta(exe.io.busBResp.bits)
    for (c <- 0 until params.busChannel) {
      exe.io.busBResp.bits.data(c) := VecInit.tabulate(params.channelWidth) { idx =>
        if (c == 7 && idx == 10) bValLo(curLoadReg)
        else if (c == 7 && idx == 11) bValHi(curLoadReg)
        else 0.U(8.W)
      }
    }
  }

  switch(state) {
    is(sIdle) {
      scriptCycle := 0.U
      when(io.start) { state := sLdA0 }
    }
    is(sLdA0) {
      when(exe.io.ldA.fire && exe.io.busAReq.fire) {
        curLoadReg := 0.U
        holdAResp := true.B
        state := sLdA0Resp
      }
    }
    is(sLdA0Resp) {
      holdAResp := false.B
      state := sLdA1
    }
    is(sLdA1) {
      when(exe.io.ldA.fire && exe.io.busAReq.fire) {
        curLoadReg := 1.U
        holdAResp := true.B
        state := sLdA1Resp
      }
    }
    is(sLdA1Resp) {
      holdAResp := false.B
      state := sLdB0
    }
    is(sLdB0) {
      when(exe.io.ldB.fire && exe.io.busBReq.fire) {
        curLoadReg := 0.U
        holdBResp := true.B
        state := sLdB0Resp
      }
    }
    is(sLdB0Resp) {
      holdBResp := false.B
      state := sLdB1
    }
    is(sLdB1) {
      when(exe.io.ldB.fire && exe.io.busBReq.fire) {
        curLoadReg := 1.U
        holdBResp := true.B
        state := sLdB1Resp
      }
    }
    is(sLdB1Resp) {
      holdBResp := false.B
      state := sRun
      scriptCycle := 0.U
    }
    is(sRun) {
      scriptCycle := scriptCycle + 1.U
      when(scriptCycle === 40.U) { state := sDone }
    }
    is(sDone) {
      when(!io.start) { state := sIdle }
    }
  }

  io.done := state === sDone
  io.cycle := scriptCycle
  io.resultValid := exe.io.result.valid && exe.io.result.bits.rowBase === 0.U
  io.resultR37 := FNFromSignedFP(exe.io.result.bits.data(3)(7))
  io.ppResultValid := pp.io.result.valid && pp.io.result.bits.rowBase === 0.U
  io.ppResultR37 := FNFromSignedFP(pp.io.result.bits.data(3)(7))
  io.ppCmdValid := pp.io.cmdIn.valid
  io.ppCmdReady := pp.io.cmdIn.ready
  io.ppCmdFire := pp.io.cmdIn.fire
  io.ppCmdAddr := pp.io.cmdIn.bits.addr
  io.ppCmdLast := pp.io.cmdIn.bits.last
  io.busWFire := busWFire
  io.busWAddr := pp.io.busWReq.bits.addr
  io.busWData := VecInit(pp.io.busWReq.bits.data.map(_.asUInt))
  io.busWLast := VecInit(Seq.fill(params.busWriteChannel)(pp.io.busWReq.bits.last))
}

object MatExecPostProcessPairProbeEmit extends App {
  ChiselStage.emitSystemVerilog(
    new MatExecPostProcessPairProbe(MatParams(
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
      "-o=generated/MatExecPostProcessPairProbe"
    )
  )
}
