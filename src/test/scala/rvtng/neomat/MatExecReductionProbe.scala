/*
 * NeoMat Chisel test metadata
 * Tier: Support harness
 * Covers: scripted MatExec reduction/writeback stimulus available to targeted regression specs.
 * Notes: No standalone Spec owns this harness; add or remove it when its consumer is clarified.
 */
package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import rvtng.fpmath.signedFP.FNFromSignedFP

class MatExecReductionProbe(params: MatParams) extends Module {
  private val aRespT = new MatInnerTileChannelReadResp(params, params.log2CountATile, 1)
  private val bRespT = new MatInnerTileChannelReadResp(params, params.log2CountBTile, 1)

  val io = IO(new Bundle {
    val start = Input(Bool())
    val done = Output(Bool())
    val cycle = Output(UInt(8.W))

    val resultValid = Output(Bool())
    val resultR37 = Output(UInt(32.W))
    val ppCmdFire = Output(Bool())
    val ppCmdAddr = Output(UInt(params.addrWidth.W))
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
  val curLoadReg = RegInit(0.U(1.W))

  val zeroAResp = 0.U.asTypeOf(Vec(params.busChannel, aRespT))
  val zeroBResp = 0.U.asTypeOf(Vec(params.busChannel, bRespT))
  exe.io.busAResp := zeroAResp
  exe.io.busBResp := zeroBResp
  exe.io.busAReq.ready := true.B
  exe.io.busBReq.ready := true.B
  exe.io.busAScaleReq.ready := true.B
  exe.io.busBScaleReq.ready := true.B
  exe.io.busAAck := false.B
  exe.io.busBAck := false.B
  exe.io.busAScaleAck := false.B
  exe.io.busBScaleAck := false.B
  exe.io.busAScaleResp := 0.U.asTypeOf(exe.io.busAScaleResp)
  exe.io.busBScaleResp := 0.U.asTypeOf(exe.io.busBScaleResp)

  private def driveBf16PayloadMeta(resp: MatInnerTileChannelReadResp): Unit = {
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
  val calcClear = WireDefault(false.B)
  val calcWriteback = WireDefault(false.B)
  val calcPending = RegInit(VecInit(Seq.fill(2)(false.B)))
  val calcPendingIdx = Wire(UInt(1.W))
  calcPendingIdx := PriorityEncoder(calcPending.asUInt)

  when(state === sRun) {
    when(scriptCycle === 0.U) { calcPending(0) := true.B }
    when(scriptCycle === 1.U) { calcPending(1) := true.B }
  }

  when(calcPending.asUInt =/= 0.U) {
    issueCalc := true.B
    when(calcPendingIdx === 0.U) {
      calcRegA := 0.U
      calcRegB := 0.U
      calcClear := true.B
      calcWriteback := false.B
    }.otherwise {
      calcRegA := 1.U
      calcRegB := 1.U
      calcClear := false.B
      calcWriteback := true.B
    }
  }

  exe.io.calc.valid := state === sRun && issueCalc
  exe.io.calc.bits.regA := calcRegA
  exe.io.calc.bits.regB := calcRegB
  exe.io.calc.bits.regC := 0.U
  exe.io.calc.bits.cSlotMask := "b0001".U
  exe.io.calc.bits.releaseA := false.B
  exe.io.calc.bits.releaseB := false.B
  exe.io.calc.bits.dataType := NeoMatDataType.bf16
  exe.io.calc.bits.bf16 := true.B
  exe.io.calc.bits.clear := calcClear
  exe.io.calc.bits.writeback := calcWriteback
  when(exe.io.calc.fire) {
    calcPending(calcPendingIdx) := false.B
  }

  pp.io.cmdIn.valid := state === sRun && scriptCycle === 0.U
  pp.io.cmdIn.bits.addr := "h2000".U
  pp.io.cmdIn.bits.stride := 64.U
  pp.io.cmdIn.bits.swizzle := 0.U
  pp.io.cmdIn.bits.clear := true.B
  pp.io.cmdIn.bits.last := true.B
  pp.io.cmdIn.bits.slotInCohort := 0.U
  pp.io.cmdIn.bits.cohortLast := true.B
  pp.io.cmdIn.bits.activeMask := 1.U

  pp.io.busRReq.ready := true.B
  pp.io.busRResp := 0.U.asTypeOf(pp.io.busRResp)
  pp.io.busWReq.ready := true.B
  pp.io.busWResp.valid := RegNext(pp.io.busWReq.fire, false.B)
  pp.io.busWResp.last := RegNext(pp.io.busWReq.bits.last, false.B)

  pp.io.result <> exe.io.result
  pp.io.ppAlloc.ready := true.B

  when(holdAResp) {
    for (c <- 0 until params.busChannel) {
      exe.io.busAResp(c).valid := true.B
      exe.io.busAResp(c).regId := curLoadReg
      exe.io.busAResp(c).position := 0.U
      driveBf16PayloadMeta(exe.io.busAResp(c))
      exe.io.busAResp(c).data := VecInit.tabulate(params.channelWidth) { idx =>
        if (c == 3 && idx == 10) Mux(curLoadReg === 0.U, "h80".U(8.W), 0.U(8.W))
        else if (c == 3 && idx == 11) Mux(curLoadReg === 0.U, "h3f".U(8.W), 0.U(8.W))
        else 0.U(8.W)
      }
    }
  }

  when(holdBResp) {
    for (c <- 0 until params.busChannel) {
      exe.io.busBResp(c).valid := true.B
      exe.io.busBResp(c).regId := curLoadReg
      exe.io.busBResp(c).position := 0.U
      driveBf16PayloadMeta(exe.io.busBResp(c))
      exe.io.busBResp(c).data := VecInit.tabulate(params.channelWidth) { idx =>
        if (c == 7 && idx == 10) Mux(curLoadReg === 0.U, "h80".U(8.W), 0.U(8.W))
        else if (c == 7 && idx == 11) Mux(curLoadReg === 0.U, "h3f".U(8.W), 0.U(8.W))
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
      when(scriptCycle === 32.U) { state := sDone }
    }
    is(sDone) {
      when(!io.start) { state := sIdle }
    }
  }

  io.done := state === sDone
  io.cycle := scriptCycle
  io.resultValid := exe.io.result.valid && exe.io.result.bits.rowBase === 0.U
  io.resultR37 := FNFromSignedFP(exe.io.result.bits.data(3)(7))
  io.ppCmdFire := pp.io.cmdIn.fire
  io.ppCmdAddr := pp.io.cmdIn.bits.addr
  io.busWFire := VecInit(Seq.fill(params.busWriteChannel)(pp.io.busWReq.fire))
  io.busWAddr := pp.io.busWReq.bits.addr
  io.busWData := VecInit(pp.io.busWReq.bits.data.map(_.asUInt))
  io.busWLast := VecInit(Seq.fill(params.busWriteChannel)(pp.io.busWReq.bits.last))
}

object MatExecReductionProbeEmit extends App {
  ChiselStage.emitSystemVerilog(
    new MatExecReductionProbe(MatParams(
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
      "-o=generated/MatExecReductionProbe"
    )
  )
}
