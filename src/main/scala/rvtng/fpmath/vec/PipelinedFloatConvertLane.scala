package rvtng.fpmath.vec

import chisel3._
import chisel3.util.{Cat, MuxLookup, RegEnable}
import hardfloat._
import hardfloat.consts._

object PipelinedFloatConvertLane {
  val latency = CvtLatency.PipelinedFloatLane
}

class PipelinedFloatConvertLane extends Module {
  val io = IO(new Bundle {
    val enable = Input(Bool())
    val in = Input(UInt(32.W))
    val mode = Input(UInt(3.W))
    val s32ToFP32 = Output(UInt(32.W))
    val fp32ToS32 = Output(UInt(32.W))
    val fp16ToFP32 = Output(UInt(32.W))
    val bf16ToFP32 = Output(UInt(32.W))
    val fp32ToFP16 = Output(UInt(16.W))
    val fp32ToBF16 = Output(UInt(16.W))
  })

  // Split S32 normalization before its CLZ/shift network.  The first stage
  // contains only input selection and two's-complement magnitude generation;
  // the second stage contains HardFloat recoding/normalization.
  private val inputValidS1 = RegNext(io.enable, false.B)
  private val inputS1 = RegEnable(io.in, io.enable)
  private val modeS1 = RegEnable(io.mode, io.enable)
  private val s32SignS1 = RegEnable(io.in(31), io.enable)
  private val s32MagnitudeS1 = RegEnable(Mux(io.in(31), -io.in, io.in), io.enable)

  private val s32RawReg = Reg(new RawFloat(6, 32))
  private val fp32RecReg = Reg(Bits(33.W))
  private val fp16RecReg = Reg(Bits(17.W))
  private val inputReg = Reg(UInt(32.W))
  private val modeReg = Reg(UInt(3.W))

  private val s32UnsignedRaw = rawFloatFromIN(false.B, s32MagnitudeS1)
  private val s32Raw = Wire(new RawFloat(6, 32))
  s32Raw := s32UnsignedRaw
  s32Raw.sign := s32SignS1

  when(inputValidS1) {
    s32RawReg := s32Raw
    fp32RecReg := recFNFromFN(8, 24, inputS1)
    fp16RecReg := recFNFromFN(5, 11, inputS1(15, 0))
    inputReg := inputS1
    modeReg := modeS1
  }

  private val s32Round = Module(new RoundAnyRawFNToRecFN(
    6,
    32,
    8,
    24,
    flRoundOpt_sigMSBitAlwaysZero | flRoundOpt_neverUnderflows
  ))
  s32Round.io.invalidExc := false.B
  s32Round.io.infiniteExc := false.B
  s32Round.io.in := s32RawReg
  s32Round.io.roundingMode := modeReg
  s32Round.io.detectTininess := tininess_afterRounding
  io.s32ToFP32 := fNFromRecFN(8, 24, s32Round.io.out)

  private val fp32ToS32 = Module(new RecFNToIN(8, 24, 32))
  fp32ToS32.io.in := fp32RecReg
  fp32ToS32.io.roundingMode := modeReg
  fp32ToS32.io.signedOut := true.B
  io.fp32ToS32 := fp32ToS32.io.out

  private val fp16ToFP32 = Module(new RecFNToRecFN(5, 11, 8, 24))
  fp16ToFP32.io.in := fp16RecReg
  fp16ToFP32.io.roundingMode := modeReg
  fp16ToFP32.io.detectTininess := tininess_afterRounding
  private val fp16Converted = fNFromRecFN(8, 24, fp16ToFP32.io.out)
  private val fp16Input = inputReg(15, 0)
  private val fp16IsNaN = fp16Input(14, 10).andR && fp16Input(9, 0).orR
  private val fp16InputQuietPayload = (fp16Input(9, 0) << 13) | "h400000".U(23.W)
  io.fp16ToFP32 := Mux(
    fp16IsNaN,
    Cat(fp16Input(15), "hff".U(8.W), fp16InputQuietPayload),
    fp16Converted
  )

  io.bf16ToFP32 := Cat(inputReg(15, 0), 0.U(16.W))

  private val fp32ToFP16 = Module(new RecFNToRecFN(8, 24, 5, 11))
  fp32ToFP16.io.in := fp32RecReg
  fp32ToFP16.io.roundingMode := modeReg
  fp32ToFP16.io.detectTininess := tininess_afterRounding
  private val fp16Result = fNFromRecFN(5, 11, fp32ToFP16.io.out)

  private val fp32IsNaN = inputReg(30, 23).andR && inputReg(22, 0).orR
  private val fp32ToFP16QuietPayload = inputReg(22, 13) | "h200".U(10.W)
  private val bf16QuietPayload = inputReg(22, 16) | "h40".U(7.W)
  io.fp32ToFP16 := Mux(
    fp32IsNaN,
    Cat(inputReg(31), "h1f".U(5.W), fp32ToFP16QuietPayload),
    fp16Result
  )

  // BF16 has the same exponent as FP32, so a full RecFN conversion is
  // unnecessary.  Round the discarded low half directly and preserve all
  // five architected rounding modes with a single 16-bit incrementer.
  private val bf16Upper = inputReg(31, 16)
  private val bf16Lower = inputReg(15, 0)
  private val bf16Inexact = bf16Lower.orR
  private val bf16RoundUp = MuxLookup(modeReg, false.B)(Seq(
    round_near_even ->
      (bf16Lower(15) && (bf16Lower(14, 0).orR || bf16Upper(0))),
    round_minMag -> false.B,
    round_min -> (inputReg(31) && bf16Inexact),
    round_max -> (!inputReg(31) && bf16Inexact),
    round_near_maxMag -> bf16Lower(15)
  ))
  private val bf16Result = bf16Upper + bf16RoundUp
  io.fp32ToBF16 := Mux(
    fp32IsNaN,
    Cat(inputReg(31), "hff".U(8.W), bf16QuietPayload),
    bf16Result
  )
}
