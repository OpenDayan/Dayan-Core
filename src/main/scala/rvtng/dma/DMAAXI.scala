package rvtng.dma

import chisel3._
import chisel3.util._
import rvtng.bus._

import freechips.rocketchip.amba.axi4._

object DMAAXI {
  val BurstFixed = 0.U(2.W)
  val BurstIncr = 1.U(2.W)
  val CounterEntries = 256
  val CounterIndexBits = 8
  val BeatCounterBits = 8

  def min3(a: UInt, b: UInt, c: UInt): UInt = {
    val ab = Mux(a < b, a, b)
    Mux(ab < c, ab, c)
  }

  def lowerId(id: UInt, params: DMAParams): UInt = id(params.log2MaxOutStanding - 1, 0)

  def counterIndex(id: UInt, params: DMAParams): UInt = {
    val low = lowerId(id, params)
    if (params.log2MaxOutStanding >= CounterIndexBits) {
      low(CounterIndexBits - 1, 0)
    } else {
      Cat(0.U((CounterIndexBits - params.log2MaxOutStanding).W), low)
    }
  }

  def counterIndexFromDmaId(id: UInt, params: DMAParams): UInt = {
    if (params.log2MaxOutStanding >= CounterIndexBits) {
      id(CounterIndexBits - 1, 0)
    } else {
      Cat(0.U((CounterIndexBits - params.log2MaxOutStanding).W), id)
    }
  }

  def addBeatToId(id: UInt, beat: UInt, params: DMAParams): UInt = {
    (id + beat)(params.log2MaxOutStanding - 1, 0)
  }
}

class DMAAXIReader(params: DMAParams) extends Module {
  private val beatBytes = params.beatBytes
  private val beatOffsetBits = log2Ceil(beatBytes)
  private val pageOffsetBits = 12
  private val maxPageBeats = 4096 / beatBytes
  private val axiParams = AXI4BundleParameters(params.addressBits, params.dataBits, params.sourceBits - 1)

  val readReq = IO(Flipped(Decoupled(new DMAReadReq(params))))
  val readResp = IO(Decoupled(new DMAReadComp(params)))
  val axi = IO(new AXI4Bundle(axiParams))

  axi.aw.valid := false.B
  axi.aw.bits := DontCare
  axi.w.valid := false.B
  axi.w.bits := DontCare
  axi.b.ready := true.B

  private val sIdle :: sCollectReqs :: Nil = Enum(2)
  private val state = RegInit(sIdle)

  private val drainLeft = Reg(UInt(params.burstLenBits.W))
  private val firstReq = Reg(new DMAReadReq(params))
  private val burstBeats = Reg(UInt(params.burstLenBits.W))
  private val readBeatCounters = RegInit(VecInit(Seq.fill(DMAAXI.CounterEntries)(0.U(DMAAXI.BeatCounterBits.W))))

  private val beatsToPage = if (beatOffsetBits >= pageOffsetBits) {
    1.U(params.burstLenBits.W)
  } else {
    val beatInPage = readReq.bits.addr(pageOffsetBits - 1, beatOffsetBits)
    val beats = maxPageBeats.U((pageOffsetBits - beatOffsetBits + 1).W) - beatInPage
    Mux(beats > params.maxBurstLen.U, params.maxBurstLen.U, beats)(params.burstLenBits - 1, 0)
  }
  private val reqBurstBeats = Mux(readReq.bits.burstBeats === 0.U, 1.U, readReq.bits.burstBeats)
  private val arBurstBeats = DMAAXI.min3(reqBurstBeats, params.maxBurstLen.U, beatsToPage)

  private val issueSingleBeat = state === sIdle && arBurstBeats === 1.U
  private val issueCollectedBurst = state === sCollectReqs && drainLeft === 1.U
  private val arIssueBeats = Mux(state === sIdle, arBurstBeats, burstBeats)
  private val arIssueReq = Wire(new DMAReadReq(params))
  arIssueReq := Mux(state === sIdle, readReq.bits, firstReq)

  axi.ar.valid := readReq.valid && (issueSingleBeat || issueCollectedBurst)
  axi.ar.bits.addr := arIssueReq.addr
  axi.ar.bits.id := arIssueReq.id
  axi.ar.bits.size := log2Ceil(beatBytes).U
  axi.ar.bits.len := arIssueBeats - 1.U
  axi.ar.bits.burst := Mux(arIssueBeats === 1.U, DMAAXI.BurstFixed, DMAAXI.BurstIncr)
  axi.ar.bits.lock := DontCare
  axi.ar.bits.cache := DontCare
  axi.ar.bits.prot := DontCare
  axi.ar.bits.qos := DontCare

  readReq.ready := Mux(state === sIdle,
    Mux(arBurstBeats === 1.U, axi.ar.ready, true.B),
    Mux(drainLeft === 1.U, axi.ar.ready, true.B)
  )
  when(state === sIdle && readReq.fire) {
    when(arBurstBeats === 1.U) {
      readBeatCounters(DMAAXI.counterIndexFromDmaId(readReq.bits.id, params)) := 0.U
    }.otherwise {
      firstReq := readReq.bits
      burstBeats := arBurstBeats
      drainLeft := arBurstBeats - 1.U
      state := sCollectReqs
    }
  }.elsewhen(state === sCollectReqs && readReq.fire) {
    when(drainLeft === 1.U) {
      readBeatCounters(DMAAXI.counterIndexFromDmaId(firstReq.id, params)) := 0.U
      state := sIdle
    }.otherwise {
      drainLeft := drainLeft - 1.U
    }
  }

  private val rLowerId = DMAAXI.lowerId(axi.r.bits.id, params)
  private val rBeatCount = readBeatCounters(DMAAXI.counterIndex(axi.r.bits.id, params))
  readResp.valid := axi.r.valid
  readResp.bits.data := axi.r.bits.data.asTypeOf(readResp.bits.data)
  readResp.bits.tid := DMAAXI.addBeatToId(rLowerId, rBeatCount, params)
  axi.r.ready := readResp.ready

  when(readResp.fire) {
    readBeatCounters(DMAAXI.counterIndex(axi.r.bits.id, params)) := rBeatCount + 1.U
  }
}

class DMAAXIWriter(params: DMAParams) extends Module {
  private val beatBytes = params.beatBytes
  private val beatOffsetBits = log2Ceil(beatBytes)
  private val pageOffsetBits = 12
  private val maxPageBeats = 4096 / beatBytes

  val writeReq = IO(Flipped(Decoupled(new DMAWriteReq(params))))
  val writeResp = IO(Decoupled(UInt(params.log2MaxOutStanding.W)))
  val axi = IO(new AXI4Bundle(AXI4BundleParameters(params.addressBits, params.dataBits, params.sourceBits - 1)))

  axi.ar.valid := false.B
  axi.ar.bits := DontCare
  axi.r.ready := true.B

  private val sIdle :: sWriteData :: Nil = Enum(2)
  private val state = RegInit(sIdle)

  private val firstReq = Reg(new DMAWriteReq(params))
  private val burstBeats = Reg(UInt(params.burstLenBits.W))
  private val wIdx = Reg(UInt(params.burstLenBits.W))

  private val beatsToPage = if (beatOffsetBits >= pageOffsetBits) {
    1.U(params.burstLenBits.W)
  } else {
    val beatInPage = writeReq.bits.addr(pageOffsetBits - 1, beatOffsetBits)
    val beats = maxPageBeats.U((pageOffsetBits - beatOffsetBits + 1).W) - beatInPage
    Mux(beats > params.maxBurstLen.U, params.maxBurstLen.U, beats)(params.burstLenBits - 1, 0)
  }
  private val reqBurstBeats = Mux(writeReq.bits.burstBeats === 0.U, 1.U, writeReq.bits.burstBeats)
  private val awBurstBeats = DMAAXI.min3(reqBurstBeats, params.maxBurstLen.U, beatsToPage)

  axi.aw.valid := state === sIdle && writeReq.valid
  axi.aw.bits.addr := writeReq.bits.addr
  axi.aw.bits.id := writeReq.bits.id
  axi.aw.bits.size := log2Ceil(beatBytes).U
  axi.aw.bits.len := awBurstBeats - 1.U
  axi.aw.bits.burst := Mux(awBurstBeats === 1.U, DMAAXI.BurstFixed, DMAAXI.BurstIncr)
  axi.aw.bits.lock := DontCare
  axi.aw.bits.cache := DontCare
  axi.aw.bits.prot := DontCare
  axi.aw.bits.qos := DontCare

  private val sendFirstW = state === sWriteData && wIdx === 0.U
  private val sendTailW = state === sWriteData && wIdx =/= 0.U
  axi.w.valid := Mux(sendFirstW, true.B, sendTailW && writeReq.valid)
  axi.w.bits.data := Mux(sendFirstW, firstReq.data.asUInt, writeReq.bits.data.asUInt)
  axi.w.bits.strb := Fill(beatBytes, 1.U(1.W))
  axi.w.bits.last := wIdx === burstBeats - 1.U

  writeReq.ready := Mux(state === sIdle, axi.aw.ready, sendTailW && axi.w.ready)

  when(state === sIdle && writeReq.fire) {
    firstReq := writeReq.bits
    burstBeats := awBurstBeats
    wIdx := 0.U
    state := sWriteData
  }.elsewhen(state === sWriteData && axi.w.fire) {
    wIdx := wIdx + 1.U
    when(wIdx === burstBeats - 1.U) {
      state := sIdle
    }
  }

  writeResp.valid := axi.b.valid
  writeResp.bits := DMAAXI.lowerId(axi.b.bits.id, params)
  axi.b.ready := writeResp.ready
}
