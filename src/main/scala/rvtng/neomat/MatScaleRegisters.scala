package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

class MatScaleRegisters(
  params: MatParams,
  log2CountXTile: Int,
  lanes: Int
) extends Module {
  require(lanes > 0)
  private val log2ChannelBytes = log2Ceil(params.channelWidth)
  private val offsetWidth = math.max(1, log2ChannelBytes)
  private val vectorSpanBytes = params.busChannel * params.channelWidth
  require((1 << log2ChannelBytes) == params.channelWidth,
    "MatScaleRegisters merged scale loads require power-of-two channelWidth.")
  private val transactionCount = (lanes + params.busChannel - 1) / params.busChannel
  private val log2ScaleTransactionCount = math.max(1, log2Ceil(transactionCount))
  private val regCount = 1 << log2CountXTile
  private val cacheEntryCount = 1 << log2Ceil(lanes * math.max(params.sM, params.sN))
  private val log2CacheEntryCount = math.max(1, log2Ceil(cacheEntryCount))
  private val modeByte = 0.U(2.W)
  private val modeSpan = 1.U(2.W)
  private val modeBeatCache = 2.U(2.W)

  private def byteOffset(addr: UInt): UInt = {
    if (log2ChannelBytes == 0) {
      0.U(offsetWidth.W)
    } else {
      addr(log2ChannelBytes - 1, 0)
    }
  }

  private def alignDown(addr: UInt): UInt = {
    if (log2ChannelBytes == 0) {
      addr
    } else {
      Cat(addr(params.addrWidth - 1, log2ChannelBytes), 0.U(log2ChannelBytes.W))
    }
  }

  private def strideBeatAligned(stride: UInt): Bool = {
    if (log2ChannelBytes == 0) {
      true.B
    } else {
      stride(log2ChannelBytes - 1, 0) === 0.U
    }
  }

  private def lanePadValid(pad: ConvAZeroPadMask, lane: Int): Bool = {
    if (lane < params.cM) {
      pad.wiValidMask(lane)
    } else {
      true.B
    }
  }

  private def scaleFromByte(byte: UInt): SInt = {
    val unbiased = Wire(SInt(9.W))
    unbiased := Cat(0.U(1.W), byte).asSInt - 127.S(9.W)
    unbiased
  }

  private def cacheIndex(alignedAddr: UInt): UInt = {
    val beatAddr = if (log2ChannelBytes == 0) {
      alignedAddr
    } else {
      alignedAddr(params.addrWidth - 1, log2ChannelBytes)
    }
    if (cacheEntryCount == 1) {
      0.U(log2CacheEntryCount.W)
    } else {
      beatAddr(log2CacheEntryCount - 1, 0)
    }
  }

  private def selectByte(data: Vec[UInt], offset: UInt): UInt = {
    if (params.channelWidth == 1) {
      data(0)
    } else {
      data(offset)
    }
  }

  val io = IO(new Bundle {
    val cmdIn = Flipped(Decoupled(new DPALoadCmd(params, log2CountXTile)))
    val busReq = Decoupled(new MatInnerTileReadReq(params, log2CountXTile, log2ScaleTransactionCount))
    val busResp = Input(Vec(params.busChannel,
      new MatInnerTileChannelReadResp(params, log2CountXTile, log2ScaleTransactionCount)))

    val re = Input(Bool())
    val regId = Input(UInt(log2CountXTile.W))
    val data = Output(Vec(lanes, SInt(9.W)))
    val flush = Input(Bool())
    val localAck = Output(Bool())
  })

  val valid = RegInit(false.B)
  val finish = Wire(Bool())
  io.cmdIn.ready := !valid || finish

  val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)
  val curPos = RegInit(0.U(log2ScaleTransactionCount.W))
  val lastPos = (transactionCount - 1).U(log2ScaleTransactionCount.W)
  val activeLastPos = RegInit(0.U(log2ScaleTransactionCount.W))
  val cmdMode = RegInit(modeByte)
  val pendingPortMasks = RegInit(VecInit(Seq.fill(transactionCount)(0.U(params.busChannel.W))))

  io.busReq.valid := valid
  finish := valid && io.busReq.fire && curPos === activeLastPos

  when(io.cmdIn.fire) {
    curPos := 0.U
  }.elsewhen(io.busReq.fire) {
    curPos := curPos + 1.U
  }

  val fullPortMask = Fill(params.busChannel, 1.U(1.W))
  val inScale = io.cmdIn.bits.scale
  val inBaseOffset = byteOffset(inScale.addr)
  val inSpanLastPosWide = Wire(UInt(params.addrWidth.W))
  val inSpanEnd = inBaseOffset +& (inScale.stride * (lanes - 1).U) +& 1.U
  inSpanLastPosWide := (inSpanEnd - 1.U) / vectorSpanBytes.U
  val canUseBeatCache = if (params.channelWidth > 1) {
    inScale.stride =/= 0.U && strideBeatAligned(inScale.stride)
  } else {
    false.B
  }
  val inSpanMode = !canUseBeatCache && inSpanLastPosWide < transactionCount.U
  val inBeatCacheMode = canUseBeatCache
  val inMode = Mux(inSpanMode, modeSpan,
    Mux(inBeatCacheMode, modeBeatCache, modeByte))

  val zeroPads = RegInit(VecInit(Seq.fill(regCount)(0.U.asTypeOf(new ConvAZeroPadMask(params)))))
  val regModes = RegInit(VecInit(Seq.fill(regCount)(modeByte)))
  val regBaseOffsets = RegInit(VecInit(Seq.fill(regCount)(0.U(offsetWidth.W))))
  val regStrides = RegInit(VecInit(Seq.fill(regCount)(0.U(params.addrWidth.W))))
  val regLaneTags = RegInit(VecInit(Seq.fill(regCount)(
    VecInit(Seq.fill(lanes)(0.U(params.addrWidth.W))))))

  val cacheValid = RegInit(VecInit(Seq.fill(cacheEntryCount)(false.B)))
  val cacheTags = RegInit(VecInit(Seq.fill(cacheEntryCount)(0.U(params.addrWidth.W))))
  val cacheData = RegInit(VecInit(Seq.fill(cacheEntryCount)(
    VecInit(Seq.fill(params.channelWidth)(0.U(8.W))))))

  val nextPortMasks = Wire(Vec(transactionCount, UInt(params.busChannel.W)))
  for (pos <- 0 until transactionCount) {
    val spanMask = Wire(Vec(params.busChannel, Bool()))
    val cacheMissMask = Wire(Vec(params.busChannel, Bool()))
    for (c <- 0 until params.busChannel) {
      val portStart = pos * vectorSpanBytes + c * params.channelWidth
      val portEnd = portStart + params.channelWidth
      spanMask(c) := portStart.U < inSpanEnd && portEnd.U > inBaseOffset

      val lane = pos * params.busChannel + c
      if (lane < lanes) {
        val laneAddr = inScale.addr + inScale.stride * lane.U
        val laneTag = alignDown(laneAddr)
        val laneCacheIdx = cacheIndex(laneTag)
        val laneValid = lanePadValid(inScale.zeroPad, lane)
        val cacheHit = cacheValid(laneCacheIdx) && cacheTags(laneCacheIdx) === laneTag
        cacheMissMask(c) := laneValid && !cacheHit
      } else {
        cacheMissMask(c) := false.B
      }
    }
    nextPortMasks(pos) := Mux(inSpanMode, spanMask.asUInt,
      Mux(inBeatCacheMode, cacheMissMask.asUInt, fullPortMask))
  }
  val inAllPortMasksEmpty = !VecInit(nextPortMasks.map(mask => mask.orR)).asUInt.orR
  val inLocalAck = io.cmdIn.fire && io.cmdIn.bits.scale.enable && inAllPortMasksEmpty
  io.localAck := RegNext(inLocalAck, false.B)

  when(io.cmdIn.fire) {
    valid := io.cmdIn.bits.scale.enable && !inAllPortMasksEmpty
  }.elsewhen(finish) {
    valid := false.B
  }

  when(io.cmdIn.fire) {
    cmdMode := inMode
    activeLastPos := Mux(inSpanMode, inSpanLastPosWide(log2ScaleTransactionCount - 1, 0), lastPos)
    pendingPortMasks := nextPortMasks
  }

  io.busReq.bits.regId := cmd.regId
  io.busReq.bits.position := curPos
  val byteModeAddr = cmd.scale.addr + curPos * cmd.scale.stride * params.busChannel.U
  val spanAddr = alignDown(cmd.scale.addr) + curPos * vectorSpanBytes.U
  val cacheAddr = alignDown(cmd.scale.addr) + curPos * cmd.scale.stride * params.busChannel.U
  io.busReq.bits.addr := Mux(cmdMode === modeSpan, spanAddr,
    Mux(cmdMode === modeBeatCache, cacheAddr, byteModeAddr))
  io.busReq.bits.stride := Mux(cmdMode === modeSpan, params.channelWidth.U, cmd.scale.stride)
  io.busReq.bits.swizzle := 0.U
  io.busReq.bits.portMask := {
    if (transactionCount == 1) {
      pendingPortMasks(0)
    } else {
      pendingPortMasks(curPos)
    }
  }
  io.busReq.bits.byteMode := cmdMode === modeByte
  io.busReq.bits.dataType := cmd.dataType
  io.busReq.bits.wideK := cmd.wideK
  io.busReq.bits.zeroPad := cmd.scale.zeroPad
  io.busReq.bits.last := curPos === activeLastPos

  when(io.cmdIn.fire && io.cmdIn.bits.scale.enable) {
    zeroPads(io.cmdIn.bits.regId) := io.cmdIn.bits.scale.zeroPad
    regModes(io.cmdIn.bits.regId) := inMode
    regBaseOffsets(io.cmdIn.bits.regId) := inBaseOffset
    regStrides(io.cmdIn.bits.regId) := inScale.stride
    for (lane <- 0 until lanes) {
      val laneAddr = inScale.addr + inScale.stride * lane.U
      regLaneTags(io.cmdIn.bits.regId)(lane) := alignDown(laneAddr)
    }
  }

  val regs = RegInit(VecInit(Seq.fill(regCount)(VecInit(Seq.fill(lanes)(0.S(9.W))))))
  val readData = RegInit(VecInit(Seq.fill(lanes)(0.S(9.W))))
  when(io.re) {
    readData := regs(io.regId)
  }
  io.data := readData

  for (lane <- 0 until lanes) {
    val laneAddr = inScale.addr + inScale.stride * lane.U
    val laneTag = alignDown(laneAddr)
    val laneCacheIdx = cacheIndex(laneTag)
    val laneOffset = byteOffset(laneAddr)
    val laneValid = lanePadValid(inScale.zeroPad, lane)
    val cacheHit = cacheValid(laneCacheIdx) && cacheTags(laneCacheIdx) === laneTag
    when(io.cmdIn.fire && io.cmdIn.bits.scale.enable && inBeatCacheMode) {
      when(!laneValid) {
        regs(io.cmdIn.bits.regId)(lane) := 0.S(9.W)
      }.elsewhen(cacheHit) {
        regs(io.cmdIn.bits.regId)(lane) := scaleFromByte(selectByte(cacheData(laneCacheIdx), laneOffset))
      }
    }
  }

  for (pos <- 0 until transactionCount) {
    for (c <- 0 until params.busChannel) {
      val lane = pos * params.busChannel + c
      if (lane < lanes) {
        val resp = io.busResp(c)
        val mode = regModes(resp.regId)
        val pad = zeroPads(resp.regId)
        val laneValid = if (lane < params.cM) {
          pad.wiValidMask(lane)
        } else {
          true.B
        }
        val scaleByte = scaleFromByte(resp.data(0))
        when(resp.valid && mode === modeByte && resp.position === pos.U) {
          regs(resp.regId)(lane) := Mux(pad.hiValid && laneValid, scaleByte, 0.S(9.W))
        }

        val cacheByte = selectByte(resp.data, regBaseOffsets(resp.regId))
        when(resp.valid && mode === modeBeatCache && resp.position === pos.U) {
          val respCacheIdx = cacheIndex(regLaneTags(resp.regId)(lane))
          cacheValid(respCacheIdx) := true.B
          cacheTags(respCacheIdx) := regLaneTags(resp.regId)(lane)
          cacheData(respCacheIdx) := resp.data
          regs(resp.regId)(lane) := Mux(pad.hiValid && laneValid,
            scaleFromByte(cacheByte), 0.S(9.W))
        }
      }
    }
  }

  for (lane <- 0 until lanes) {
    for (c <- 0 until params.busChannel) {
      val resp = io.busResp(c)
      val mode = regModes(resp.regId)
      val pad = zeroPads(resp.regId)
      val laneValid = lanePadValid(pad, lane)
      val byteIndex = regBaseOffsets(resp.regId) +& (regStrides(resp.regId) * lane.U)
      val vectorPos = Wire(UInt(log2ScaleTransactionCount.W))
      vectorPos := byteIndex / vectorSpanBytes.U
      val vectorChannel = (byteIndex / params.channelWidth.U) % params.busChannel.U
      val vectorOffset = byteOffset(byteIndex)
      when(resp.valid && mode === modeSpan &&
        resp.position === vectorPos && vectorChannel === c.U) {
        regs(resp.regId)(lane) := Mux(pad.hiValid && laneValid,
          scaleFromByte(selectByte(resp.data, vectorOffset)), 0.S(9.W))
      }
    }
  }

  when(io.flush) {
    cacheValid := VecInit(Seq.fill(cacheEntryCount)(false.B))
  }
}

object MatScaleRegisters extends App {
  ChiselStage.emitSystemVerilog(
    new MatScaleRegisters(MatParams(
      sM = 2, sN = 2, sK = 16
    ), 5, 8),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/MatScaleRegisters"
    )
  )
}
