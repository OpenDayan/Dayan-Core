package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import xs.utils.sram.SRAMTemplate
import xs.utils.mbist.MbistPipeline

// 这个模块是 Tile Register 的实现，注意， Tile Register 的数据是单周期读出的 SRAM 组织。
// 接口包含：
//  - 用于控制的指令接口 + 简化 URAM 接口
//  - 用于运算器读出的读接口（RegID + 单周期后返回查询结果）
class MatTileRegisters(
  params: MatParams,
  log2CountXTile: Int,
  dataWidth: Int,
  enableLaneMask: Boolean = true,
  blockRows: Int = 0
) extends Module {
  require(dataWidth % params.cK == 0,
    "MatTileRegisters dataWidth must be an integer number of K groups.")
  private val logicalRows = dataWidth / params.cK
  require(blockRows >= 0,
    "MatTileRegisters blockRows must be zero (legacy no-skew) or positive.")
  require(blockRows == 0 || blockRows <= logicalRows,
    "MatTileRegisters blockRows cannot exceed the number of logical rows.")
  // blockRows == 0 preserves the legacy behavior: every SRAM bank samples the
  // same read request.  A positive value spatially staggers groups of rows for
  // the systolic DPArray while retaining yyb's single shared delay chain.
  private val effectiveBlockRows = if (blockRows == 0) logicalRows else blockRows
  // 计算需要进行的请求数目
  val transactionCount = (dataWidth + (params.busChannel * params.channelWidth) - 1) / (params.busChannel * params.channelWidth)
  val maxTransactionCount = transactionCount * 2
  val log2TransactionCount = log2Ceil(maxTransactionCount)
  val regCount = 1 << log2CountXTile
  val io = IO(new Bundle {
    // 读取命令执行接口
    val cmdIn = Flipped(Decoupled(new DPALoadCmd(params, log2CountXTile)))
    // URAM 或者其它总线接口
    val busReq = Decoupled(new MatTileReadReq(params, log2CountXTile, log2TransactionCount))
    val busResp = Input(Vec(params.busChannel,
      new MatInnerTileChannelReadResp(params, log2CountXTile, log2TransactionCount)))
    // 读取接口，单周期返回结果
    val re = Input(Bool())
    val regId = Input(UInt(log2CountXTile.W))
    val data = Output(Vec(dataWidth, UInt(8.W)))
    val wideData = Output(Vec(dataWidth * 2, UInt(8.W)))
    val ack = Output(Bool())
    val ackRegId = Output(UInt(log2CountXTile.W))
  })

  // 当前正在处理任务的信号
  val valid = RegInit(0.B)
  // 下一拍开始可以接受新请求
  val finish = Wire(Bool())
  io.cmdIn.ready := finish | !valid
  val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)

  // 当前正在进行的 transaction id
  val curPos = Reg(UInt(log2TransactionCount.W))
  val activeLastPos = Mux(cmd.wideK, (maxTransactionCount - 1).U, (transactionCount - 1).U)
  finish := (curPos === activeLastPos) & io.busReq.fire

  // Valid 维护
  when(io.cmdIn.fire) {
    valid := 1.B
  }.elsewhen(finish) {
    valid := 0.B
  }

  when(io.cmdIn.fire) {
    curPos := 0.U
  }.elsewhen(io.busReq.fire) {
    curPos := curPos + 1.U
  }

  // 输入命令转 busReq
  // 注意，一条输入命令可能对应若干 busReq
  io.busReq.valid := valid
  io.busReq.bits.regId := cmd.regId
  val reqBasePos = Mux(cmd.wideK, curPos >> 1, curPos)
  val reqGroupOffset = Mux(cmd.wideK && curPos(0), params.channelWidth.U(params.addrWidth.W), 0.U(params.addrWidth.W))
  val allPorts = Fill(params.busChannel, 1.U(1.W))
  if (enableLaneMask) {
    // cmd.addr is the modulo-affine address of physical lane zero. Preserve
    // physical lane numbers in portMask and advance it by each chunk's physical
    // lane base. MatMemLoadTaskIssue's `base + port * stride` then lands on the
    // real spatial coordinate without selecting one of cM complete addresses.
    val fullLaneMask = Mux(cmd.zeroPad.hiValid,
      cmd.zeroPad.wiValidMask, 0.U(params.cM.W))
    val tileHasData = fullLaneMask.orR
    val firstValidLane =
      if (params.cM == 1) 0.U else Mux(tileHasData,
        PriorityEncoder(fullLaneMask), 0.U)
    val chunkShift = reqBasePos * params.busChannel.U
    val chunkMask = Wire(UInt(params.busChannel.W))
    val paddedLaneMask = fullLaneMask.pad(transactionCount * params.busChannel)
    chunkMask := (paddedLaneMask >> chunkShift)(params.busChannel - 1, 0)
    val chunkHasData = chunkMask.orR
    val chunkLaneBase = reqBasePos * params.busChannel.U
    val maskedBase = cmd.addr + chunkLaneBase * cmd.stride + reqGroupOffset
    val validDummyBase = cmd.addr + firstValidLane * cmd.stride + reqGroupOffset

    // Even an empty chunk emits one safe, discarded read.  Keeping one
    // response per logical transaction preserves the legacy completion/ack
    // protocol while the write side deterministically clears every invalid
    // destination lane. If another chunk is valid, reuse its first valid lane
    // as the dummy; for an all-padding tile cmd.addr is already the producer's
    // safe in-footprint address.
    io.busReq.bits.addr := Mux(chunkHasData, maskedBase,
      Mux(tileHasData, validDummyBase, cmd.addr + reqGroupOffset))
    io.busReq.bits.portMask := Mux(chunkHasData, chunkMask, 1.U)

    // A normal Conv affine mapping can only create one contiguous valid
    // interval.  Catch unsupported sparse masks before they silently map data
    // to a different spatial coordinate.
    when(valid && chunkHasData) {
      val normalizedMask = chunkMask >> PriorityEncoder(chunkMask)
      chisel3.assert((normalizedMask & (normalizedMask + 1.U)) === 0.U,
        "MatTileRegisters only supports a contiguous valid-lane interval per chunk.")
    }
  } else {
    // B tiles have no spatial padding.  Keep their original, smaller address
    // path and full-port requests.
    io.busReq.bits.addr := cmd.addr + reqBasePos * cmd.stride * params.busChannel.U + reqGroupOffset
    io.busReq.bits.portMask := allPorts
  }
  io.busReq.bits.stride := cmd.stride
  io.busReq.bits.swizzle := cmd.swizzle
  io.busReq.bits.position := curPos
  io.busReq.bits.dataType := cmd.dataType
  io.busReq.bits.wideK := cmd.wideK
  io.busReq.bits.last := curPos === activeLastPos
  io.busReq.bits.zeroPad := cmd.zeroPad

  val respValid = RegNext(VecInit(io.busResp.map(_.valid)), VecInit(Seq.fill(params.busChannel)(false.B)))
  val respRegId = RegNext(VecInit(io.busResp.map(_.regId)))
  val respPosition = RegNext(VecInit(io.busResp.map(_.position)))
  val respDataType = RegNext(VecInit(io.busResp.map(_.dataType)))
  val respWideK = RegNext(VecInit(io.busResp.map(_.wideK)))
  val respZeroPad = RegNext(VecInit(io.busResp.map(_.zeroPad)))
  val respLast = RegNext(VecInit(io.busResp.map(_.last)))
  val respData = RegNext(VecInit(io.busResp.map(_.data)))
  val respAny = respValid.asUInt.orR
  // A masked URAM transaction still returns all of its active ports together.
  // Select its sideband once so clearing an inactive destination never relies
  // on don't-care metadata carried by an invalid response channel.
  val respTxnRegId = PriorityMux(respValid.zip(respRegId).map {
    case (v, value) => v -> value
  })
  val respTxnPosition = PriorityMux(respValid.zip(respPosition).map {
    case (v, value) => v -> value
  })
  val respTxnDataType = PriorityMux(respValid.zip(respDataType).map {
    case (v, value) => v -> value
  })
  val respTxnWideK = PriorityMux(respValid.zip(respWideK).map {
    case (v, value) => v -> value
  })
  val respTxnZeroPad = PriorityMux(respValid.zip(respZeroPad).map {
    case (v, value) => v -> value
  })

  val writeLast = Wire(Vec(params.busChannel, Bool()))
  for(c <- 0 until params.busChannel) {
    writeLast(c) := respValid(c) && respLast(c)
  }
  val writeLastAny = writeLast.asUInt.orR
  val writeLastRegId = PriorityMux(writeLast.zip(respRegId).map {
    case (valid, regId) => valid -> regId
  })
  io.ack := RegNext(writeLastAny, false.B)
  io.ackRegId := RegEnable(writeLastRegId, 0.U(log2CountXTile.W), writeLastAny)
  when(PopCount(writeLast) > 1.U) {
    for (channel <- 1 until params.busChannel) {
      when(writeLast(channel)) {
        chisel3.assert(respRegId(channel) === writeLastRegId,
          "MatTileRegisters last responses in one cycle must belong to one regId.")
      }
    }
  }

  // zeroPad all-valid 对原 GEMM/B-tile 无影响。
  val zeroChannel = 0.U.asTypeOf(Vec(params.channelWidth, UInt(8.W)))

  // A bus response channel represents one logical row group. Preprocess it once
  // here, then let the physical SRAM-position loop below only select which half
  // of the 64B internal payload should be written.
  val paddedRespData = Wire(Vec(params.busChannel, Vec(params.channelWidth, UInt(8.W))))
  val processedRespData = Wire(Vec(params.busChannel, Vec(2, Vec(params.channelWidth, UInt(8.W)))))
  val logicalLaneSlots = transactionCount * params.busChannel
  for(c <- 0 until params.busChannel) {
    val pad = if (enableLaneMask) respTxnZeroPad else respZeroPad(c)
    val position = if (enableLaneMask) respTxnPosition else respPosition(c)
    val wideK = if (enableLaneMask) respTxnWideK else respWideK(c)
    val dataType = if (enableLaneMask) respTxnDataType else respDataType(c)
    val zeroPadActive = !(pad.hiValid && pad.wiValidMask.andR)
    val rowGroup = Mux(wideK, position >> 1, position)
    val laneIdx = rowGroup * params.busChannel.U + c.U
    val laneValidTable = VecInit((0 until transactionCount * params.busChannel).map { idx =>
      if (idx < params.cM) pad.wiValidMask(idx) else true.B
    })
    val laneValid =
      if (logicalLaneSlots == 1) laneValidTable(0)
      else laneValidTable(laneIdx(log2Ceil(logicalLaneSlots) - 1, 0))

    paddedRespData(c) := Mux(
      zeroPadActive,
      Mux(pad.hiValid && laneValid && respValid(c), respData(c), zeroChannel),
      Mux(respValid(c), respData(c), zeroChannel)
    )

    if (params.channelWidth == 32) {
      val packedBytes = MatOperandPacker.packStorageBytes(paddedRespData(c), dataType)
      for (k <- 0 until params.channelWidth) {
        processedRespData(c)(0)(k) := packedBytes(k)
        processedRespData(c)(1)(k) := packedBytes(params.channelWidth + k)
      }
    } else {
      processedRespData(c)(0) := paddedRespData(c)
      processedRespData(c)(1) := zeroChannel
    }
  }

  val maxReadDelay = (logicalRows - 1) / effectiveBlockRows
  val readValidByDelay = Wire(Vec(maxReadDelay + 1, Bool()))
  val readRegIdByDelay = Wire(Vec(maxReadDelay + 1, UInt(log2CountXTile.W)))
  readValidByDelay(0) := io.re
  readRegIdByDelay(0) := io.regId
  for(delay <- 1 to maxReadDelay) {
    readValidByDelay(delay) := RegNext(readValidByDelay(delay - 1), false.B)
    readRegIdByDelay(delay) := RegNext(readRegIdByDelay(delay - 1), 0.U)
  }

  // A slot cannot start being refilled until every spatially delayed SRAM read
  // has sampled its old contents. MatExec delays the producer release by this
  // same window; keep the lifetime contract executable at the storage boundary.
  if (blockRows > 0) {
    when(io.cmdIn.fire) {
      for (delay <- 0 to maxReadDelay) {
        when(readValidByDelay(delay)) {
          chisel3.assert(io.cmdIn.bits.regId =/= readRegIdByDelay(delay),
            "MatTileRegisters cannot refill a slot with an in-flight delayed read.")
        }
      }
    }
  }

  // 内部存储器结构: 1R1W
  val rawData = Wire(Vec(maxTransactionCount, Vec(params.busChannel, Vec(params.channelWidth, UInt(8.W)))))
  for(pos <- 0 until maxTransactionCount) {
    for(c <- 0 until params.busChannel) {
      val storage = Module(new SRAMTemplate(
        gen = Vec(params.channelWidth, UInt(8.W)),
        set = regCount,
        way = 1,
        singlePort = false,
        holdRead = true,
        bypassWrite = true,
        hasMbist = true
      ))

      val logicalRow = (pos / 2) * params.busChannel + c
      val rowInRange = logicalRow < logicalRows
      val readDelay = if (rowInRange) logicalRow / effectiveBlockRows else 0
      storage.io.r.req.valid := (if (rowInRange) readValidByDelay(readDelay) else false.B)
      storage.io.r.req.bits(readRegIdByDelay(readDelay))
      rawData(pos)(c) := storage.io.r.resp.data(0)

      val responseRegId = if (enableLaneMask) respTxnRegId else respRegId(c)
      val responsePosition = if (enableLaneMask) respTxnPosition else respPosition(c)
      val responseWideK = if (enableLaneMask) respTxnWideK else respWideK(c)
      val wideStoragePos = responsePosition
      val nonWideStoragePos = Wire(UInt(log2TransactionCount.W))
      nonWideStoragePos := (responsePosition << 1) | (pos & 1).U
      val storagePos = Mux(responseWideK, wideStoragePos, nonWideStoragePos)
      val writeData = Mux(responseWideK, paddedRespData(c),
        if (pos % 2 == 0) processedRespData(c)(0) else processedRespData(c)(1))

      val bankWriteValid =
        (if (enableLaneMask) respAny else respValid(c)) && storagePos === pos.U
      storage.io.w.req.valid := bankWriteValid
      storage.io.w.req.bits(writeData, responseRegId, 1.U)

    }
  }
  // MbistPipeline.PlaceMbistPipeline(1, "TileRegFile", true)

  // Logical read views follow the Tile Register spec:
  //   data(row)     = group0 K bytes
  //   wideData(row) = group0 K bytes followed by group1 K bytes
  // The SRAM is physically organized by bus position/channel, so the conversion
  // here is only a storage-layout projection, not a datatype lane remap.
  val logicalData = Wire(Vec(logicalRows, Vec(params.cK, UInt(8.W))))
  val logicalWideData = Wire(Vec(logicalRows, Vec(params.cK * 2, UInt(8.W))))
  for(row <- 0 until logicalRows) {
    val basePos = (row / params.busChannel) * 2
    val channel = row % params.busChannel
    for(k <- 0 until params.cK) {
      logicalData(row)(k) := rawData(basePos)(channel)(k)
      logicalWideData(row)(k) := rawData(basePos)(channel)(k)
      logicalWideData(row)(params.cK + k) := rawData(basePos + 1)(channel)(k)
    }
  }
  io.data := logicalData.asTypeOf(io.data.cloneType)
  io.wideData := logicalWideData.asTypeOf(io.wideData.cloneType)
}

object MatTileRegisters extends App {
  ChiselStage.emitSystemVerilog(
    new MatTileRegisters(MatParams(
      sM = 2, sN = 2, sK = 16
    ), 5, 32),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/MatTileRegisters"
    )
  )
}
