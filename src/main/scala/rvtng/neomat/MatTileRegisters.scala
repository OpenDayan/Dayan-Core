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
  matParams: MatTaskConfig,
  operandParams: MatOperandParams,
  enableLaneMask: Boolean = true,
  operandB: Boolean = false
) extends Module {
  require(operandParams.portBytes == matParams.cK && operandParams.portBytes == matParams.channelWidth,
    "Tile storage requires one complete K group per payload port.")
  private val payloadPorts = operandParams.portCount
  private val logicalRows = operandParams.lanes
  private val dataWidth = operandParams.tileBytes
  private val log2CountXTile = operandParams.slotIdWidth
  val transactionCount = operandParams.baseTransactionCount
  val maxTransactionCount = operandParams.maxTransactionCount
  val log2TransactionCount = operandParams.positionWidth
  val regCount = operandParams.slotCount
  val io = IO(new Bundle {
    // 读取命令执行接口
    val cmdIn = Flipped(Decoupled(new DPALoadCmd(matParams, log2CountXTile)))
    // URAM 或者其它总线接口
    val busReq = Decoupled(new MatTileReadReq(
      matParams, operandParams))
    val busResp = Flipped(Decoupled(
      new MatTileReadResp(matParams, operandParams)))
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
  private def selectedOperand(dataType: UInt): UInt =
    if (operandB) NeoMatDataType.bType(dataType) else NeoMatDataType.aType(dataType)
  val cmdDoubleRead = cmd.wideK ||
    NeoMatDataType.needsDoubleStorageRead(selectedOperand(cmd.dataType))

  // 当前正在进行的 transaction id
  val curPos = Reg(UInt(log2TransactionCount.W))
  val activeLastPos = Mux(cmdDoubleRead,
    (maxTransactionCount - 1).U, (transactionCount - 1).U)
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
  io.busReq.bits.info.regId := cmd.regId
  val reqBasePos = Mux(cmdDoubleRead, curPos >> 1, curPos)
  val reqGroupOffset = Mux(cmdDoubleRead && curPos(0),
    matParams.channelWidth.U(matParams.addrWidth.W), 0.U(matParams.addrWidth.W))
  val allPorts = Fill(payloadPorts, 1.U(1.W))
  if (enableLaneMask) {
    // cmd.addr is the modulo-affine address of physical lane zero. Preserve
    // physical lane numbers in portMask and advance it by each chunk's physical
    // lane base. MatTileReadTaskIssue's `base + port * stride` then lands on the
    // real spatial coordinate without selecting one of cM complete addresses.
    val fullLaneMask = Mux(cmd.zeroPad.hiValid,
      cmd.zeroPad.wiValidMask, 0.U(matParams.cM.W))
    val tileHasData = fullLaneMask.orR
    val firstValidLane =
      if (matParams.cM == 1) 0.U else Mux(tileHasData,
        PriorityEncoder(fullLaneMask), 0.U)
    val chunkShift = reqBasePos * payloadPorts.U
    val chunkMask = Wire(UInt(payloadPorts.W))
    val paddedLaneMask = fullLaneMask.pad(transactionCount * payloadPorts)
    chunkMask := (paddedLaneMask >> chunkShift)(payloadPorts - 1, 0)
    val chunkHasData = chunkMask.orR
    val chunkLaneBase = reqBasePos * payloadPorts.U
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
    io.busReq.bits.info.portMask := Mux(chunkHasData, chunkMask, 1.U)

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
    io.busReq.bits.addr := cmd.addr + reqBasePos * cmd.stride * payloadPorts.U + reqGroupOffset
    io.busReq.bits.info.portMask := allPorts
  }
  io.busReq.bits.stride := cmd.stride
  io.busReq.bits.swizzle := cmd.swizzle
  io.busReq.bits.uramRange := cmd.uramRange
  io.busReq.bits.info.position := curPos
  io.busReq.bits.info.dataType := cmd.dataType
  io.busReq.bits.info.wideK := cmd.wideK
  io.busReq.bits.info.last := curPos === activeLastPos
  io.busReq.bits.info.zeroPad := cmd.zeroPad

  io.busResp.ready := true.B
  val respValid = RegNext(io.busResp.fire, false.B)
  val resp = RegEnable(io.busResp.bits, io.busResp.fire)
  val respPortMask = resp.info.portMask
  val respRegId = resp.info.regId
  val respPosition = resp.info.position
  val respDataType = resp.info.dataType
  val respWideK = resp.info.wideK
  val respDoubleStorageRead =
    NeoMatDataType.needsDoubleStorageRead(selectedOperand(respDataType))
  val respDoubleRead = respWideK || respDoubleStorageRead
  val respZeroPad = resp.info.zeroPad
  val respData = resp.data

  val writeLast = respValid && resp.info.last
  io.ack := RegNext(writeLast, false.B)
  io.ackRegId := RegEnable(respRegId, 0.U(log2CountXTile.W), writeLast)

  // zeroPad all-valid 对原 GEMM/B-tile 无影响。
  val zeroChannel = 0.U.asTypeOf(Vec(matParams.channelWidth, UInt(8.W)))

  // A bus response channel represents one logical row group. Preprocess it once
  // here, then let the physical SRAM-position loop below only select which half
  // of the 64B internal payload should be written.
  val paddedRespData = Wire(Vec(payloadPorts, Vec(matParams.channelWidth, UInt(8.W))))
  val processedRespData = Wire(Vec(payloadPorts, Vec(2, Vec(matParams.channelWidth, UInt(8.W)))))
  val logicalLaneSlots = transactionCount * payloadPorts
  for(c <- 0 until payloadPorts) {
    val pad = respZeroPad
    val position = respPosition
    val dataType = respDataType
    val zeroPadActive = !(pad.hiValid && pad.wiValidMask.andR)
    val rowGroup = Mux(respDoubleRead, position >> 1, position)
    val laneIdx = rowGroup * payloadPorts.U + c.U
    val laneValidTable = VecInit((0 until transactionCount * payloadPorts).map { idx =>
      if (idx < matParams.cM) pad.wiValidMask(idx) else true.B
    })
    val laneValid =
      if (logicalLaneSlots == 1) laneValidTable(0)
      else laneValidTable(laneIdx(log2Ceil(logicalLaneSlots) - 1, 0))

    paddedRespData(c) := Mux(
      zeroPadActive,
      Mux(pad.hiValid && laneValid && respPortMask(c), respData(c), zeroChannel),
      Mux(respPortMask(c), respData(c), zeroChannel)
    )

    if (matParams.channelWidth == 32) {
      val packedBytes = MatOperandPacker.packStorageBytes(
        paddedRespData(c), dataType, operandB)
      for (k <- 0 until matParams.channelWidth) {
        processedRespData(c)(0)(k) := packedBytes(k)
        processedRespData(c)(1)(k) := packedBytes(matParams.channelWidth + k)
      }
    } else {
      processedRespData(c)(0) := paddedRespData(c)
      processedRespData(c)(1) := zeroChannel
    }
  }

  // 内部存储器结构: 1R1W
  val rawData = Wire(Vec(maxTransactionCount, Vec(payloadPorts, Vec(matParams.channelWidth, UInt(8.W)))))
  for(pos <- 0 until maxTransactionCount) {
    for(c <- 0 until payloadPorts) {
      val storage = Module(new SRAMTemplate(
        gen = Vec(matParams.channelWidth, UInt(8.W)),
        set = regCount,
        way = 1,
        singlePort = false,
        holdRead = true,
        bypassWrite = true,
        hasMbist = true
      ))

      storage.io.r.req.valid := io.re
      storage.io.r.req.bits(io.regId)
      rawData(pos)(c) := storage.io.r.resp.data(0)

      val wideStoragePos = respPosition
      val nonWideStoragePos = Wire(UInt(log2TransactionCount.W))
      nonWideStoragePos := (respPosition << 1) | (pos & 1).U
      val storagePos = Mux(respDoubleRead, wideStoragePos, nonWideStoragePos)
      val packedHalf = if (pos % 2 == 0) processedRespData(c)(0)
        else processedRespData(c)(1)
      val writeData = Mux(respWideK, paddedRespData(c),
        Mux(respDoubleStorageRead, processedRespData(c)(0), packedHalf))

      val bankWriteValid =
        respValid && (if (enableLaneMask) true.B else respPortMask(c)) &&
          storagePos === pos.U
      storage.io.w.req.valid := bankWriteValid
      storage.io.w.req.bits(writeData, respRegId, 1.U)
    }
  }
  // MbistPipeline.PlaceMbistPipeline(1, "TileRegFile", true)

  // Logical read views follow the Tile Register spec:
  //   data(row)     = group0 K bytes
  //   wideData(row) = group0 K bytes followed by group1 K bytes
  // The SRAM is physically organized by bus position/channel, so the conversion
  // here is only a storage-layout projection, not a datatype lane remap.
  val logicalData = Wire(Vec(logicalRows, Vec(matParams.cK, UInt(8.W))))
  val logicalWideData = Wire(Vec(logicalRows, Vec(matParams.cK * 2, UInt(8.W))))
  for(row <- 0 until logicalRows) {
    val basePos = (row / payloadPorts) * 2
    val channel = row % payloadPorts
    for(k <- 0 until matParams.cK) {
      logicalData(row)(k) := rawData(basePos)(channel)(k)
      logicalWideData(row)(k) := rawData(basePos)(channel)(k)
      logicalWideData(row)(matParams.cK + k) := rawData(basePos + 1)(channel)(k)
    }
  }
  io.data := logicalData.asTypeOf(io.data.cloneType)
  io.wideData := logicalWideData.asTypeOf(io.wideData.cloneType)
}

object MatTileRegisters extends App {
  private val matParams = MatParams()
  ChiselStage.emitSystemVerilog(
    new MatTileRegisters(matParams, matParams.a),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/MatTileRegisters"
    )
  )
}
