package rvtng.neomat

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import xs.utils.sram.SRAMTemplate

private object MatTileRegistersSramSuffix {
  private var nextId = 0
  def alloc(): Int = synchronized {
    val id = nextId
    nextId += 1
    id
  }
}

// 这个模块是 Tile Register 的实现，注意， Tile Register 的数据是单周期读出的 SRAM 组织。
// 接口包含：
//  - 用于控制的指令接口 + 简化 URAM 接口
//  - 用于运算器读出的读接口（RegID + 单周期后返回查询结果）
class MatTileRegisters(params: MatParams, log2CountXTile: Int, dataWidth: Int) extends Module {
  require(params.channelWidth == params.cK,
    "MatTileRegisters logical row view expects one K group per bus channel.")
  require(dataWidth % params.cK == 0,
    "MatTileRegisters dataWidth must be an integer number of K groups.")
  private val sramSuffixId = MatTileRegistersSramSuffix.alloc()
  private val logicalRows = dataWidth / params.cK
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
  // TODO: Make sure the multiplier here compiled to Mux.
  io.busReq.bits.addr := cmd.addr + reqBasePos * cmd.stride * params.busChannel.U + reqGroupOffset
  io.busReq.bits.stride := cmd.stride
  io.busReq.bits.swizzle := cmd.swizzle
  io.busReq.bits.position := curPos
  io.busReq.bits.last := curPos === activeLastPos
  io.busReq.bits.zeroPad := cmd.zeroPad

  val regWideK = RegInit(VecInit(Seq.fill(regCount)(false.B)))
  val regDataType = RegInit(VecInit(Seq.fill(regCount)(NeoMatDataType.bf16)))
  val zeroPads = RegInit(VecInit(Seq.fill(regCount)(0.U.asTypeOf(new ConvAZeroPadMask(params)))))
  when(io.cmdIn.fire) {
    regWideK(io.cmdIn.bits.regId) := io.cmdIn.bits.wideK
    regDataType(io.cmdIn.bits.regId) := io.cmdIn.bits.dataType
    zeroPads(io.cmdIn.bits.regId) := io.cmdIn.bits.zeroPad
  }

  val respValid = RegNext(VecInit(io.busResp.map(_.valid)), VecInit(Seq.fill(params.busChannel)(false.B)))
  val respRegId = RegNext(VecInit(io.busResp.map(_.regId)))
  val respPosition = RegNext(VecInit(io.busResp.map(_.position)))
  val respData = RegNext(VecInit(io.busResp.map(_.data)))

  val writeLast = Wire(Vec(params.busChannel, Bool()))
  for(c <- 0 until params.busChannel) {
    val respWideK = regWideK(respRegId(c))
    val lastPos = Mux(respWideK, (maxTransactionCount - 1).U, (transactionCount - 1).U)
    writeLast(c) := respValid(c) && respPosition(c) === lastPos
  }
  io.ack := RegNext(writeLast.asUInt.orR, false.B)

  // zeroPad all-valid 对原 GEMM/B-tile 无影响。
  val zeroChannel = 0.U.asTypeOf(Vec(params.channelWidth, UInt(8.W)))

  // A bus response channel represents one logical row group. Preprocess it once
  // here, then let the physical SRAM-position loop below only select which half
  // of the 64B internal payload should be written.
  val paddedRespData = Wire(Vec(params.busChannel, Vec(params.channelWidth, UInt(8.W))))
  val processedRespData = Wire(Vec(params.busChannel, Vec(2, Vec(params.channelWidth, UInt(8.W)))))
  val logicalLaneSlots = transactionCount * params.busChannel
  for(c <- 0 until params.busChannel) {
    val respWideK = regWideK(respRegId(c))
    val pad = zeroPads(respRegId(c))
    val zeroPadActive = !(pad.hiValid && pad.wiValidMask.andR)
    val rowGroup = Mux(respWideK, respPosition(c) >> 1, respPosition(c))
    val laneIdx = rowGroup * params.busChannel.U + c.U
    val laneValidTable = VecInit((0 until transactionCount * params.busChannel).map { idx =>
      if (idx < params.cM) pad.wiValidMask(idx) else true.B
    })
    val laneValid =
      if (logicalLaneSlots == 1) laneValidTable(0)
      else laneValidTable(laneIdx(log2Ceil(logicalLaneSlots) - 1, 0))

    paddedRespData(c) := Mux(
      zeroPadActive,
      Mux(pad.hiValid && laneValid, respData(c), zeroChannel),
      respData(c)
    )

    if (params.channelWidth == 32) {
      val packedBytes = MatOperandPacker.packStorageBytes(paddedRespData(c), regDataType(respRegId(c)))
      for (k <- 0 until params.channelWidth) {
        processedRespData(c)(0)(k) := packedBytes(k)
        processedRespData(c)(1)(k) := packedBytes(params.channelWidth + k)
      }
    } else {
      processedRespData(c)(0) := paddedRespData(c)
      processedRespData(c)(1) := zeroChannel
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
        suffix = s"_mtr${sramSuffixId}_p${pos}_c${c}"
      ))

      storage.io.r.req.valid := io.re
      storage.io.r.req.bits(io.regId)
      rawData(pos)(c) := storage.io.r.resp.data(0)

      val wideStoragePos = respPosition(c)
      val nonWideStoragePos = Wire(UInt(log2TransactionCount.W))
      nonWideStoragePos := (respPosition(c) << 1) | (pos & 1).U
      val storagePos = Mux(regWideK(respRegId(c)), wideStoragePos, nonWideStoragePos)
      val writeData = Mux(regWideK(respRegId(c)), paddedRespData(c),
        if (pos % 2 == 0) processedRespData(c)(0) else processedRespData(c)(1))

      storage.io.w.req.valid := respValid(c) && storagePos === pos.U
      storage.io.w.req.bits(writeData, respRegId(c), 1.U)
    }
  }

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
