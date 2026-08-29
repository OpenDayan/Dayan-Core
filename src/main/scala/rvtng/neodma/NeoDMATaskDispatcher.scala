package rvtng.neodma

import chisel3._
import chisel3.util._
import rvtng.neouram.{URAMAccessChecker, URAMChannelParms, URAMIf}
import rvtng.top.TensorInst
import rvtng.utils.URAMRange

class NeoDMATaskDispatcher(params: NeoDMAParams) extends Module {
  private val tablePortCount = 1
  private val tablePortBytes = 32
  private val tablePointersPerRead = tablePortBytes / 8
  private val tableIndexBits = 25
  private val tableChannelParams = URAMChannelParms(
    portCount = tablePortCount,
    portBytes = tablePortBytes,
    uramParams = params.uramParams,
    readable = true,
    writeable = false,
    idWidth = params.log2MaxOutStanding,
    fifoSize = 4,
    earlyDeallocate = true
  )

  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val control = IO(Input(new NeoDMAControl))
  val uramRange = IO(Input(new URAMRange))
  val taskOut = IO(Decoupled(new NeoDMATask(params)))
  val uram = IO(new URAMIf(tableChannelParams))

  private val uramChecker = Module(new URAMAccessChecker(
    tableChannelParams,
    "neodma_uram_table"
  ))
  uram <> uramChecker.io.out
  private val checkedUram = uramChecker.io.in

  private class DispatchCommand extends Bundle {
    val control = new NeoDMATaskControl
    val uramRange = new URAMRange
    val tableSize = UInt(24.W)
    val tableStride = UInt(28.W)
    val src = UInt(params.addressBits.W)
    val dst = UInt(params.addressBits.W)
    val srcIsDram = Bool()
    val dstIsDram = Bool()
    val gatherTable = Bool()
    val scatterTable = Bool()
  }

  // 指令握手时保存控制快照；队头在全部表项展开前保持稳定。
  private val commandQueue = Module(new Queue(new DispatchCommand, 2, false, false)).io
  commandQueue.enq.valid := instReq.valid
  instReq.ready := commandQueue.enq.ready
  commandQueue.enq.bits.control.elements.foreach { case (name, field) =>
    field := control.elements(name)
  }
  commandQueue.enq.bits.uramRange := uramRange
  commandQueue.enq.bits.tableSize := control.tableSize
  commandQueue.enq.bits.tableStride := control.tableStride
  commandQueue.enq.bits.src := instReq.bits.rs1Data
  commandQueue.enq.bits.dst := instReq.bits.rdData
  commandQueue.enq.bits.srcIsDram := instReq.bits.instWord(13)
  commandQueue.enq.bits.dstIsDram := instReq.bits.instWord(12)
  commandQueue.enq.bits.gatherTable := instReq.bits.instWord(23)
  commandQueue.enq.bits.scatterTable := instReq.bits.instWord(14)

  when(instReq.fire) {
    when(instReq.bits.instWord(23)) {
      assert(instReq.bits.rs1Data(4, 0) === 0.U)
    }
    when(instReq.bits.instWord(14)) {
      assert(instReq.bits.rdData(4, 0) === 0.U)
    }
  }

  private val command = commandQueue.deq
  private val gatherTable = command.valid && command.bits.gatherTable
  private val scatterTable = command.valid && command.bits.scatterTable
  private val usesTable = gatherTable || scatterTable

  // 单 Port 返回通过 ID 路由到两个 Packet Queue，再分别串行写入八字节指针队列。
  private val gatherPointers = Module(new Queue(UInt(64.W), 8, pipe = true, flow = false)).io
  private val scatterPointers = Module(new Queue(UInt(64.W), 8, pipe = true, flow = false)).io
  private val gatherPackets = Module(
    new Queue(UInt((tablePortBytes * 8).W), 2, pipe = true, flow = false)
  ).io
  private val scatterPackets = Module(
    new Queue(UInt((tablePortBytes * 8).W), 2, pipe = true, flow = false)
  ).io
  uramChecker.io.range := command.bits.uramRange

  private val responseScatter = checkedUram.d.bits.id(0)

  gatherPackets.enq.valid := checkedUram.d.valid && !responseScatter
  gatherPackets.enq.bits := checkedUram.d.bits.data.get(0)
  scatterPackets.enq.valid := checkedUram.d.valid && responseScatter
  scatterPackets.enq.bits := checkedUram.d.bits.data.get(0)
  checkedUram.d.ready := Mux(responseScatter, scatterPackets.enq.ready, gatherPackets.enq.ready)

  when(checkedUram.d.valid) {
    assert(command.valid && usesTable)
    assert(Mux(responseScatter, scatterTable, gatherTable))
  }

  private val gatherUnpackElement = RegInit(0.U(tableIndexBits.W))
  private val gatherUnpackLane = gatherUnpackElement(log2Ceil(tablePointersPerRead) - 1, 0)
  private val gatherUnpackLast = gatherUnpackElement === Cat(0.U(1.W), command.bits.tableSize)
  private val gatherPacketLast = gatherUnpackLane === (tablePointersPerRead - 1).U || gatherUnpackLast
  private val gatherPacket = gatherPackets.deq.bits.asTypeOf(Vec(tablePointersPerRead, UInt(64.W)))
  gatherPointers.enq.valid := gatherPackets.deq.valid && gatherTable
  gatherPointers.enq.bits := gatherPacket(gatherUnpackLane)
  gatherPackets.deq.ready := gatherPointers.enq.fire && gatherPacketLast
  when(gatherPointers.enq.fire) {
    gatherUnpackElement := Mux(gatherUnpackLast, 0.U, gatherUnpackElement + 1.U)
  }

  private val scatterUnpackElement = RegInit(0.U(tableIndexBits.W))
  private val scatterUnpackLane = scatterUnpackElement(log2Ceil(tablePointersPerRead) - 1, 0)
  private val scatterUnpackLast = scatterUnpackElement === Cat(0.U(1.W), command.bits.tableSize)
  private val scatterPacketLast = scatterUnpackLane === (tablePointersPerRead - 1).U || scatterUnpackLast
  private val scatterPacket = scatterPackets.deq.bits.asTypeOf(Vec(tablePointersPerRead, UInt(64.W)))
  scatterPointers.enq.valid := scatterPackets.deq.valid && scatterTable
  scatterPointers.enq.bits := scatterPacket(scatterUnpackLane)
  scatterPackets.deq.ready := scatterPointers.enq.fire && scatterPacketLast
  when(scatterPointers.enq.fire) {
    scatterUnpackElement := Mux(scatterUnpackLast, 0.U, scatterUnpackElement + 1.U)
  }

  // 两侧均启用时按 gather、scatter 交替发射；响应侧通过 ID 独立解包。
  private val requestElement = RegInit(0.U(tableIndexBits.W))
  private val requestScatter = RegInit(false.B)
  private val requestRemaining = requestElement <= Cat(0.U(1.W), command.bits.tableSize)
  private val selectedScatter = Mux(gatherTable && scatterTable, requestScatter, scatterTable)
  private val requestPacketId = (requestElement >> log2Ceil(tablePointersPerRead))(
    params.log2MaxOutStanding - 2,
    0
  )
  checkedUram.a.valid := command.valid && usesTable && requestRemaining
  checkedUram.a.bits.id := Cat(requestPacketId, selectedScatter)
  checkedUram.a.bits.port(0).valid := usesTable
  checkedUram.a.bits.port(0).bits.address := Mux(selectedScatter, command.bits.dst, command.bits.src) +
    (requestElement << 3)
  checkedUram.a.bits.port(0).bits.byteEnable := Fill(tablePortBytes, 1.U)
  when(checkedUram.a.fire) {
    when(gatherTable && scatterTable && !requestScatter) {
      requestScatter := true.B
    }.otherwise {
      requestScatter := false.B
      requestElement := requestElement + tablePointersPerRead.U
    }
  }

  private val taskQueue = Module(new Queue(new NeoDMATask(params), 2, false, false)).io
  private val iteration = RegInit(0.U(24.W))
  private val lastIteration = iteration === command.bits.tableSize
  private val gatherReady = !gatherTable || gatherPointers.deq.valid
  private val scatterReady = !scatterTable || scatterPointers.deq.valid

  // Keep the next direct addresses in registers instead of rebuilding
  // base + iteration * stride on every task. The first task uses the command
  // bases directly; each committed task prepares the following addresses.
  private val directSrc = Reg(UInt(params.addressBits.W))
  private val directDst = Reg(UInt(params.addressBits.W))
  private val directSrcAddress = Mux(iteration === 0.U, command.bits.src, directSrc)
  private val directDstAddress = Mux(iteration === 0.U, command.bits.dst, directDst)

  taskQueue.enq.valid := command.valid && gatherReady && scatterReady
  taskQueue.enq.bits.src := Mux(
    gatherTable,
    gatherPointers.deq.bits(params.addressBits - 1, 0),
    directSrcAddress
  )
  taskQueue.enq.bits.dst := Mux(
    scatterTable,
    scatterPointers.deq.bits(params.addressBits - 1, 0),
    directDstAddress
  )
  taskQueue.enq.bits.srcIsDram := command.bits.srcIsDram
  taskQueue.enq.bits.dstIsDram := command.bits.dstIsDram
  taskQueue.enq.bits.notifyCompletion := lastIteration
  taskQueue.enq.bits.control := command.bits.control
  taskQueue.enq.bits.uramRange := command.bits.uramRange

  gatherPointers.deq.ready := taskQueue.enq.fire && gatherTable
  scatterPointers.deq.ready := taskQueue.enq.fire && scatterTable
  command.ready := taskQueue.enq.fire && lastIteration

  when(taskQueue.enq.fire) {
    iteration := Mux(lastIteration, 0.U, iteration + 1.U)
    when(!lastIteration) {
      directSrc := directSrcAddress + command.bits.tableStride
      directDst := directDstAddress + command.bits.tableStride
    }
  }
  when(command.fire) {
    requestElement := 0.U
    requestScatter := false.B
    gatherUnpackElement := 0.U
    scatterUnpackElement := 0.U
    assert(!gatherPackets.deq.valid && !scatterPackets.deq.valid)
  }

  taskOut <> taskQueue.deq
}
