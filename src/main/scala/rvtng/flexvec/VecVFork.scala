package rvtng.flexvec

import chisel3._
import chisel3.util._
import rvtng.neovec.LoopGenerator
import rvtng.utils.URAMRange

/*
* FlexVec 模块，执行向量 Fork 的单元
*
*/

class VecVForkReq(params: VecParams) extends Bundle {
    val startSlot = UInt(params.log2MaxInstCount.W)
    val instCount = UInt((params.log2MaxInstCount + 1).W)
    val cmd = new VecVForkCmd
    val csr = new FlexVecTCSR(params)
    val uramRange = new URAMRange
}

class VecVForkCoord extends Bundle {
    val d2 = UInt(24.W)
    val d3 = UInt(24.W)
    val d4 = UInt(24.W)
    val d5 = UInt(24.W)
}

class VecVForkTaskReq(params: VecParams) extends Bundle {
    val slotId = UInt(math.max(1, log2Ceil(params.maxInflightBlock)).W)
    val startSlot = UInt(params.log2MaxInstCount.W)
    val instCount = UInt((params.log2MaxInstCount + 1).W)
    val cmd = new VecVForkCmd
    val csr = new FlexVecTCSR(params)
    val uramRange = new URAMRange
    val coord = new VecVForkCoord
    // Current iterator bases after folding in the outer d2..d5 coordinates.
    // Keep these at 64 bits so address generation matches the cmodel instead
    // of wrapping at the 20-bit TCSR storage width.
    val sBase = Vec(4, UInt(64.W))
    val vBase = Vec(4, UInt(64.W))
}

class VecVForkTaskResp(params: VecParams) extends Bundle {
    val slotId = UInt(math.max(1, log2Ceil(params.maxInflightBlock)).W)
    val executedInsts = UInt(64.W)
}

/*
* VecVFork 将 Dispatch 侧的一次 vFork block 拆成若干 Vec Group task。
*
* 行为对应 cmodel 中 vec_executer_t：
*   1. 接受 VecVForkReq，并在本地最多跟踪 maxInflightBlock 个 block。
*   2. 对每个 block 按 dim2 -> dim3 -> dim4 -> dim5 的嵌套循环生成 task。
*      dim0/dim1 是 task 内部执行状态，不出现在 VFork 下游任务接口中。
*   3. taskResp 可乱序返回，但 block 只在所有 task 完成后标记 done。
*   4. commit 严格按 block 接收顺序发给 Dispatch，释放 Inst Queue 表项。
*/
class VecVFork(params: VecParams) extends Module {
    require(params.maxInflightBlock > 0, "VecVFork needs at least one tracked block")

    private val countWidth = params.log2MaxInstCount + 1
    private val inflightWidth = log2Ceil(params.maxInflightBlock + 1)
    private val slotIdxWidth = math.max(1, log2Ceil(params.maxInflightBlock))
    private val taskCountWidth = 1 + 4 * 24

    private def wrapInc(ptr: UInt): UInt = {
        if (params.maxInflightBlock == 1) {
            0.U(slotIdxWidth.W)
        } else {
            Mux(ptr === (params.maxInflightBlock - 1).U, 0.U, ptr + 1.U)
        }
    }

    val io = IO(new Bundle {
        val req = Flipped(Decoupled(new VecVForkReq(params)))
        val taskReq = Decoupled(new VecVForkTaskReq(params))
        val taskResp = Flipped(Decoupled(new VecVForkTaskResp(params)))
        val commit = Decoupled(UInt(countWidth.W))
    })

    private val blockReq = Reg(Vec(params.maxInflightBlock, new VecVForkReq(params)))
    private val blockDispatchDone = RegInit(VecInit.fill(params.maxInflightBlock)(false.B))
    private val pendingTasks = RegInit(VecInit.fill(params.maxInflightBlock)(0.U(taskCountWidth.W)))

    private val allocPtr = RegInit(0.U(slotIdxWidth.W))
    private val dispatchPtr = RegInit(0.U(slotIdxWidth.W))
    private val retirePtr = RegInit(0.U(slotIdxWidth.W))
    private val usedSlots = RegInit(0.U(inflightWidth.W))
    private val blocksToDispatch = RegInit(0.U(inflightWidth.W))

    io.req.ready := usedSlots =/= params.maxInflightBlock.U

    when(io.req.fire) {
        blockReq(allocPtr) := io.req.bits
        blockDispatchDone(allocPtr) := false.B
        pendingTasks(allocPtr) := 0.U
        allocPtr := wrapInc(allocPtr)
    }

    /*
    * 任务生成器：
    *   cmodel 的 dispatch_block 是四层 for(d5/d4/d3/d2)，这里用 LoopGenerator
    *   表达为 d2 最内层、d5 最外层。维度值本身已经是 inclusive end，
    *   与 LoopGenerator 的 "dims 为减 1 后上界" 约定一致。
    *   task 中的 s/v base 同时按 dim2..dim5 stride 预先推进，dim0/dim1
    *   stride 留给下游 Vec Group 在 task 内部继续使用。
    */
    private val dispatching = RegInit(false.B)
    private val canStartDispatch = !dispatching && blocksToDispatch =/= 0.U
    private val startDispatch = canStartDispatch
    private val dispatchReq = blockReq(dispatchPtr)

    private val iterInits =
        Seq(0.U(24.W), 0.U(24.W), 0.U(24.W), 0.U(24.W)) ++
        (0 until 4).map(i => dispatchReq.csr.s(i).base.pad(64)) ++
        (0 until 4).map(i => dispatchReq.csr.v(i).base.pad(64))

    private def iterStrides(coordStrides: Seq[UInt], strideOf: FlexVecIter => UInt): Seq[UInt] =
        coordStrides ++
        (0 until 4).map(i => strideOf(dispatchReq.csr.s(i)).pad(64)) ++
        (0 until 4).map(i => strideOf(dispatchReq.csr.v(i)).pad(64))

    val (_, taskIters, loopLast, _) = LoopGenerator(
        startDispatch,
        io.taskReq.fire,
        Seq(dispatchReq.csr.dim2, dispatchReq.csr.dim3, dispatchReq.csr.dim4, dispatchReq.csr.dim5),
        iterInits,
        Seq(
            iterStrides(Seq(1.U(24.W), 0.U(24.W), 0.U(24.W), 0.U(24.W)), _.dim2Stride),
            iterStrides(Seq(0.U(24.W), 1.U(24.W), 0.U(24.W), 0.U(24.W)), _.dim3Stride),
            iterStrides(Seq(0.U(24.W), 0.U(24.W), 1.U(24.W), 0.U(24.W)), _.dim4Stride),
            iterStrides(Seq(0.U(24.W), 0.U(24.W), 0.U(24.W), 1.U(24.W)), _.dim5Stride)
        )
    )

    io.taskReq.valid := dispatching
    io.taskReq.bits.slotId := dispatchPtr
    io.taskReq.bits.startSlot := dispatchReq.startSlot
    io.taskReq.bits.instCount := dispatchReq.instCount
    io.taskReq.bits.cmd := dispatchReq.cmd
    io.taskReq.bits.csr := dispatchReq.csr
    io.taskReq.bits.uramRange := dispatchReq.uramRange
    io.taskReq.bits.coord.d2 := taskIters(0)
    io.taskReq.bits.coord.d3 := taskIters(1)
    io.taskReq.bits.coord.d4 := taskIters(2)
    io.taskReq.bits.coord.d5 := taskIters(3)
    for (i <- 0 until 4) {
        io.taskReq.bits.csr.s(i).base := taskIters(4 + i)(params.uramAddrBits - 1, 0)
        io.taskReq.bits.csr.v(i).base := taskIters(8 + i)(params.uramAddrBits - 1, 0)
        io.taskReq.bits.sBase(i) := taskIters(4 + i)
        io.taskReq.bits.vBase(i) := taskIters(8 + i)
    }

    when(startDispatch) {
        dispatching := true.B
    }
    when(io.taskReq.fire && loopLast) {
        dispatching := false.B
        blockDispatchDone(dispatchPtr) := true.B
        dispatchPtr := wrapInc(dispatchPtr)
    }

    private val respSlotInRange =
        if (params.maxInflightBlock == 1) {
            io.taskResp.bits.slotId === 0.U
        } else if (isPow2(params.maxInflightBlock)) {
            true.B
        } else {
            io.taskResp.bits.slotId < params.maxInflightBlock.U
        }

    io.taskResp.ready := true.B
    chisel3.assert(!io.taskResp.fire || respSlotInRange)

    for (i <- 0 until params.maxInflightBlock) {
        val issueToSlot = io.taskReq.fire && dispatchPtr === i.U
        val respToSlot = io.taskResp.fire && io.taskResp.bits.slotId === i.U

        when(issueToSlot && !respToSlot) {
            pendingTasks(i) := pendingTasks(i) + 1.U
        }.elsewhen(!issueToSlot && respToSlot) {
            chisel3.assert(pendingTasks(i) =/= 0.U)
            pendingTasks(i) := pendingTasks(i) - 1.U
        }
    }

    io.commit.valid := usedSlots =/= 0.U && blockDispatchDone(retirePtr) && pendingTasks(retirePtr) === 0.U
    io.commit.bits := blockReq(retirePtr).instCount

    when(io.commit.fire) {
        retirePtr := wrapInc(retirePtr)
    }

    usedSlots := usedSlots + io.req.fire.asUInt - io.commit.fire.asUInt
    blocksToDispatch := blocksToDispatch + io.req.fire.asUInt - (io.taskReq.fire && loopLast).asUInt

}
