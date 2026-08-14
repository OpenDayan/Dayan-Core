package rvtng.flexvec

import chisel3._
import chisel3.util._
import rvtng.top.{TensorInst, TensorResp}
import rvtng.utils.{Context, RVTIntPlacer}

/*
* FlexVec 模块的 TCSR 定义
*/
class FlexVecIter(params: VecParams) extends Bundle {
    val base = UInt(params.uramAddrBits.W)
    val dim0Stride = UInt(20.W)
    val dim1Stride = UInt(20.W)
    val dim2Stride = UInt(20.W)
    val dim3Stride = UInt(20.W)
    val dim4Stride = UInt(20.W)
    val dim5Stride = UInt(20.W)
}
class FlexVecTCSR(params: VecParams) extends Bundle {
    val dim0 = UInt(24.W)
    val dim1 = UInt(24.W)
    val dim2 = UInt(24.W)
    val dim3 = UInt(24.W)
    val dim4 = UInt(24.W)
    val dim5 = UInt(24.W)
    val implDefHint = UInt(24.W)
    val s = Vec(4, new FlexVecIter(params))
    val v = Vec(4, new FlexVecIter(params))
}

object FlexVecTCSR {
    val bankCount = 4
}

class VecInst extends Bundle {
    val raw = UInt(32.W)
    val data = UInt(64.W)
    
    // 使用 def 别名解析位域
    def inst:         UInt = raw
    def op6:          UInt = raw(31, 26)
    def op5:          UInt = raw(31, 27)
    def unit:         UInt = raw(26, 23)
    def tcsr_address: UInt = raw(22, 13)
    def vb:           Bool = raw(25).asBool
    def vrs2:         UInt = raw(24, 20)
    def vrs1:         UInt = raw(19, 15)
    def tcsr_read:    Bool = raw(12)
    def vrs1_low:     UInt = raw(11, 7)
    def s2:           UInt = raw(14, 12)
    def s1:           UInt = raw(9, 7)
    def func8:        UInt = raw(14, 7)
    def subfunc3:     UInt = raw(14, 12)
    def mux_cmp_kind: UInt = raw(11, 10)
    def unary_unit:     UInt = raw(24, 20)
    def unary_subclass: UInt = raw(19, 18)
    def unary_op:       UInt = raw(17, 12)
    def shift_op:       UInt = raw(19, 17)
    def shift_amount:   UInt = raw(16, 12)
    def convert_op:     UInt = raw(17, 15)
    def convert_rm:     UInt = raw(14, 12)
}

object VecUnaryUnit {
    val Shift = "b00001".U(5.W)
    val Special = "b00010".U(5.W)
}

object VecUnarySubclass {
    val SFU = "b00".U(2.W)
    val Convert = "b01".U(2.W)
}

object VecInst {
  def apply(raw: UInt, data: UInt): VecInst = {
    val fields = Wire(new VecInst)
    fields.raw := raw
    fields.data := data
    fields
  }
}

class VecVForkCmd extends Bundle {
    val raw = UInt(41.W)
    def dynFlow: Bool = raw(40)
    def epi0End: UInt = raw(39, 32)
    def epi1End: UInt = raw(31, 24)
    def loopEnd: UInt = raw(23, 16)
    def pro1End: UInt = raw(15,  8)
    def pro0End: UInt = raw( 7,  0)
}

object VecVForkCmd {
    def apply(raw: UInt): VecVForkCmd = {
        val fields = Wire(new VecVForkCmd)
        fields.raw := raw
        fields
    }
}

/*
* FlexVec 模块顶层指令分派逻辑。
* 功能：
*   1. 内部集成 TCSR，本地立即处理 TCSR Read/Write 请求
*   2. 对于 vFork 请求，派发到专用 vFork 单元 
* 实现：
*   1. 输入寄存器队列为输入打拍
*   2. 对于队头的 CSR 指令立即执行
*   3. 对于队头的 Vec 指令，当 Inst Queue 非满时且 instQEnq ready 时立即压入 InstQ，否之阻塞等待
*   4. TCSR0 写触发 vFork，不写入 InstQ；动态模式 fork 所有未发射指令，静态模式 fork epi0End 条
*   5. TCSR1 写作为 vec sync，等待已发射 vFork block 全部提交后再释放
*/
class VecInstDispatch(params: VecParams) extends Module {
    require(params.maxInflightBlock > 0, "VecInstDispatch needs at least one inflight vFork block")
    private val countWidth = params.log2MaxInstCount + 1
    private val inflightWidth = log2Ceil(params.maxInflightBlock + 1)
    private val tcsrBankBits = log2Ceil(FlexVecTCSR.bankCount)
    private val vecUnit = 3.U

    val io = IO(new Bundle {
        val instReq  = Flipped(Decoupled(new TensorInst()))
        val instResp = Decoupled(new TensorResp())
        // To Inst Queue
        val instQEnq = Decoupled(new VecInst())
        // To VFork
        val vForkReq = Decoupled(new VecVForkReq(params))
        // To local scoreboard
        val sbReq = Decoupled(new TensorInst())

        // From VFork
        val vForkCommit = Flipped(Decoupled(UInt(countWidth.W))) // VFork 提交一组向量指令，顺带释放对应表项

        val context = Output(new Context)
    })

    // 输入指令队列，2 项
    val instQ = Queue(io.instReq, 2, false, false)
    // 输出队列，2 项
    private val instRespRaw = Wire(DecoupledIO(new TensorResp()))
    io.instResp <> Queue(instRespRaw, 2, false, false)

    // 指令解码
    val inst = VecInst(instQ.bits.instWord(31, 0), instQ.bits.rdData)

    // 根据 op5 解码 TCSR
    val is_base = inst.op5 === 0.U
    val is_tcsr = is_base && inst.unit === vecUnit
    val is_sb   = is_base && inst.unit === 0.U && inst.tcsr_address === vecUnit
    val is_context = is_base && inst.unit === 0.U && inst.tcsr_address === Context.address.U
    val is_tcsr_read = inst.tcsr_read
    val is_vec = !is_base
    val illegal = is_base && !is_tcsr && !is_sb && !is_context
    RVTIntPlacer("flexvec_decode_error", instQ.fire && illegal, inst.raw)
    // 特殊 TCSR 指令
    val is_ctrl = is_tcsr && inst.tcsr_address === 0.U
    val is_sync = is_tcsr && inst.tcsr_address === 1.U

    val tcsrContext = RegInit(Context.default)
    io.context := tcsrContext
    val tcsrReadOutOfRange = is_tcsr && is_tcsr_read &&
        inst.tcsr_address(7, 5) >= tcsrContext.vecTMap.tcsrCnt
    RVTIntPlacer("flexvec_tcsr_access_error", instQ.fire && tcsrReadOutOfRange, inst.raw)

    // FlexVec exposes one logical TCSR window selected from four physical banks.
    val tcsrBanks = RegInit(VecInit(Seq.fill(FlexVecTCSR.bankCount)(
        0.U.asTypeOf(new FlexVecTCSR(params))
    )))
    val activeTcsrBank = tcsrContext.vecTMap.tcsrBase(tcsrBankBits - 1, 0)
    val activeTcsr = tcsrBanks(activeTcsrBank)
    def flattenFields(data: Data): Seq[Data] = data match {
        case vec: Vec[_] => vec.flatMap(elem => flattenFields(elem))
        case bundle: Record => bundle.elements.toSeq.reverse.flatMap { case (_, field) => flattenFields(field) }
        case bits: Bits => Seq(bits)
        case _ => Seq()
    }
    val flatTcsr = flattenFields(activeTcsr)
    // 内部特殊状态寄存器：三组 Inst Queue Pointer
    // Write ptr, 新指令写入位置
    val iq_wptr = RegInit(0.U(params.log2MaxInstCount.W))
    // Issue ptr, vfork 执行起点
    val iq_iptr = RegInit(0.U(params.log2MaxInstCount.W))
    // 空闲项数
    val iq_free = RegInit(params.maxInstCount.U(countWidth.W))
    // 未发射指令数
    val iq_wait = RegInit(0.U(countWidth.W))
    // 已发射但尚未提交的 vFork block 数
    val inflightBlocks = RegInit(0.U(inflightWidth.W))

    val vforkCmd = VecVForkCmd(inst.data)
    val vforkInstCount = Mux(vforkCmd.dynFlow, iq_wait, vforkCmd.epi0End.pad(countWidth))
    val vforkNonEmpty = vforkInstCount =/= 0.U
    val vforkCountValid = vforkInstCount <= iq_wait
    val canTrackVFork = inflightBlocks =/= params.maxInflightBlock.U

    val idle = inflightBlocks === 0.U

    io.instQEnq.valid := instQ.valid && is_vec && iq_free =/= 0.U
    io.instQEnq.bits := inst

    io.sbReq.valid := instQ.valid && is_sb
    io.sbReq.bits := instQ.bits

    io.vForkReq.valid := instQ.valid && is_ctrl && !is_tcsr_read && vforkNonEmpty && vforkCountValid && canTrackVFork
    io.vForkReq.bits.startSlot := iq_iptr
    io.vForkReq.bits.instCount := vforkInstCount
    io.vForkReq.bits.cmd := vforkCmd
    io.vForkReq.bits.csr := activeTcsr
    io.vForkReq.bits.uramRange := tcsrContext.uramRange

    io.vForkCommit.ready := true.B

    // TCSR 写操作
    instRespRaw.bits.rd   := inst.raw(11, 7)
    instRespRaw.bits.data := 0.U
    instRespRaw.valid := instQ.valid && (is_tcsr || is_context) && is_tcsr_read &&
        !tcsrReadOutOfRange
    flatTcsr.zipWithIndex.foreach{ case(field, idx) => {
        when(instQ.valid && is_tcsr && inst.tcsr_address === (idx + 2).U) {
            instRespRaw.bits.data := field
            when(instQ.fire && !is_tcsr_read) {
                field := inst.data
            }
        }
    }}

    // 处理特殊的写入/读取寄存器
    when(instQ.valid && is_ctrl) {
        instRespRaw.bits.data := iq_free
    }
    when(instQ.valid && is_sync) {
        instRespRaw.bits.data := iq_wait
    }
    when(instQ.valid && is_context) {
        instRespRaw.bits.data := Context.encode(tcsrContext)
    }

    val readReady = !is_tcsr_read || tcsrReadOutOfRange || instRespRaw.ready
    val ctrlWriteReady = is_tcsr_read || !vforkNonEmpty || !vforkCountValid || (canTrackVFork && io.vForkReq.ready)
    val syncWriteReady = is_tcsr_read || idle
    val tcsrReady = is_tcsr && readReady && Mux(is_ctrl, ctrlWriteReady, Mux(is_sync, syncWriteReady, true.B))
    val contextReady = is_context && readReady
    val sbReady = is_sb && io.sbReq.ready
    val vecReady = is_vec && io.instQEnq.ready && iq_free =/= 0.U

    instQ.ready := instQ.valid && (tcsrReady || contextReady || sbReady || vecReady || illegal)

    when(instQ.fire && is_context && !is_tcsr_read) {
        tcsrContext := Context.decode(inst.data)
    }

    val vecEnqFire = instQ.fire && is_vec
    val commitFire = io.vForkCommit.fire
    val commitCount = Mux(commitFire, io.vForkCommit.bits, 0.U(countWidth.W))

    when(vecEnqFire) {
        iq_wptr := iq_wptr + 1.U
    }
    when(io.vForkReq.fire) {
        iq_iptr := iq_iptr + vforkInstCount
    }

    iq_wait := iq_wait + vecEnqFire.asUInt - Mux(io.vForkReq.fire, vforkInstCount, 0.U(countWidth.W))
    iq_free := iq_free + commitCount - vecEnqFire.asUInt
    inflightBlocks := inflightBlocks + io.vForkReq.fire.asUInt - commitFire.asUInt

    
}
