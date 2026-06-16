package rvtng.flexvec

import chisel3._
import chisel3.util._
import rvtng.top.{TensorInst, TensorResp}

/*
* FlexVec 模块的 TCSR 定义
*/
class FlexVecIter extends Bundle {
    val base = UInt(20.W)
    val dim0Stride = UInt(20.W)
    val dim1Stride = UInt(20.W)
    val dim2Stride = UInt(20.W)
    val dim3Stride = UInt(20.W)
    val dim4Stride = UInt(20.W)
    val dim5Stride = UInt(20.W)
}
class FlexVecTCSR extends Bundle {
    val dim0 = UInt(24.W)
    val dim1 = UInt(24.W)
    val dim2 = UInt(24.W)
    val dim3 = UInt(24.W)
    val dim4 = UInt(24.W)
    val dim5 = UInt(24.W)
    val implDefHint = UInt(24.W)
    val s = Vec(4, new FlexVecIter())
    val v = Vec(4, new FlexVecIter())
}

class VecInst extends Bundle {
    val raw = UInt(32.W)
    val data = UInt(64.W)
    
    // 使用 def 别名解析位域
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
    def shift_op:     UInt = raw(16, 15)
    def shift_amount: UInt = raw(14, 12)
}

object VecInst {
  def apply(raw: UInt, data: UInt): VecInst = {
    val fields = Wire(new VecInst)
    fields.raw := raw
    fields.data := data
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
*   4. 对于队头的 VFork 指令，当 Inst Queue 非满时且 instQEnq ready 且 ForkReq ready 时立即压入
*      InstQ 和 vForkReq，否之阻塞等待
*/
class VecInstDispatch(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val instReq  = Flipped(Decoupled(new TensorInst()))
        val instResp = Decoupled(new TensorResp())
        // To Inst Queue
        val instQEnq = Decoupled(new VecInst())
        // To VFork
        val vForkReq = Decoupled(new VecVForkReq(params))

        // From VFork
        val vForkCommit = Flipped(Decoupled(UInt(9.W))) // VFork 提交一组向量指令，顺带释放对应表项
    })

    // 输入指令队列，2 项
    val instQ = Queue(io.instReq, 2, false, false)
    // 输出队列，2 项
    private val instRespRaw = Wire(DecoupledIO(new TensorResp()))
    io.instResp <> Queue(instRespRaw, 2, false, false)

    // 指令解码
    val inst = VecInst(instQ.bits.instWord, instQ.bits.rdData)

    // 根据 op5 解码 TCSR
    val is_tcsr = inst.op5 === 0.U && inst.unit =/= 0.U
    val is_sb   = inst.op5 === 0.U && inst.unit === 0.U
    val is_tcsr_read = inst.tcsr_read
    // 特殊 TCSR 指令
    val is_ctrl = is_tcsr && inst.tcsr_address === 0.U
    val is_sync = is_tcsr && inst.tcsr_address === 1.U

    // 例化 TCSR
    val tcsr = Reg(new FlexVecTCSR)
    def flattenFields(data: Data): Seq[Data] = data match {
        case vec: Vec[_] => vec.flatMap(elem => flattenFields(elem))
        case bundle: Record => bundle.elements.toSeq.reverse.flatMap { case (_, field) => flattenFields(field) }
        case bits: Bits => Seq(bits)
        case _ => Seq()
    }
    val flatTcsr = flattenFields(tcsr)
    // 内部特殊状态寄存器：三组 Inst Queue Pointer
    // Write ptr, 新指令写入位置
    val iq_wptr = RegInit(0.U(params.log2MaxInstCount.W))
    // Issue ptr, vfork 执行起点
    val iq_iptr = RegInit(0.U(params.log2MaxInstCount.W))
    // 空闲项数
    val iq_free = RegInit(params.maxInstCount.U)
    // 未发射指令数
    val iq_wait = RegInit(params.maxInstCount.U)

    // TCSR 写操作
    instRespRaw.bits.rd   := inst.raw(11, 7)
    instRespRaw.bits.data := 0.U
    instRespRaw.valid := instQ.valid && (is_tcsr || is_sb) && is_tcsr_read
    flatTcsr.zipWithIndex.foreach{ case(field, idx) => {
        when(instQ.valid && is_tcsr && inst.tcsr_address === (idx + 2).U) {
            when(!is_tcsr_read) {
                field := inst.data
            }
            instRespRaw.bits.data := field
        }
    }}

    // vFork 执行字段
    val dynFlow = inst.data(40)
    val epi0End = inst.data(39, 32)
    val epi1End = inst.data(31, 24)
    val loopEnd = inst.data(23, 16)
    val pro1End = inst.data(15,  8)
    val pro0End = inst.data( 7,  0)

    // 处理特殊的写入/读取寄存器
    when(instQ.valid && is_ctrl) {
        when(!is_tcsr_read) {
            // Trigger VFork Issue
            io.vForkReq.valid := 1.B
            when(io.vForkReq.ready) {
                iq_iptr := iq_iptr + epi0End
            }
        }
        instRespRaw.bits.data := iq_free
    }

    // vFork

    instQ.ready := (is_tcsr && (!is_tcsr_read || io.instResp.ready))

    
}
