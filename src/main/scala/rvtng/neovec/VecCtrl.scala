package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}

// 该模块接受指令和 CSR 输入，产生一组 Ldu、ALU、Stu 控制信号

class VecLSUReq(params: VecParams) extends Bundle {
    require(params.uramAddrBits <= 32, "Vec LSU addresses must fit the 32-bit command payload")
    // Carries either a URAM address or a 32-bit broadcast operand.
    val addr = UInt(32.W)
    val swizzleMBS = UInt(24.W) // 负责配置执行 Swizzle 的参数
    // 注意，这里的 sz 是实际访存尺寸
    val sz = UInt((log2Ceil(params.vecBytes) + 1).W)
}

class VecCmd(params: VecParams) extends Bundle {
    val alu = new VecALUCmd(params)
    val ldA = Valid(new VecLduCmd(params)) // Valid 标记用于说明， alu 中是否会对应等待数据就绪
    val ldB = Valid(new VecLduCmd(params))
    val stC = Valid(new VecStuCmd(params))
}

class VecCtrl(params: VecParams) extends Module {
    val io = IO(new Bundle{
        val instReq = Flipped(Decoupled(new TensorInst()))
        val csrIf  = Flipped(new VecCSRGroupFetchIF(params))
        val aluCmd = Decoupled(new VecALUCmd(params))
        val ldaCmd = Decoupled(new VecLduCmd(params))
        val ldbCmd = Decoupled(new VecLduCmd(params))
        val stcCmd = Decoupled(new VecStuCmd(params))
    })

    // 内部选出的 Cmd
    val cmd = Wire(DecoupledIO(new VecCmd(params)))
    io.aluCmd.valid := cmd.fire
    io.aluCmd.bits := cmd.bits.alu
    io.ldaCmd.valid := cmd.fire & cmd.bits.ldA.valid
    io.ldaCmd.bits := cmd.bits.ldA.bits
    io.ldbCmd.valid := cmd.fire & cmd.bits.ldB.valid
    io.ldbCmd.bits := cmd.bits.ldB.bits
    io.stcCmd.valid := cmd.fire & cmd.bits.stC.valid
    io.stcCmd.bits := cmd.bits.stC.bits

    cmd.ready := io.aluCmd.ready && io.ldaCmd.ready && io.ldbCmd.ready && io.stcCmd.ready

    // 整体解码
    val hiWord = io.instReq.bits.instWord(63, 32)
    val ext = io.instReq.bits.instWord(28, 25)
    val rm  = io.instReq.bits.instWord(31, 29)
    val group = io.instReq.bits.instWord(14, 12)
    io.csrIf.addr := group

    // 扩展解码
    val is_elemwise = ext === VecExtCode.ELEMWISE
    val is_convert = ext === VecExtCode.CONVERT
    val is_sfu = ext === VecExtCode.SFU
    val is_reduce = ext === VecExtCode.REDUCE
    val is_pool = ext === VecExtCode.POOL
    val decodeTask = is_elemwise || is_convert || is_sfu || is_reduce || is_pool
    val is_invalid = !decodeTask
    io.csrIf.read := io.instReq.fire && decodeTask
    io.csrIf.info := io.instReq.bits.instWord(31, 0)
    val broadcast_mode = hiWord(15, 14)
    val is_addr_broadcast = is_elemwise && broadcast_mode === 1.U
    val is_data_broadcast = is_elemwise && broadcast_mode === 2.U

    // 解码 instReq，生成内部 Request
    // Elementwise 和 Convert 解码部分
    val elemCtl = Module(new VecElemCtrl(params)).io
    elemCtl.cmdIn.valid := io.instReq.valid && (is_elemwise || is_convert || is_sfu)
    elemCtl.cmdIn.bits.is_elemwise := is_elemwise
    elemCtl.cmdIn.bits.is_convert := is_convert
    elemCtl.cmdIn.bits.is_sfu := is_sfu
    elemCtl.cmdIn.bits.is_broadcast := is_addr_broadcast || is_data_broadcast
    elemCtl.cmdIn.bits.is_data_broadcast := is_data_broadcast
    elemCtl.cmdIn.bits.op := Mux(is_sfu, hiWord(7, 0), Mux(is_convert, hiWord(15, 8), hiWord(13, 8)))
    elemCtl.cmdIn.bits.dt := hiWord(7, 0)
    elemCtl.cmdIn.bits.rm := rm
    elemCtl.cmdIn.bits.csr := io.csrIf.ctrl
    elemCtl.cmdIn.bits.uramRange := io.csrIf.uramRange
    elemCtl.cmdIn.bits.baseA := io.instReq.bits.rs1Data(31, 0)
    elemCtl.cmdIn.bits.baseB := io.instReq.bits.rs2Data
    elemCtl.cmdIn.bits.baseC := io.instReq.bits.rdData
    // Reduce 解码部分
    // val reduceCtl = Module(new VecReduceCtrl(params)).io
    val reduceCtl = Module(new VecReduceCtrlV2(params)).io
    reduceCtl.cmdIn.valid := io.instReq.valid && (is_pool || is_reduce)
    reduceCtl.cmdIn.bits.is_pool := is_pool
    reduceCtl.cmdIn.bits.has_index := is_reduce && hiWord(14)
    reduceCtl.cmdIn.bits.op := hiWord(13, 8)
    reduceCtl.cmdIn.bits.dt := hiWord(7, 0)
    reduceCtl.cmdIn.bits.rm := rm
    reduceCtl.cmdIn.bits.csr := io.csrIf.ctrl
    reduceCtl.cmdIn.bits.uramRange := io.csrIf.uramRange
    reduceCtl.cmdIn.bits.baseA := io.instReq.bits.rs1Data
    reduceCtl.cmdIn.bits.baseE := io.instReq.bits.rs2Data
    reduceCtl.cmdIn.bits.baseC := io.instReq.bits.rdData

    // 仲裁部分
    val arb = Module(new Arbiter(new VecCmd(params), 2)).io
    cmd <> arb.out
    arb.in <> Seq(elemCtl.cmdOut, reduceCtl.cmdOut)

    io.instReq.ready := ((is_pool || is_reduce) && reduceCtl.cmdIn.ready) ||
                        ((is_elemwise || is_convert || is_sfu) && elemCtl.cmdIn.ready) ||
                        is_invalid

}
