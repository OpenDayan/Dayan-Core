package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}
import rvtng.utils.{Context, InstScoreboard, RVTIntPlacer}
import rvtng.res.ResourceTcsr
import rvtng.neouram.{URAMParms, URAMChannelParms, PartialURAM, URAMIf}

case class VecParams(
    vecBytes: Int = 32,
    uramParms: URAMParms = URAMParms(),
    tcsrBanks: Int = 16,
    genCounts: Int = 4,
    sfuScale: Int = 8, // 8 Vec Lane == 1 SFU Unit
) {
    val log2VecBytes = log2Ceil(vecBytes)
    val lane32Count = vecBytes / 4
    val log2Lane32Count = log2Ceil(vecBytes / 4)
    val log2SfuScale = log2Ceil(sfuScale)
    val log2GenCounts = log2Ceil(genCounts)
    val uramAddrBits = uramParms.addrWidth
}

class NeoVecTop(params: VecParams) extends Module {
    private val uramPorts = params.vecBytes / 32

    // 控制模块
    val ctrl = Module(new VecCtrl(params)).io

    // 执行 Ldu
    val lda = Module(new VecLdu(params, "neovec_uram_lda")).io
    val ldb = Module(new VecLdu(params, "neovec_uram_ldb")).io

    // 执行 ALU
    val alu = Module(new VecALU(params)).io

    // 执行 Stu
    val stu = Module(new VecStu(params, "neovec_uram_store")).io

    // ScoreBoard
    val sb = Module(new InstScoreboard(128)).io // Extra Guarded ScoreBoard

    // CSR
    val csr = Module(new VecControlStatusRegisters(params)).io

    val io = IO(new Bundle {
        val instReq = Flipped(Decoupled(new TensorInst()))
        val instResp = Decoupled(new TensorResp())
        val sbComp  = Decoupled(new ScoreboardComp())
        val uramIfs = MixedVec(Seq(
            lda.uramIf.cloneType,
            ldb.uramIf.cloneType,
            stu.uramIf.cloneType,
        ))
    })

    // 输入指令缓冲区, 注意：目前配置为 16 项，允许至多 16 条指令异步执行
    val instReq = Queue(io.instReq, 16, false, false)

    // 整体解码
    val instWord = instReq.bits.instWord
    val is_64b = instWord(6, 0) === 0b0111111.U(7.W)
    val is_context_write = (instWord(31, 23) === 0.U) &&
        (instWord(22, 13) === Context.address.U) && !instWord(12) && !is_64b
    val is_sb = ResourceTcsr.isUnitScoreboard(instWord, 4)
    val is_csr = (instWord(31, 23) === 0b000000100.U(9.W)) && !is_64b
    val is_err = !(is_64b || is_sb || is_csr || is_context_write)

    // 执行锁，上一条指令完全执行结束后才开始下一条指令执行
    val lock = RegInit(0.B)
    val execIss = Wire(Bool())
    val execCmt = Wire(Bool())
    when(execIss) {
        lock := 1.B
    }.elsewhen(execCmt) {
        lock := 0.B
    }
    execIss := ctrl.instReq.fire
    execCmt := stu.finish

    // 指令分派
    ctrl.instReq.valid := is_64b & instReq.valid & !lock // & !sb.instStall
    ctrl.instReq.bits := instReq.bits
    sb.instReq.valid   := is_sb & instReq.valid
    sb.instReq.bits := instReq.bits
    csr.instReq.valid  := (is_csr | is_context_write) & instReq.valid
    csr.instReq.bits := instReq.bits
    instReq.ready := (is_64b && !lock && ctrl.instReq.ready/* && !sb.instStall */) ||
                        (is_sb  && sb.instReq.ready) ||
                        ((is_csr || is_context_write) && csr.instReq.ready) ||
                         is_err
    RVTIntPlacer("neovec_decode_error", instReq.fire && is_err, instWord(31, 0))

    // Scoreboard 统计接口
    sb.instIssue := execIss
    sb.instCommit := execCmt

    // 指令响应接口
    sb.sbComp <> io.sbComp

    // 内部互联
    ctrl.aluCmd <> alu.cmdIn
    ctrl.ldaCmd <> lda.cmdIn
    ctrl.ldbCmd <> ldb.cmdIn
    ctrl.stcCmd <> stu.cmdIn
    ctrl.csrIf <> csr.sel
    alu.ldaIn <> lda.aluOut
    alu.ldbIn <> ldb.aluOut
    alu.stcOut <> stu.aluInC
    stu.aluInE := alu.steOut
    alu.stbOut <> ldb.aluIn
    lda.aluIn.valid := 0.B
    lda.aluIn.bits := DontCare

    // Resp 仲裁
    val respArb = Module(new Arbiter(new TensorResp(), 2)).io
    respArb.in <> Seq(csr.instResp, sb.instResp)
    io.instResp <> respArb.out

    // 访存接线
    io.uramIfs(0) <> lda.uramIf
    io.uramIfs(1) <> ldb.uramIf
    io.uramIfs(2) <> stu.uramIf
}

class NeoVecHarness(params: VecParams) extends Module {
    // VEC Instance
    private val vec = Module(new NeoVecTop(params)).io

    val instReq = IO(Flipped(Decoupled(new TensorInst)))
    val instResp = IO(Decoupled(new TensorResp))
    val sbComp  = IO(Decoupled(new ScoreboardComp()))

    vec.instReq <> instReq
    vec.instResp <> instResp
    vec.sbComp <> sbComp

    // URAM Instance
    private val uram = PartialURAM(vec.uramIfs)
}

object NeoVecHarness extends App {
  ChiselStage.emitSystemVerilog(
    new NeoVecHarness(VecParams()),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/NeoVecHarness"
    )
  )
}
