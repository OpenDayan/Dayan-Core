package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.top.{ScoreboardComp, TensorInst, TensorResp}
import rvtng.uram.{AdvURAMReq, AdvURAMResp, AdvURAMWResp, Neo1RWURAM}
import rvtng.utils.InstScoreboard

case class VecParams(
    vecBytes: Int = 32,
    uramAddrBits: Int = 24,
    uramPortPerChannel: Int = 4,
    tcsrBanks: Int = 8,
    genCounts: Int = 4,
    sfuScale: Int = 2, // 2 Vec Lane == 1 SFU Unit
) {
    val log2VecBytes = log2Ceil(vecBytes)
    val lane32Count = vecBytes / 4
    val log2Lane32Count = log2Ceil(vecBytes / 4)
    val log2SfuScale = log2Ceil(sfuScale)
    val log2GenCounts = log2Ceil(genCounts)
}

class NeoVecTop(params: VecParams) extends Module {
    private val halfPorts = params.vecBytes / 8
    private val uramPorts = 2 * halfPorts
    private val uramChannel = uramPorts / params.uramPortPerChannel
    val io = IO(new Bundle {
        val instReq = Flipped(Decoupled(new TensorInst()))
        val instResp = Decoupled(new TensorResp())
        val sbComp  = Decoupled(new ScoreboardComp())
        // URAM RREQ
        val uramRReq  = Vec(uramPorts, Decoupled(
            new AdvURAMReq(params.uramAddrBits, 2, 64)))
        // URAM RRESP
        val uramRResp = Flipped(Vec(uramChannel, Decoupled(Vec(params.uramPortPerChannel,
        new AdvURAMResp(params.uramAddrBits, 2, 64)))))
        // URAM WREQ
        val uramWReq  = Vec(uramPorts, Decoupled(
            new AdvURAMReq(params.uramAddrBits, 2, 64)))
        val uramWData = Output(Vec(uramPorts, UInt(64.W)))
        // URAM WRESP
        val uramWResp = Flipped(Vec(uramChannel, Decoupled(Vec(params.uramPortPerChannel,
            new AdvURAMWResp(params.uramAddrBits, 2, 64)))))
    })

    // 输入指令缓冲区, 注意：目前配置为 16 项，允许至多 16 条指令异步执行
    val instReq = Queue(io.instReq, 16, false, false)

    // 控制模块
    val ctrl = Module(new VecCtrl(params)).io

    // 执行 Ldu
    val lda = Module(new VecLdu(params)).io
    val ldb = Module(new VecLdu(params)).io

    // 执行 ALU
    val alu = Module(new VecALU(params)).io

    // 执行 Stu
    val stu = Module(new VecStu(params)).io

    // ScoreBoard
    val sb = Module(new InstScoreboard(16)).io

    // CSR
    val csr = Module(new VecControlStatusRegisters(params)).io

    // 整体解码
    val instWord = instReq.bits.instWord
    val is_64b = instWord(6, 0) === 0b0111111.U(7.W)
    val is_sb  = (instWord(31, 23) === 0b000000000.U(9.W)) && !is_64b
    val is_csr = (instWord(31, 23) === 0b000000100.U(9.W)) && !is_64b
    val is_err = !(is_64b || is_sb || is_csr)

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
    ctrl.instReq.valid := is_64b & instReq.valid & !lock
    ctrl.instReq.bits := instReq.bits
    sb.instReq.valid   := is_sb & instReq.valid
    sb.instReq.bits := instReq.bits
    csr.instReq.valid  := is_csr & instReq.valid
    csr.instReq.bits := instReq.bits
    instReq.ready := (is_64b && !lock && ctrl.instReq.ready) ||
                        (is_sb  && sb.instReq.ready) ||
                        (is_csr && csr.instReq.ready) ||
                         is_err
    chisel3.assert(!instReq.valid || !is_err)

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
    io.uramRReq  <> lda.uramReq  ++ ldb.uramReq
    io.uramRResp <> lda.uramResp ++ ldb.uramResp
    io.uramWReq  <> stu.uramReq
    io.uramWData := stu.uramWData
    io.uramWResp <> stu.uramResp

}

class NeoVecHarness(params: VecParams) extends Module {
    private val uramPort = 2 * params.vecBytes / 8
    private val uramPortPerChannel = params.uramPortPerChannel
    private val uramChannel = uramPort / uramPortPerChannel
        
    // URAM Instance
    private val uram = Module(new Neo1RWURAM(
        r0Port = uramPort,
        r1Port = 0,
        w0Port = uramPort,
        portsPerChannel = uramPortPerChannel,
        fifoSize = 16, bank = 64, addrWidth = params.uramAddrBits, idWidth = 2, dataWidth = 64)).io

    // VEC Instance
    private val vec = Module(new NeoVecTop(params)).io

    val instReq = IO(Flipped(Decoupled(new TensorInst)))
    val instResp = IO(Decoupled(new TensorResp))
    val sbComp  = IO(Decoupled(new ScoreboardComp()))

    vec.instReq <> instReq
    vec.instResp <> instResp
    vec.sbComp <> sbComp

    vec.uramRReq <> uram.r0Req
    vec.uramRResp <> uram.r0Resp
    vec.uramWReq <> uram.w0Req
    vec.uramWResp <> uram.w0Resp
    uram.w0Data := vec.uramWData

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

