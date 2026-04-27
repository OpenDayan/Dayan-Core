package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.neovec.cvt._

// 本模块负责所有的数据转换操作，固定两拍，第一拍接收输入，第二拍输出结果
class VecCVTGroup(params: VecParams) extends Module {
    val io = IO(new Bundle {
        // 内部 Valid 硬流水接口
        val aluBusy = Output(Bool()) // ALU 部件需要多拍处理时，拉高 busy
        val aluReq = Input(Valid(new VecALUCmd(params: VecParams)))
        val a = Input(Vec(params.lane32Count, UInt(32.W)))
        val b = Input(Vec(params.lane32Count, UInt(32.W)))
        val aluResp = Output(Valid(new VecALUCmd(params: VecParams)))
        val c = Output(Vec(params.lane32Count, UInt(32.W)))
        val e = Output(Vec(params.lane32Count, UInt(32.W)))
    })

    // 全吞吐模块
    io.aluBusy := false.B

    val req = Pipe(io.aluReq, 1)

    // 对输入打一拍
    val in = RegEnable(VecInit(io.a ++ io.b), io.aluReq.valid)

    // U3: FP32 -> BF16
    val fp32Tobf16s = VecInit(in.asTypeOf(Vec(params.lane32Count * 2, UInt(32.W))).map( in => {
        val fp32Tobf16 = Module(new FP32ToBF16).io
        fp32Tobf16.in := in
        // TODO: 修正并统一 round 模式的定义
        fp32Tobf16.mode := req.bits.rm
        fp32Tobf16.out
    }))
    dontTouch(fp32Tobf16s)

    val results_c = Wire(Vec(params.lane32Count, UInt(32.W)))
    val results_e = Wire(Vec(params.lane32Count, UInt(32.W)))
    results_c := DontCare
    results_e := DontCare

    // 根据指令配置的模式选择结果
    when(req.bits.groupOp(6, 3) === 3.U) {
        results_c := fp32Tobf16s.asTypeOf(io.c)
    }

    io.c := RegEnable(results_c, req.valid)
    io.e := RegEnable(results_e, req.valid)
    io.aluResp := Pipe(req, 1)
}

