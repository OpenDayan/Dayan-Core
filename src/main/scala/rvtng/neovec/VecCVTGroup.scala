package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.neovec.cvt._

// 本模块负责所有的数据转换操作，固定两拍，第一拍接收输入，第二拍输出结果
class VecCVTGroup(params: VecParams) extends Module {
    require(params.vecBytes == 32, "VecCVTGroup currently expects 32-byte vector beats")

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
    val func = req.bits.groupOp(2, 0)

    val aWords = VecInit.tabulate(params.lane32Count)(i => in(i))
    val abWords = in
    val ab32 = abWords.asUInt.asTypeOf(Vec(params.lane32Count * 2, UInt(32.W)))
    val a16 = aWords.asUInt.asTypeOf(Vec(params.vecBytes / 2, UInt(16.W)))
    val ab16 = abWords.asUInt.asTypeOf(Vec(params.vecBytes, UInt(16.W)))
    val a8 = aWords.asUInt.asTypeOf(Vec(params.vecBytes, UInt(8.W)))
    val a4 = aWords.asUInt.asTypeOf(Vec(params.vecBytes * 2, UInt(4.W)))

    val s32ToFp32 = VecInit.tabulate(params.lane32Count * 2) { i =>
        val cvt = Module(new CvtS32_FP32).io
        cvt.in := ab32(i)
        cvt.mode := req.bits.rm
        cvt.func := func
        cvt.out
    }

    val fp32ToS32 = VecInit.tabulate(params.lane32Count * 2) { i =>
        val cvt = Module(new CvtFP32_S32).io
        cvt.in := ab32(i)
        cvt.mode := req.bits.rm
        cvt.func := func
        cvt.out
    }

    val s32ToS16 = VecInit.tabulate(params.lane32Count * 2) { i =>
        val cvt = Module(new CvtS32_S16).io
        cvt.in := ab32(i)
        cvt.mode := req.bits.rm
        cvt.func := func
        cvt.out
    }

    val fp32ToBf16 = VecInit.tabulate(params.lane32Count * 2) { i =>
        val cvt = Module(new CvtFP32_BF16).io
        cvt.in := ab32(i)
        cvt.mode := req.bits.rm
        cvt.func := func
        cvt.out
    }

    val bf16ToFp32 = VecInit.tabulate(params.vecBytes / 2) { i =>
        val cvt = Module(new CvtBF16_FP32).io
        cvt.in := a16(i)
        cvt.mode := req.bits.rm
        cvt.func := func
        cvt.out
    }

    val s16ToS32 = VecInit.tabulate(params.vecBytes / 2) { i =>
        val cvt = Module(new CvtS16_S32).io
        cvt.in := a16(i)
        cvt.mode := req.bits.rm
        cvt.func := func
        cvt.out
    }

    val bf16ToMxfp8 = Module(new CvtBF16_MXFP8).io
    bf16ToMxfp8.in := ab16.asUInt
    bf16ToMxfp8.mode := req.bits.rm
    bf16ToMxfp8.func := func

    val s16ToS8 = VecInit.tabulate(params.vecBytes) { i =>
        val cvt = Module(new CvtS16_S8).io
        cvt.in := ab16(i)
        cvt.mode := req.bits.rm
        cvt.func := func
        cvt.out
    }

    val s8ToS16 = VecInit.tabulate(params.vecBytes) { i =>
        val cvt = Module(new CvtS8_S16).io
        cvt.in := a8(i)
        cvt.mode := req.bits.rm
        cvt.func := func
        cvt.out
    }

    val s8ToBf16 = VecInit.tabulate(params.vecBytes) { i =>
        val cvt = Module(new CvtS8_BF16).io
        cvt.in := a8(i)
        cvt.mode := req.bits.rm
        cvt.func := func
        cvt.out
    }

    val u8ToBf16 = VecInit.tabulate(params.vecBytes) { i =>
        val cvt = Module(new CvtU8_BF16).io
        cvt.in := a8(i)
        cvt.mode := req.bits.rm
        cvt.func := func
        cvt.out
    }

    val s4ToFp8E4M3 = VecInit.tabulate(params.vecBytes * 2) { i =>
        val cvt = Module(new CvtS4_FP8E4M3).io
        cvt.in := a4(i)
        cvt.mode := req.bits.rm
        cvt.func := func
        cvt.out
    }

    val u4ToFp8E4M3 = VecInit.tabulate(params.vecBytes * 2) { i =>
        val cvt = Module(new CvtU4_FP8E4M3).io
        cvt.in := a4(i)
        cvt.mode := req.bits.rm
        cvt.func := func
        cvt.out
    }

    val results_c = Wire(Vec(params.lane32Count, UInt(32.W)))
    val results_e = Wire(Vec(params.lane32Count, UInt(32.W)))
    results_c := 0.U.asTypeOf(results_c)
    results_e := 0.U.asTypeOf(results_e)

    // 根据指令配置的模式选择结果
    switch(req.bits.groupOp(6, 3)) {
        is(0.U) {
            results_c := VecInit.tabulate(params.lane32Count)(i => s32ToFp32(i))
            results_e := VecInit.tabulate(params.lane32Count)(i => s32ToFp32(params.lane32Count + i))
        }
        is(1.U) {
            results_c := VecInit.tabulate(params.lane32Count)(i => fp32ToS32(i))
            results_e := VecInit.tabulate(params.lane32Count)(i => fp32ToS32(params.lane32Count + i))
        }
        is(2.U) {
            results_c := s32ToS16.asUInt.asTypeOf(results_c)
        }
        is(3.U) {
            results_c := fp32ToBf16.asUInt.asTypeOf(results_c)
        }
        is(4.U) {
            when(func === 0.U) {
                results_c := VecInit.tabulate(params.lane32Count)(i => bf16ToFp32(i))
                results_e := VecInit.tabulate(params.lane32Count)(i => bf16ToFp32(params.lane32Count + i))
            }.elsewhen(func === 1.U) {
                results_c := VecInit.tabulate(params.lane32Count)(i => s16ToS32(i))
                results_e := VecInit.tabulate(params.lane32Count)(i => s16ToS32(params.lane32Count + i))
            }
        }
        is(5.U) {
            results_c := bf16ToMxfp8.out(255, 0).asTypeOf(results_c)
            results_e(0) := Cat(0.U(24.W), bf16ToMxfp8.out(263, 256))
        }
        is(6.U) {
            results_c := s16ToS8.asUInt.asTypeOf(results_c)
        }
        is(7.U) {
            when(func === 0.U) {
                val packed = s8ToS16.asUInt.asTypeOf(Vec(params.lane32Count * 2, UInt(32.W)))
                results_c := VecInit.tabulate(params.lane32Count)(i => packed(i))
                results_e := VecInit.tabulate(params.lane32Count)(i => packed(params.lane32Count + i))
            }
        }
        is(8.U) {
            when(func === 0.U) {
                val packed = s8ToBf16.asUInt.asTypeOf(Vec(params.lane32Count * 2, UInt(32.W)))
                results_c := VecInit.tabulate(params.lane32Count)(i => packed(i))
                results_e := VecInit.tabulate(params.lane32Count)(i => packed(params.lane32Count + i))
            }.elsewhen(func === 1.U) {
                val packed = u8ToBf16.asUInt.asTypeOf(Vec(params.lane32Count * 2, UInt(32.W)))
                results_c := VecInit.tabulate(params.lane32Count)(i => packed(i))
                results_e := VecInit.tabulate(params.lane32Count)(i => packed(params.lane32Count + i))
            }
        }
        is(9.U) {
            when(func === 0.U) {
                val packed = s4ToFp8E4M3.asUInt.asTypeOf(Vec(params.lane32Count * 2, UInt(32.W)))
                results_c := VecInit.tabulate(params.lane32Count)(i => packed(i))
                results_e := VecInit.tabulate(params.lane32Count)(i => packed(params.lane32Count + i))
            }.elsewhen(func === 1.U) {
                val packed = u4ToFp8E4M3.asUInt.asTypeOf(Vec(params.lane32Count * 2, UInt(32.W)))
                results_c := VecInit.tabulate(params.lane32Count)(i => packed(i))
                results_e := VecInit.tabulate(params.lane32Count)(i => packed(params.lane32Count + i))
            }
        }
    }

    io.c := RegEnable(results_c, req.valid)
    io.e := RegEnable(results_e, req.valid)
    io.aluResp := Pipe(req, 1)
}
