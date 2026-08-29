package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.fpmath.vec._

object VecCVTGroup {
    val regularResultLatency = PipelinedFloatConvertLane.latency + 1
    val resultLatency = math.max(regularResultLatency, CvtLatency.BF16ToMXFP8)
}

// 本模块负责所有的数据转换操作，所有转换统一对齐到 resultLatency 拍。
class VecCVTGroup(params: VecParams) extends Module {
    require(params.vecBytes % 32 == 0, "VecCVTGroup currently expects 32-byte aligned vector beats")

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

    val req = Pipe(io.aluReq, PipelinedFloatConvertLane.latency)

    val inputWords = VecInit(io.a ++ io.b)
    val inputHalfWords = io.a.asUInt.asTypeOf(Vec(params.vecBytes / 2, UInt(16.W)))
    val inputHalfWordsAB = inputWords.asUInt.asTypeOf(Vec(params.vecBytes, UInt(16.W)))

    // 普通转换统一在 lane 的两级输入流水之后选择结果。非浮点转换的输入
    // 同步延迟两拍，保证连续请求下与 req、浮点 lane 输出严格对应。
    val in = ShiftRegister(inputWords, PipelinedFloatConvertLane.latency)
    val func = req.bits.groupOp(2, 0)

    val aWords = VecInit.tabulate(params.lane32Count)(i => in(i))
    val abWords = in
    val ab32 = abWords.asUInt.asTypeOf(Vec(params.lane32Count * 2, UInt(32.W)))
    val a16 = aWords.asUInt.asTypeOf(Vec(params.vecBytes / 2, UInt(16.W)))
    val ab16 = abWords.asUInt.asTypeOf(Vec(params.vecBytes, UInt(16.W)))
    val a8 = aWords.asUInt.asTypeOf(Vec(params.vecBytes, UInt(8.W)))
    val a4 = aWords.asUInt.asTypeOf(Vec(params.vecBytes * 2, UInt(4.W)))

    val inputUnit = io.aluReq.bits.groupOp(6, 3)
    val inputFunc = io.aluReq.bits.groupOp(2, 0)
    val useHalfInput = inputUnit === 4.U && (inputFunc === 0.U || inputFunc === 2.U)
    val floatConvertLanes = Seq.tabulate(params.lane32Count * 2) { i =>
        val lane = Module(new PipelinedFloatConvertLane).io
        lane.enable := io.aluReq.valid
        lane.in := Mux(useHalfInput, inputHalfWords(i), inputWords(i))
        lane.mode := io.aluReq.bits.rm
        lane
    }

    val s32ToFp32 = VecInit(floatConvertLanes.map(_.s32ToFP32))
    val fp32ToS32 = VecInit(floatConvertLanes.map(_.fp32ToS32))

    val s32ToS16 = VecInit.tabulate(params.lane32Count * 2) { i =>
        val cvt = Module(new CvtS32_S16).io
        cvt.in := ab32(i)
        cvt.mode := req.bits.rm
        cvt.func := func
        cvt.out
    }

    val fp32ToBf16 = VecInit(floatConvertLanes.map(_.fp32ToBF16))
    val fp32ToFp16 = VecInit(floatConvertLanes.map(_.fp32ToFP16))
    val bf16ToFp32 = VecInit(floatConvertLanes.map(_.bf16ToFP32))
    val fp16ToFp32 = VecInit(floatConvertLanes.map(_.fp16ToFP32))

    val s16ToS32 = VecInit.tabulate(params.vecBytes / 2) { i =>
        val cvt = Module(new CvtS16_S32).io
        cvt.in := a16(i)
        cvt.mode := req.bits.rm
        cvt.func := func
        cvt.out
    }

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

    val mxfp8BlockCount = params.vecBytes / 32
    val bf16ToMxfp8 = Seq.tabulate(mxfp8BlockCount) { block =>
        val cvt = Module(new CvtBF16_MXFP8)
        cvt.enable := io.aluReq.valid && inputUnit === 5.U
        cvt.io.in := VecInit.tabulate(32)(i => inputHalfWordsAB(block * 32 + i)).asUInt
        cvt.io.mode := io.aluReq.bits.rm
        cvt.io.func := io.aluReq.bits.groupOp(2, 0)
        cvt.io.out
    }
    val mxfp8Data = VecInit.tabulate(params.vecBytes) { byte =>
        val block = byte / 32
        val blockByte = byte % 32
        bf16ToMxfp8(block)(blockByte * 8 + 7, blockByte * 8)
    }
    val mxfp8Scales = WireDefault(VecInit(Seq.fill(params.vecBytes)(0.U(8.W))))
    for (block <- 0 until mxfp8BlockCount) {
        mxfp8Scales(block) := bf16ToMxfp8(block)(263, 256)
    }

    val results_c = WireDefault(0.U.asTypeOf(Vec(params.lane32Count, UInt(32.W))))
    val results_e = WireDefault(0.U.asTypeOf(Vec(params.lane32Count, UInt(32.W))))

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
            when(func === 0.U) {
                results_c := fp32ToBf16.asUInt.asTypeOf(results_c)
            }.elsewhen(func === 1.U) {
                results_c := fp32ToFp16.asUInt.asTypeOf(results_c)
            }
        }
        is(4.U) {
            when(func === 0.U) {
                results_c := VecInit.tabulate(params.lane32Count)(i => bf16ToFp32(i))
                results_e := VecInit.tabulate(params.lane32Count)(i => bf16ToFp32(params.lane32Count + i))
            }.elsewhen(func === 1.U) {
                results_c := VecInit.tabulate(params.lane32Count)(i => s16ToS32(i))
                results_e := VecInit.tabulate(params.lane32Count)(i => s16ToS32(params.lane32Count + i))
            }.elsewhen(func === 2.U) {
                results_c := VecInit.tabulate(params.lane32Count)(i => fp16ToFp32(i))
                results_e := VecInit.tabulate(params.lane32Count)(i => fp16ToFp32(params.lane32Count + i))
            }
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

    val regularC = RegEnable(results_c, req.valid)
    val regularE = RegEnable(results_e, req.valid)
    val regularAlignLatency = VecCVTGroup.resultLatency - VecCVTGroup.regularResultLatency
    val alignedRegularC = if (regularAlignLatency == 0) regularC else ShiftRegister(regularC, regularAlignLatency)
    val alignedRegularE = if (regularAlignLatency == 0) regularE else ShiftRegister(regularE, regularAlignLatency)

    val resultReq = Pipe(io.aluReq, VecCVTGroup.resultLatency)
    val resultIsMxfp8 = resultReq.bits.groupOp(6, 3) === 5.U
    io.c := Mux(resultIsMxfp8, mxfp8Data.asUInt.asTypeOf(io.c), alignedRegularC)
    io.e := Mux(resultIsMxfp8, mxfp8Scales.asUInt.asTypeOf(io.e), alignedRegularE)
    io.aluResp := resultReq
}
