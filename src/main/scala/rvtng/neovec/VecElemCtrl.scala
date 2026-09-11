package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.utils.URAMRange

/*
*    关于 Convert：
* 目前仅支持以下转换模式
* 1. S32 -> FP32   (Loop: d * 4 / p * 2 = 2 dp) (U0F0) (G0) (0+0: A、B 用于读取连续输入，C、E 用于连续输出)
* 2. FP32 -> S32   (Loop: d * 4 / p * 2 = 2 dp) (U1F0) (G0) (0+0: A、B 用于读取连续输入，C、E 用于连续输出)
* 3. S32 -> S16    (Loop: d * 4 / p * 2 = 2 dp) (U2F0) (G0) (0+1: A、B 用于读取连续输入，C 用于输出)
* 4. FP32 -> BF16  (Loop: d * 4 / p * 2 = 2 dp) (U3F0) (G0) (0+1: A、B 用于读取连续输入，C 用于输出)
* 5. BF16 -> FP32  (Loop: d * 2 / p * 1 = 2 dp) (U4F0) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
* 6. S16 -> S32    (Loop: d * 2 / p * 1 = 2 dp) (U4F1) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
* 7. BF16 -> MXFP8 (Loop: d * 2 / p * 2 = 1 dp) (U5F0) (G0) (0+2: A、B 用于读取连续输入，C、E 用于非连续输出)
* 8. S16 -> S8     (Loop: d * 2 / p * 2 = 1 dp) (U6F0) (G0) (0+1: A、B 用于读取连续输入，C 用于输出)
* 9. S8 -> S16     (Loop: d * 1 / p * 1 = 1 dp) (U7F0) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
* 10. S8 -> BF16   (Loop: d * 1 / p * 1 = 1 dp) (U8F0) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
* 11. U8 -> BF16   (Loop: d * 1 / p * 1 = 1 dp) (U8F1) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
* 12. S4 -> FP8    (Loop: d * 0.5 / p * 1 = 0.5 dp) (U9F0) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
* 13. U4 -> FP8    (Loop: d * 0.5 / p * 1 = 0.5 dp) (U9F1) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
* 
*    关于 Elemwise：
* 1. FP32 @ FP32 -> FP32 (Loop: d * 4 / p * 1 = 4 dp) G1 G2 G3 (2+1: A、B 用于读取连续输入，C 用于输出)
* 2. FP32 @ FP32 -> Bits (Loop: d * 4 / p * 1 = 4 dp) G7       (2+1: A、B 用于读取连续输入，C 用于掩码输出)
*
*    关于 SFU:
* 目前仅支持 FP32
* 1. FP32 -> FP32 (Loop: d * 4 / p * 1 = 4 dp) G4
* 
*    关于 Shuffle Benes:
* 1. BLOCK32B @ BLOCK32B -> BLOCK32B (Loop: d * 32 / p * 1 = 32 dp) G5 (2+1: A、B 用于读取连续输入，C 用于连续输出)
* 
*    关于 Shuffle Compress:
* 1. U32 @ U4 -> U32 (Loop: d * 4 / p * 1 = 4 dp) G6 (3+3: A 用于读取连续输入，B 用于读入掩码输入 C、E 用于输出带掩码及自定义偏移的压缩结果)
* 
* */

class VecElemReq(params: VecParams) extends Bundle {
    val is_elemwise = Bool()
    val is_sfu = Bool()
    val is_convert = Bool()
    val is_broadcast = Bool() // Elem Broadcast
    val is_data_broadcast = Bool()
    val op = UInt(8.W) // Elem Op, Convert 目标类型
    val dt = UInt(8.W) // Sfu Op, Convert 及 Elem 原始类型
    val rm = UInt(3.W)
    val csr = new VecCSRStorage
    val uramRange = new URAMRange
    val baseA = UInt(32.W) // 也用于传递数据广播的 32-bit rs1
    val baseB = UInt(params.uramAddrBits.W) // 也用于 BF16 -> MXFP8 转换中的额外 Scale 存储
    val baseC = UInt(params.uramAddrBits.W)
}

/*
*   本模块用于实现 Macro 拓展中，所有对位运算、SFU 运算、Convert 运算的控制逻辑。
* 内部实现分为解码、循环控制、输出控制三部分。解码部分根据指令需求，配置循环变量；循
* 环控制部分根据循环变量执行遍历；输出控制部分根据指令需要和遍历状态，输出控制信号。
* */
class VecElemCtrl(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new VecElemReq(params)))
        val cmdOut = Decoupled(new VecCmd(params))
    })

    // 当前正在处理任务的信号
    val valid = RegInit(0.B)
    // 下一拍开始可以接受新请求
    val finish = WireDefault(0.B)
    val realLast = Wire(Bool())
    finish := realLast & io.cmdOut.fire
    // 当前拍的请求是第一拍请求
    val first = Reg(Bool())
    // Valid 维护
    when(io.cmdIn.fire) {
        valid := 1.B
    }.elsewhen(finish) {
        valid := 0.B
    }
    when(io.cmdIn.fire) {
        first := true.B
    }.elsewhen(io.cmdOut.fire) {
        first := false.B
    }
    val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)

    class DecodeInfo extends Bundle {
        val group = UInt(3.W)
        val unit = UInt(7.W)
        // 最内层循环次数 - 1
        val loopCount = UInt((22 - params.log2VecBytes).W)
        // 最后一轮循环剩余的写回 Bytes 数
        val loopLastSz = UInt((params.log2VecBytes + 2).W)
        /* loop In Mode
        * 0: A、B 用于读取连续输入
        * 1: A 用于读取连续输入
        * 2: A、B 用于读取非连续输入
        * */
        val loopInMode = UInt(2.W)
        /* loop Out Mode
        * 0: C、E 用于连续输出
        * 1: C 用于连续输出
        * 2: C、E 用于非连续输出
        * */
        val loopOutMode = UInt(2.W)
        val BDim1Stride = UInt(20.W)
        val EDim1Stride = UInt(20.W)
        val BDim2Stride = UInt(20.W)
        val EDim2Stride = UInt(20.W)
        val BDim3Stride = UInt(20.W)
        val EDim3Stride = UInt(20.W)
    }

    val loopCountDP1 = io.cmdIn.bits.csr.Dim0(19, params.log2VecBytes - 0)
    val loopCountDP2 = io.cmdIn.bits.csr.Dim0(19, params.log2VecBytes - 1)
    val loopCountDP4 = io.cmdIn.bits.csr.Dim0(19, params.log2VecBytes - 2)
    val loopCountDPHalf = io.cmdIn.bits.csr.Dim0(19, params.log2VecBytes + 1)
    val loopLeftDP1 = io.cmdIn.bits.csr.Dim0((params.log2VecBytes - 0) - 1, 0)
    val loopLeftDP2 = io.cmdIn.bits.csr.Dim0((params.log2VecBytes - 1) - 1, 0)
    val loopLeftDP4 = io.cmdIn.bits.csr.Dim0((params.log2VecBytes - 2) - 1, 0)
    // S4/U4 input is half-byte packed, but loopLastSz is the number of output bytes to write.
    // S4/U4 -> FP8 emits one byte per element, so the last write size uses the element remainder.
    val loopLeftDPHalf = io.cmdIn.bits.csr.Dim0(params.log2VecBytes, 0)
    val loopLeftDPHalfSz1 = loopLeftDPHalf +& 1.U
    val loopLeftDP1Sz1 = loopLeftDP1 +& 1.U
    val loopLeftDP1Sz2 = Cat(loopLeftDP1, 1.U(1.W)) +& 1.U
    val loopLeftDP2Sz2 = Cat(loopLeftDP2, 1.U(1.W)) +& 1.U
    val loopLeftDP2Sz4 = Cat(loopLeftDP2, 3.U(2.W)) +& 1.U
    val loopLeftDP4Sz4 = Cat(loopLeftDP4, 3.U(2.W)) +& 1.U

    val inDecode = WireDefault(0.U.asTypeOf(new DecodeInfo))
    val decode = RegEnable(inDecode, io.cmdIn.fire)

    when(io.cmdIn.bits.is_convert) {
        inDecode.group := 0.U
        when(io.cmdIn.bits.dt === RVTDataType.S32) {
            when(io.cmdIn.bits.op === RVTDataType.FP32) {
                // 1. S32 -> FP32   (Loop: d * 4 / p * 2 = 2 dp) (U0F0) (G0) (0+0: A、B 用于读取连续输入，C、E 用于连续输出)
                inDecode.unit := Cat(0.U(4.W), 0.U(3.W))
                inDecode.loopInMode := 0.U
                inDecode.loopOutMode := 0.U
                inDecode.loopCount := loopCountDP2
                inDecode.loopLastSz := loopLeftDP2Sz4
            }
            when(io.cmdIn.bits.op === RVTDataType.S16) {
                // 3. S32 -> S16    (Loop: d * 4 / p * 2 = 2 dp) (U2F0) (G0) (0+1: A、B 用于读取连续输入，C 用于输出)
                inDecode.unit := Cat(2.U(4.W), 0.U(3.W))
                inDecode.loopInMode := 0.U
                inDecode.loopOutMode := 1.U
                inDecode.loopCount := loopCountDP2
                inDecode.loopLastSz := loopLeftDP2Sz2
            }
        }
        when(io.cmdIn.bits.dt === RVTDataType.FP32) {
            when(io.cmdIn.bits.op === RVTDataType.S32) {
                // 2. FP32 -> S32   (Loop: d * 4 / p * 2 = 2 dp) (U1F0) (G0) (0+0: A、B 用于读取连续输入，C、E 用于连续输出)
                inDecode.unit := Cat(1.U(4.W), 0.U(3.W))
                inDecode.loopInMode := 0.U
                inDecode.loopOutMode := 0.U
                inDecode.loopCount := loopCountDP2
                inDecode.loopLastSz := loopLeftDP2Sz4
            }
            when(io.cmdIn.bits.op === RVTDataType.BF16) {
                // 4. FP32 -> BF16  (Loop: d * 4 / p * 2 = 2 dp) (U3F0) (G0) (0+1: A、B 用于读取连续输入，C 用于输出)
                inDecode.unit := Cat(3.U(4.W), 0.U(3.W))
                inDecode.loopInMode := 0.U
                inDecode.loopOutMode := 1.U
                inDecode.loopCount := loopCountDP2
                inDecode.loopLastSz := loopLeftDP2Sz2
            }
            when(io.cmdIn.bits.op === RVTDataType.FP16) {
                inDecode.unit := Cat(3.U(4.W), 1.U(3.W))
                inDecode.loopInMode := 0.U
                inDecode.loopOutMode := 1.U
                inDecode.loopCount := loopCountDP2
                inDecode.loopLastSz := loopLeftDP2Sz2
            }
        }
        when(io.cmdIn.bits.dt === RVTDataType.BF16) {
            when(io.cmdIn.bits.op === RVTDataType.FP32) {
                // 5. BF16 -> FP32  (Loop: d * 2 / p * 1 = 2 dp) (U4F0) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
                inDecode.unit := Cat(4.U(4.W), 0.U(3.W))
                inDecode.loopInMode := 1.U
                inDecode.loopOutMode := 0.U
                inDecode.loopCount := loopCountDP2
                inDecode.loopLastSz := loopLeftDP2Sz4
            }
            when(io.cmdIn.bits.op === RVTDataType.MXFP8E4M3) {
                // 7. BF16 -> MXFP8 (Loop: d * 2 / p * 2 = 1 dp) (U5F0) (G0) (0+2: A、B 用于读取连续输入，C、E 用于非连续输出)
                inDecode.unit := Cat(5.U(4.W), 0.U(3.W))
                inDecode.loopInMode := 0.U
                inDecode.loopOutMode := 2.U
                inDecode.loopCount := loopCountDP1
                inDecode.loopLastSz := loopLeftDP1Sz1
            }
        }
        when(io.cmdIn.bits.dt === RVTDataType.S16) {
            when(io.cmdIn.bits.op === RVTDataType.S32) {
                // 6. S16 -> S32    (Loop: d * 2 / p * 1 = 2 dp) (U4F1) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
                inDecode.unit := Cat(4.U(4.W), 1.U(3.W))
                inDecode.loopInMode := 1.U
                inDecode.loopOutMode := 0.U
                inDecode.loopCount := loopCountDP2
                inDecode.loopLastSz := loopLeftDP2Sz4

            }
            when(io.cmdIn.bits.op === RVTDataType.S8) {
                // 8. S16 -> S8     (Loop: d * 2 / p * 2 = 1 dp) (U6F0) (G0) (0+1: A、B 用于读取连续输入，C 用于输出)
                inDecode.unit := Cat(6.U(4.W), 0.U(3.W))
                inDecode.loopInMode := 0.U
                inDecode.loopOutMode := 1.U
                inDecode.loopCount := loopCountDP1
                inDecode.loopLastSz := loopLeftDP1Sz1
            }
        }
        when(io.cmdIn.bits.dt === RVTDataType.FP16) {
            when(io.cmdIn.bits.op === RVTDataType.FP32) {
                inDecode.unit := Cat(4.U(4.W), 2.U(3.W))
                inDecode.loopInMode := 1.U
                inDecode.loopOutMode := 0.U
                inDecode.loopCount := loopCountDP2
                inDecode.loopLastSz := loopLeftDP2Sz4
            }
        }
        when(io.cmdIn.bits.dt === RVTDataType.S8) {
            when(io.cmdIn.bits.op === RVTDataType.S16) {
                // 9. S8 -> S16     (Loop: d * 1 / p * 1 = 1 dp) (U7F0) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
                inDecode.unit := Cat(7.U(4.W), 0.U(3.W))
                inDecode.loopInMode := 1.U
                inDecode.loopOutMode := 0.U
                inDecode.loopCount := loopCountDP1
                inDecode.loopLastSz := loopLeftDP1Sz2
            }
            when(io.cmdIn.bits.op === RVTDataType.BF16) {
                // 10. S8 -> BF16   (Loop: d * 1 / p * 1 = 1 dp) (U8F0) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
                inDecode.unit := Cat(8.U(4.W), 0.U(3.W))
                inDecode.loopInMode := 1.U
                inDecode.loopOutMode := 0.U
                inDecode.loopCount := loopCountDP1
                inDecode.loopLastSz := loopLeftDP1Sz2
            }
        }
        when(io.cmdIn.bits.dt === RVTDataType.U8) {
            when(io.cmdIn.bits.op === RVTDataType.BF16) {
                // 11. U8 -> BF16   (Loop: d * 1 / p * 1 = 1 dp) (U8F1) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
                inDecode.unit := Cat(8.U(4.W), 1.U(3.W))
                inDecode.loopInMode := 1.U
                inDecode.loopOutMode := 0.U
                inDecode.loopCount := loopCountDP1
                inDecode.loopLastSz := loopLeftDP1Sz2
            }
        }
        when(io.cmdIn.bits.dt === RVTDataType.S4) {
            when(io.cmdIn.bits.op === RVTDataType.FP8E4M3) {
                // 12. S4 -> FP8    (Loop: d * 0.5 / p * 1 = 0.5 dp) (U9F0) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
                inDecode.unit := Cat(9.U(4.W), 0.U(3.W))
                inDecode.loopInMode := 1.U
                inDecode.loopOutMode := 0.U
                inDecode.loopCount := loopCountDPHalf
                inDecode.loopLastSz := loopLeftDPHalfSz1
            }
        }
        when(io.cmdIn.bits.dt === RVTDataType.U4) {
            when(io.cmdIn.bits.op === RVTDataType.FP8E4M3) {
                // 13. U4 -> FP8    (Loop: d * 0.5 / p * 1 = 0.5 dp) (U9F1) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
                inDecode.unit := Cat(9.U(4.W), 1.U(3.W))
                inDecode.loopInMode := 1.U
                inDecode.loopOutMode := 0.U
                inDecode.loopCount := loopCountDPHalf
                inDecode.loopLastSz := loopLeftDPHalfSz1
            }
        }
    }

    when(io.cmdIn.bits.is_elemwise) {
        // 1. FP32 @ FP32 -> FP32 (Loop: d * 4 / p * 1 = 4 dp) G1 G2 G3 (2+1: A、B 用于读取连续输入，C 用于输出)
        inDecode.loopInMode := 2.U
        inDecode.loopOutMode := 1.U
        inDecode.loopCount := loopCountDP4
        inDecode.loopLastSz := loopLeftDP4Sz4
        val unitDt = WireDefault(0.U(2.W))
        when(io.cmdIn.bits.dt === RVTDataType.FP32) {
            unitDt := 0.U
        }.elsewhen(io.cmdIn.bits.dt === RVTDataType.S32) {
            unitDt := 1.U
        }.elsewhen(io.cmdIn.bits.dt === RVTDataType.U32) {
            unitDt := 2.U
        }
        when(io.cmdIn.bits.op === VecOPCode.MAX || io.cmdIn.bits.op === VecOPCode.MIN) {
            inDecode.group := 1.U
            inDecode.unit := Cat(unitDt, Mux(io.cmdIn.bits.op === VecOPCode.MAX, 0.U(1.W), 1.U(1.W)))
        }
        when(io.cmdIn.bits.op === VecOPCode.ADD || io.cmdIn.bits.op === VecOPCode.SUB) {
            inDecode.group := 2.U
            inDecode.unit := Cat(unitDt, Mux(io.cmdIn.bits.op === VecOPCode.ADD, 0.U(1.W), 1.U(1.W)))
        }
        when(io.cmdIn.bits.op === VecOPCode.MUL) {
            inDecode.group := 3.U
            inDecode.unit := Cat(unitDt, 0.U(1.W))
        }
    }

    when(io.cmdIn.bits.is_sfu) {
        inDecode.loopInMode := 1.U
        inDecode.loopOutMode := 1.U
        inDecode.group := 4.U
        inDecode.unit := io.cmdIn.bits.op
        inDecode.loopCount := loopCountDP4
        inDecode.loopLastSz := loopLeftDP4Sz4
    }

    // 根据解码的输入输出循环模式，给定 Dim1 Stride
    inDecode.BDim1Stride := Mux(inDecode.loopInMode === 0.U,  io.cmdIn.bits.csr.Src0Dim1Stride, io.cmdIn.bits.csr.Src1Dim1Stride)
    inDecode.EDim1Stride := Mux(inDecode.loopOutMode === 0.U, io.cmdIn.bits.csr.DstDim1Stride,  io.cmdIn.bits.csr.Src1Dim1Stride)
    inDecode.BDim2Stride := Mux(inDecode.loopInMode === 0.U,  io.cmdIn.bits.csr.Src0Dim2Stride, io.cmdIn.bits.csr.Src1Dim2Stride)
    inDecode.EDim2Stride := Mux(inDecode.loopOutMode === 0.U, io.cmdIn.bits.csr.DstDim2Stride,  io.cmdIn.bits.csr.Src1Dim2Stride)
    inDecode.BDim3Stride := Mux(inDecode.loopInMode === 0.U,  io.cmdIn.bits.csr.Src0Dim3Stride, io.cmdIn.bits.csr.Src1Dim3Stride)
    inDecode.EDim3Stride := Mux(inDecode.loopOutMode === 0.U, io.cmdIn.bits.csr.DstDim3Stride,  io.cmdIn.bits.csr.Src1Dim3Stride)

    // 内部循环生成机制
    /*
    * 循环逻辑：
    * for dim3 in Dim3:
    *   for dim2 in Dim2:
    *     for dim1 in Dim1:
    *       for dim0 in Dim0, step = lane:
    *         a = Load baseA + dim0 * Mux(broadcast, 0, Mux(dual_input, 2 * vecBytes, vecBytes)) + dim1 * stride1 + dim2 * stride2 + dim3 * stride3
    *         b = Load baseB + dim0 * Mux(dual_input, 2 * vecBytes, vecBytes) + dim1 * stride1 + dim2 * stride2 + dim3 * stride3
    *         c, e = a @ b
    *         Store c -> baseC + dim0 * Mux(dual_output, 2 * vecBytes, vecBytes) + dim1 * stride1 + dim2 * stride2 + dim3 * stride3
    *         Store e -> baseE + dim0 * Mux(dual_output, 2 * vecBytes, 1) + dim1 * stride1 + dim2 * stride2 + dim3 * stride3
    * */
    val (dims, iters, last, lasts) = LoopGenerator(
        io.cmdIn.fire,
        io.cmdOut.fire,
        // Dims
        // |DIM0--------------DIM1----------DIM2----------DIM3--------|
        Seq(decode.loopCount, cmd.csr.Dim1, cmd.csr.Dim2, cmd.csr.Dim3),
        // Inits
        Seq(
            // 输入地址 A
            io.cmdIn.bits.baseA,
            // 输入地址 B
            Mux(inDecode.loopInMode === 0.U, io.cmdIn.bits.baseA + params.vecBytes.U, io.cmdIn.bits.baseB),
            // 输出地址 C
            io.cmdIn.bits.baseC,
            // 输出地址 E
            Mux(inDecode.loopOutMode === 0.U, io.cmdIn.bits.baseC + params.vecBytes.U, io.cmdIn.bits.baseB)
        ),
        // Strides
        // 输入地址A-输入地址B-输出地址C-输出地址E
        Seq(
            // Dim0
            Seq(
                // 输入A
                Mux(cmd.is_broadcast, 0.U, Mux(decode.loopInMode === 0.U, (params.vecBytes * 2).U, params.vecBytes.U)),
                // 输入B
                Mux(decode.loopInMode === 0.U,  (params.vecBytes * 2).U, params.vecBytes.U),
                // 输出C
                Mux(decode.loopOutMode === 0.U, (params.vecBytes * 2).U, params.vecBytes.U),
                // 输出E
                Mux(
                    decode.loopOutMode === 2.U,
                    (params.vecBytes / 32).U,
                    Mux(decode.loopOutMode === 0.U, (params.vecBytes * 2).U, params.vecBytes.U)
                )
            ),
            // Dim1
            Seq(cmd.csr.Src0Dim1Stride, decode.BDim1Stride, cmd.csr.DstDim1Stride, decode.EDim1Stride),
            // Dim2
            Seq(cmd.csr.Src0Dim2Stride, decode.BDim2Stride, cmd.csr.DstDim2Stride, decode.EDim2Stride),
            // Dim3
            Seq(cmd.csr.Src0Dim3Stride, decode.BDim3Stride, cmd.csr.DstDim3Stride, decode.EDim3Stride),
        )
    )

    // 第三部分，生成输出信号
    val ldAAdr = iters(0)
    val ldBAdr = iters(1)
    val stCAdr = iters(2)
    val stEAdr = iters(3)

    io.cmdOut.valid := valid
    io.cmdOut.bits.alu.group := decode.group
    io.cmdOut.bits.alu.groupOp := decode.unit
    io.cmdOut.bits.alu.idxBase := 0.U // 无用
    io.cmdOut.bits.alu.is_convert  := cmd.is_convert
    io.cmdOut.bits.alu.is_elemwise := cmd.is_elemwise
    io.cmdOut.bits.alu.is_pool := false.B
    io.cmdOut.bits.alu.is_reduce := false.B
    io.cmdOut.bits.alu.is_sfu := true.B
    io.cmdOut.bits.alu.last := realLast
    io.cmdOut.bits.alu.readA := io.cmdOut.bits.ldA.valid
    io.cmdOut.bits.alu.readB := io.cmdOut.bits.ldB.valid
    io.cmdOut.bits.alu.rm := cmd.rm
    io.cmdOut.bits.alu.writeB := false.B
    io.cmdOut.bits.alu.writeC := io.cmdOut.bits.stC.valid
    io.cmdOut.bits.alu.ignoreB := true.B

    io.cmdOut.bits.ldA.valid := true.B
    io.cmdOut.bits.ldA.bits.is_alu := false.B
    io.cmdOut.bits.ldA.bits.is_broadcast := cmd.is_broadcast
    io.cmdOut.bits.ldA.bits.is_data_broadcast := cmd.is_data_broadcast
    io.cmdOut.bits.ldA.bits.paddingValue := PaddingType.Zero
    io.cmdOut.bits.ldA.bits.req.addr := Mux(cmd.is_data_broadcast, cmd.baseA, ldAAdr)
    io.cmdOut.bits.ldA.bits.req.sz := Mux(cmd.is_broadcast, 4.U, params.vecBytes.U) // TODO: Optimize me
    io.cmdOut.bits.ldA.bits.req.swizzleMBS := cmd.csr.Src0SwizzleMBS
    io.cmdOut.bits.ldA.bits.uramRange := cmd.uramRange

    io.cmdOut.bits.ldB.valid := decode.loopInMode =/= 1.U
    io.cmdOut.bits.ldB.bits.is_alu := false.B
    io.cmdOut.bits.ldB.bits.is_broadcast := false.B
    io.cmdOut.bits.ldB.bits.is_data_broadcast := false.B
    io.cmdOut.bits.ldB.bits.paddingValue := PaddingType.Zero
    io.cmdOut.bits.ldB.bits.req.addr := ldBAdr
    io.cmdOut.bits.ldB.bits.req.sz := params.vecBytes.U // TODO: Optimize me
    io.cmdOut.bits.ldB.bits.req.swizzleMBS := Mux(decode.loopInMode === 0.U, cmd.csr.Src0SwizzleMBS, cmd.csr.Src1SwizzleMBS)
    io.cmdOut.bits.ldB.bits.uramRange := cmd.uramRange

    io.cmdOut.bits.stC.valid := true.B
    io.cmdOut.bits.stC.bits.last := realLast
    io.cmdOut.bits.stC.bits.req0.addr := stCAdr
    io.cmdOut.bits.stC.bits.req0.sz := Mux(lasts(0), Mux(decode.loopLastSz > params.vecBytes.U, params.vecBytes.U, decode.loopLastSz), params.vecBytes.U)
    io.cmdOut.bits.stC.bits.req0.swizzleMBS := cmd.csr.DstSwizzleMBS
    io.cmdOut.bits.stC.bits.req1.addr := stEAdr
    val mxfp8ScaleLastSz = (decode.loopLastSz + 31.U) >> 5
    io.cmdOut.bits.stC.bits.req1.sz := Mux(decode.loopOutMode === 0.U, Mux(lasts(0),
        Mux(decode.loopLastSz > params.vecBytes.U, decode.loopLastSz - params.vecBytes.U, 0.U),
        params.vecBytes.U
    ), Mux(
        decode.loopOutMode === 1.U,
        0.U,
        Mux(lasts(0), mxfp8ScaleLastSz, (params.vecBytes / 32).U)
    ))
    io.cmdOut.bits.stC.bits.req1.swizzleMBS := Mux(decode.loopOutMode === 0.U, cmd.csr.DstSwizzleMBS, cmd.csr.Src1SwizzleMBS)
    io.cmdOut.bits.stC.bits.uramRange := cmd.uramRange

    realLast := last
    io.cmdIn.ready := !valid
}

object VecElemCtrl extends App {
  ChiselStage.emitSystemVerilog(
    new VecElemCtrl(params = VecParams()),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/VecElemCtrl"
    )
  )
}
