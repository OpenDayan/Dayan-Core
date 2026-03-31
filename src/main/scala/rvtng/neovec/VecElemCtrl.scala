package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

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
* 10. S8 -> BF16   (Loop: d * 1 / p * 1 = 1 dp) (U7F1) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
* 
*    关于 Elemwise：
* 目前仅支持 FP32
* 1. FP32 @ FP32 -> FP32 (Loop: d * 4 / p * 1 = 4 dp) G1 G2 G3 (2+1: A、B 用于读取连续输入，C 用于输出)
* 
*    关于 SFU:
* 目前仅支持 FP32
* 1. FP32 -> FP32 (Loop: d * 4 / p * 1 = 4 dp)
* */

class VecElemReq(params: VecParams) extends Bundle {
    val is_elemwise = Bool()
    val is_sfu = Bool()
    val is_convert = Bool()
    val is_broadcast = Bool() // Elem Broadcast
    val op = UInt(8.W) // Elem Op, Convert 目标类型
    val dt = UInt(8.W) // Sfu Op, Convert 及 Elem 原始类型
    val rm = UInt(3.W)
    val csr = new VecCSRStorage
    val baseA = UInt(params.uramAddrBits.W)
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
    }

    val loopCountDP1 = io.cmdIn.bits.csr.Dim0(19, params.log2VecBytes - 0)
    val loopCountDP2 = io.cmdIn.bits.csr.Dim0(19, params.log2VecBytes - 1)
    val loopCountDP4 = io.cmdIn.bits.csr.Dim0(19, params.log2VecBytes - 2)
    val loopLeftDP1 = io.cmdIn.bits.csr.Dim0((params.log2VecBytes - 0) - 1, 0)
    val loopLeftDP2 = io.cmdIn.bits.csr.Dim0((params.log2VecBytes - 1) - 1, 0)
    val loopLeftDP4 = io.cmdIn.bits.csr.Dim0((params.log2VecBytes - 2) - 1, 0)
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
                inDecode.unit := Cat(6.U(4.W), 1.U(3.W))
                inDecode.loopInMode := 0.U
                inDecode.loopOutMode := 1.U
                inDecode.loopCount := loopCountDP1
                inDecode.loopLastSz := loopLeftDP1Sz1
            }
        }
        when(io.cmdIn.bits.dt === RVTDataType.S8) {
            when(io.cmdIn.bits.op === RVTDataType.S16) {
                // 9. S8 -> S16     (Loop: d * 1 / p * 1 = 1 dp) (U7F0) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
                inDecode.unit := Cat(7.U(4.W), 0.U(3.W))
                inDecode.loopInMode := 1.U
                inDecode.loopOutMode := 0.U
                inDecode.loopCount := loopCountDP1
            }
            when(io.cmdIn.bits.op === RVTDataType.BF16) {
                // 10. S8 -> BF16   (Loop: d * 1 / p * 1 = 1 dp) (U7F1) (G0) (1+0: A 用于读取输入，C、E 用于连续输出)
                inDecode.unit := Cat(7.U(4.W), 1.U(3.W))
                inDecode.loopInMode := 1.U
                inDecode.loopOutMode := 0.U
                inDecode.loopCount := loopCountDP1
                inDecode.loopLastSz := loopLeftDP1Sz2
            }
        }
    }

    when(io.cmdIn.bits.is_elemwise) {
        // 1. FP32 @ FP32 -> FP32 (Loop: d * 4 / p * 1 = 4 dp) G1 G2 G3 (2+1: A、B 用于读取连续输入，C 用于输出)
        inDecode.loopInMode := 2.U
        inDecode.loopOutMode := 1.U
        inDecode.loopCount := loopCountDP4
        inDecode.loopLastSz := loopLeftDP4Sz4
        when(io.cmdIn.bits.op === VecOPCode.ADD || io.cmdIn.bits.op === VecOPCode.SUB) {
            inDecode.group := 2.U
        }
        when(io.cmdIn.bits.op === VecOPCode.MAX || io.cmdIn.bits.op === VecOPCode.MIN) {
            inDecode.group := 1.U
        }
        when(io.cmdIn.bits.op === VecOPCode.MUL) {
            inDecode.group := 3.U
        }
    }

    when(io.cmdIn.bits.is_sfu) {
        inDecode.loopInMode := 1.U
        inDecode.loopOutMode := 1.U
        inDecode.group := 4.U
        inDecode.loopCount := loopCountDP4
        inDecode.loopLastSz := loopLeftDP4Sz4
    }

    // 根据解码的输入输出循环模式，给定 Dim1 Stride
    inDecode.BDim1Stride := Mux(inDecode.loopInMode === 0.U,  io.cmdIn.bits.csr.Src0Dim1Stride, io.cmdIn.bits.csr.Src1Dim1Stride)
    inDecode.EDim1Stride := Mux(inDecode.loopOutMode === 0.U, io.cmdIn.bits.csr.Src0Dim1Stride, io.cmdIn.bits.csr.Src1Dim1Stride)

    // 内部循环生成机制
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
            Mux(inDecode.loopInMode === 0.U, io.cmdIn.bits.baseA + (params.vecBytes / 2).U, io.cmdIn.bits.baseB),
            // 输出地址 C
            io.cmdIn.bits.baseC,
            // 输出地址 E
            Mux(inDecode.loopOutMode === 0.U, io.cmdIn.bits.baseC + (params.vecBytes / 2).U, io.cmdIn.bits.baseB)
        ),
        // Strides
        // 输入地址-输出地址-hi-wi
        Seq(
            // C
            Seq(params.vecBytes.U, params.vecBytes.U, params.vecBytes.U, 0.U, 0.U),
            // W == Dim1
            Seq(cmd.csr.Src0Dim1Stride, cmd.csr.DstDim1Stride, cmd.csr.Src1Dim1Stride, 0.U, cmd.csr.strideW),
            // H == Dim2
            Seq(cmd.csr.Src0Dim2Stride, cmd.csr.DstDim2Stride, cmd.csr.Src1Dim2Stride, cmd.csr.strideH, 0.U),
            // N == Dim3
            Seq(cmd.csr.Src0Dim3Stride, cmd.csr.DstDim3Stride, cmd.csr.Src1Dim3Stride, 0.U, 0.U),
        )
    )

}
