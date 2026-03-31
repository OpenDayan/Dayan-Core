package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

/*
*    关于 Convert：
* 目前仅支持五种转换模式
* 1. BF16 -> FP32  (A 用于读取输入，C、E 用于连续输出)
* 2. FP32 -> BF16  (A、B 用于读取连续输入，C 用于输出)
* 3. BF16 -> MXFP8 (A、B 用于读取连续输入，C、E 用于非连续输出)
* 4. S32 -> FP32   (A、B 用于读取连续输入，C、E 用于连续输出)
* 5. FP32 -> S32   (A、B 用于读取连续输入，C、E 用于连续输出)
* */

class VecElemReq(params: VecParams) extends Bundle {
    val is_elemwise = Bool()
    val is_sfu = Bool()
    val is_convert = Bool()
    val op = UInt(8.W) // Elem Op, Convert 目标类型
    val dt = UInt(8.W) // Sfu Op, Convert 及 Elem 原始类型
    val csr = new VecCSRStorage
    val baseA = UInt(params.uramAddrBits.W)
    val baseC = UInt(params.uramAddrBits.W)
    val baseE = UInt(params.uramAddrBits.W) // 用于 BF16 -> MXFP8 转换中的额外 Scale 存储
}

/*
*   本模块用于实现 Macro 拓展中，所有对位运算、SFU 运算、Convert 运算的控制逻辑。
* 内部实现分为解码、循环控制、输出控制三部分。解码部分根据指令需求，配置循环变量；循
* 环控制部分根据循环变量执行遍历；输出控制部分根据指令需要和遍历状态，输出控制信号。
* */
class VecElemCtrl(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val cmdIn = Flipped(Decoupled(new VecReduceReq(params)))
        val cmdOut = Decoupled(new VecCmd(params))
    })
}
