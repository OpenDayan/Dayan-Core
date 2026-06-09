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
    })

    // 输入指令队列，2 项
    val instQ = Queue(io.instReq, 2, false, false)

    // 指令解码
    val inst = instQ.bits.instWord
    
}
