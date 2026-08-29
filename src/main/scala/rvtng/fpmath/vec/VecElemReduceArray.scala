package rvtng.fpmath.vec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

case class ElemReduceArrayParams(
    val latency: Int = 3, // 延迟，几拍出结果
    val log2N: Int = 5,   // 输入数量
    val dataWidth: Int = 32,  // 数据位宽
    val opWidth: Int = 2, // 内部运算器模式控制位宽
    val fixedMode: Int = 0, // 指定工作模式， 0 不指定，1 指定 Elementwise，2 指定 Reduce
) {
    val N = 1 << log2N
}

/*
* 描述：
*    该 Trait 用于定义一类双输入的硬流水运算器模块，接受一组输入。
*
*/
trait BinaryOpUnit {
  val latency: Int
  // Input
  val inValid: Bool
  val inOp: UInt
  val a: UInt
  val b: UInt
  // Output
  val outValid: Bool
  val c: UInt
}

/*
* 描述：
*   该模块用于对一组双元运算符的运算器做包装，以使其同时支持双元运算操作及对位运算操作。
*
* 接口：
* 
*/

class VecElemReduceArray[OP <: Module with BinaryOpUnit](
    params: ElemReduceArrayParams,
    genOP: () => OP,
    name: String = "ElemReduceArray"
    ) extends Module {
    override def desiredName: String = name
    private val N = params.N
    private val latency = params.latency
    private val fixedMode = params.fixedMode
    val io = IO(new Bundle{
        val reduce = Input(Bool())
        val inValid = Input(Bool())
        val inOp = Input(UInt(params.opWidth.W))
        val a = Input(Vec(N, UInt(params.dataWidth.W))) // Reduce / Input0
        val b = Input(Vec(N, UInt(params.dataWidth.W))) // Accumulator / Input1
        val outValid = Output(Bool())
        val outReduce = Output(Bool())
        val c = Output(Vec(N, UInt(params.dataWidth.W)))
    })

    // Valid must shift every cycle to clear bubbles. The associated reduce bit
    // only changes for a real transaction, allowing all control-data flops in
    // a stage to share the same clock-gating enable as the arithmetic lanes.
    private val ctrlValid = Wire(Vec(latency + 1, Bool()))
    private val ctrlReduce = Wire(Vec(latency + 1, Bool()))
    ctrlValid(0) := io.inValid
    ctrlReduce(0) := io.reduce
    for (i <- 1 to latency) {
        ctrlValid(i) := RegNext(ctrlValid(i - 1), false.B)
        ctrlReduce(i) := RegEnable(ctrlReduce(i - 1), ctrlValid(i - 1))
    }

    // 生成内部运算器
    private val ops:Seq[OP] = Seq.tabulate(N) { idx =>
        Module(genOP())
    }
    require(params.latency == ops(0).latency)

    // 广播控制输入
    ops.zipWithIndex.foreach { case (exec, idx) => {
        exec.inValid := io.inValid
        exec.inOp := io.inOp
    }}

    // 数据输入处理
    ops.zipWithIndex.foreach { case (exec, i) => {
        if(i < (N/2)) {
            val idx = i
            exec.a := io.a(idx * 2)
            exec.b := Mux((io.reduce || (fixedMode == 2).B) && (fixedMode != 1).B, io.a(idx * 2 + 1), io.b(idx * 2))
        } else {
            val idx = i - (N/2)
            exec.a := Mux((io.reduce || (fixedMode == 2).B) && (fixedMode != 1).B, io.b(idx * 2), io.a(idx * 2 + 1))
            exec.b := io.b(idx * 2 + 1)
        }
    }}

    // 数据输出处理
    io.c.zipWithIndex.foreach { case (p, i) => {
        val normIdx = (i >> 1) + (((i & 1) * N) >> 1)
        // print(i, normIdx)
        p := Mux(
            (ctrlReduce(latency) || (fixedMode == 2).B) && (fixedMode != 1).B,
            ops(i).c,
            ops(normIdx).c
        )
    }}
    io.outValid := ctrlValid(latency)
    io.outReduce := ctrlReduce(latency)
}
