package rvtng.neovec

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
  // PipeCtrlIn
  val stall: Bool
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
        val stall = Input(Bool()) // Stall Control
        val inValid = Input(Bool())
        val inOp = Input(UInt(params.opWidth.W))
        val a = Input(Vec(N, UInt(params.dataWidth.W))) // Reduce / Input0
        val b = Input(Vec(N, UInt(params.dataWidth.W))) // Accumulator / Input1
        val outValid = Output(Bool())
        val outOp = Output(UInt(params.opWidth.W))
        val outReduce = Output(Bool())
        val c = Output(Vec(N, UInt(params.dataWidth.W)))
    })

    // 有效信号及控制信号处理（移位寄存器）
    private val ctrl = Seq.tabulate(latency + 1)(idx => Wire(Valid(UInt((1 + params.opWidth).W))))
    ctrl(0).valid := io.inValid
    ctrl(0).bits := Cat(io.reduce.asUInt, io.inOp)
    for(i <- 1 until (latency + 1)) {
        val r = RegInit(0.U.asTypeOf(Valid(Bool())))
        when(!io.stall) {
            r := ctrl(i-1)
        }
        ctrl(i) := r
    }

    // 输出级流水，最后一级流水
    private val oCtrl = ctrl(latency)

    // 生成内部运算器
    private val ops:Seq[OP] = Seq.tabulate(N) { idx =>
        Module(genOP())
    }
    require(params.latency == ops(0).latency)

    // 广播控制输入
    ops.zipWithIndex.foreach { case (exec, idx) => {
        exec.stall := io.stall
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
        p := Mux((oCtrl.bits(params.opWidth) || (fixedMode == 2).B) && (fixedMode != 1).B, ops(i).c, ops(normIdx).c)
    }}
    io.outValid := oCtrl.valid
    io.outOp := oCtrl.bits(params.opWidth - 1, 0)
    io.outReduce := oCtrl.bits(params.opWidth)
}


