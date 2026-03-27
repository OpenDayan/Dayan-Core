package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

case class UnaryArrayParams(
    val latency: Int = 3,     // 延迟，几拍出结果
    val log2N: Int = 5,       // 输入数量
    val dataWidth: Int = 32,  // 数据位宽
    val opWidth: Int = 2,     // 内部运算器模式控制位宽
) {
    val N = 1 << log2N
}

/*
* 描述：
*    该 Trait 用于定义一类单输入的硬流水运算器模块，接受一个输入，产生一个输出。
*
*/
trait UnaryOpUnit {
  val latency: Int
  // PipeCtrlIn
  val stall: Bool
  // Input
  val inValid: Bool
  val inOp: UInt
  val a: UInt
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

class VecUnaryArray[OP <: Module with UnaryOpUnit](
    params: UnaryArrayParams,
    genOP: () => OP,
    name: String = "UnaryArray"
    ) extends Module {
    override def desiredName: String = name
    private val N = params.N
    private val latency = params.latency
    val io = IO(new Bundle{
        val stall = Input(Bool()) // Stall Control
        val inValid = Input(Bool())
        val inOp = Input(UInt(params.opWidth.W))
        val a = Input(Vec(N, UInt(params.dataWidth.W)))  // Input
        val outValid = Output(Bool())
        val c = Output(Vec(N, UInt(params.dataWidth.W))) // Output
    })

    // 有效信号及控制信号处理（移位寄存器）
    private val ctrl = Seq.tabulate(latency + 1)(idx => Wire(Valid(Bool())))
    ctrl(0).valid := io.inValid
    ctrl(0).bits := 0.B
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

    // 输入控制
    ops.zipWithIndex.foreach { case (exec, idx) => {
        exec.stall := io.stall
        exec.inValid := io.inValid
        exec.inOp := io.inOp
        exec.a := io.a(idx)
        io.c(idx) := exec.c
    }}
    io.outValid := oCtrl.valid
}

