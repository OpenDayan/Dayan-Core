package rvtng.network

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import scala.tools.nsc.doc.html.HtmlTags.B
import chisel3.experimental.prefix

class Compressor(width: Int, Lane: Int) extends Module {
    val io = IO(new Bundle {
        val inValid  = Input(Bool())
        val inMask   = Input(Vec(Lane, Bool()))
        val inInit   = Input(UInt(log2Ceil(Lane + 1).W))
        val in       = Input(Vec(Lane, UInt(width.W)))
        val outValid = Output(Bool())
        val out      = Output(Vec(2 * Lane, UInt(width.W)))
        val outValidCount = Output(UInt(log2Ceil(Lane + 1).W))
    })

    // 输入打一拍
    val in = RegEnable(io.in, io.inValid)

    // 第一拍对输入做 prefix sum
    val prefixPop = Module(new PrefixPop(Lane)).io
    prefixPop.inValid := RegNext(io.inValid, false.B)
    prefixPop.in := RegEnable(io.inMask, io.inValid)
    prefixPop.inInit := RegEnable(io.inInit, io.inValid)

    // 第二拍开始移位
    val sftValid = RegNext(prefixPop.outValid, false.B)
    val sftValue = RegEnable(prefixPop.out, prefixPop.outValid)
    val sftCount = RegEnable(prefixPop.count, prefixPop.outValid)
    val sftIn = RegEnable(in, prefixPop.outValid)

    val sftOut = VecInit(sftIn.zip(sftValue).map{case(data, sft) => {
        val out = WireDefault(0.U.asTypeOf(Vec(2 * Lane, UInt(width.W))))
        out(sft) := data
        out.asUInt
        // (data << (sft * width.U)).asTypeOf(UInt((2 * Lane * width).W))
    }}).reduceTree(_ | _).asTypeOf(Vec(2 * Lane, UInt(width.W)))

    // 第三拍输出
    val outValid = RegNext(sftValid, false.B)
    val out = RegEnable(sftOut, sftValid)
    val outValidCount = RegEnable(sftCount, sftValid)

    io.outValid := outValid
    io.out := out
    io.outValidCount := outValidCount
}

object Compressor extends App {
  ChiselStage.emitSystemVerilog(
    new Compressor(32, 32),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/Compressor"
    )
  )
}
