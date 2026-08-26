package rvtng.network

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.vec.VecParams

class Shuffle[T <: Data](
    gen: T,
    params : VecParams,
    Name: String = "Shuffle"
    ) extends Module {
        override def desiredName: String = Name
        val io = IO(new Bundle {
            val inValid = Input(Bool())
            val rs = Input(Vec(params.laneWidth, gen))
            val opcode = Input(UInt(3.W))
            val amount = Input(UInt(log2Ceil(params.laneWidth).W))
            val outValid = Output(Bool())
            val out = Output(Vec(params.laneWidth, gen))
        })
        private val N = params.laneWidth
        private val idxWidth = log2Ceil(N)
        require(N >= 2, "Shuffle requires N >= 2")
        require((N & (N - 1)) == 0, "Shuffle requires power-of-two laneWidth")
        private def bitReverse(x: Int, width: Int): Int = {
            var v = x
            var r = 0
            for (_ <- 0 until width) {
              r = (r << 1) | (v & 1)
              v = v >> 1
            }
            r
        }
        val (generatedControl, isDecompress) = ButterFlyControlLUT(N, io.opcode, io.amount)
        //butterfly
        val core = Module(new ButterflyNet(gen, params.laneWidth))
        core.io.inValid := io.inValid
        for (i <- 0 until N) {
            core.io.in(i) := Mux(isDecompress, io.rs(bitReverse(i, idxWidth)), io.rs(i))
        }
        core.io.inControl := generatedControl
        //输出重排
        val outIsDecompress = ShiftRegister(isDecompress, core.curLatency, false.B, true.B)
        for (i <- 0 until N) {
            io.out(i) := Mux(outIsDecompress, core.io.out(i), core.io.out(bitReverse(i, idxWidth)))
        }
        io.outValid := core.io.outValid
    }
