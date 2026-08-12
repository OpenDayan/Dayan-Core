package rvtng.network

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.utils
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
        private val layerCount = idxWidth
        require(N >= 2, "Shuffle requires N >= 2")
        require((N & (N - 1)) == 0, "Shuffle requires power-of-two laneWidth")
        //译码
        val control = Wire(Vec(layerCount, Vec(N / 2, UInt(2.W))))
        val isBroadcast = io.opcode(2, 1) === "b10".U
        val isRor = io.opcode(2, 1) === "b01".U
        val isCompress = io.opcode(2, 1) === "b11".U
        for(stage <- 0 until layerCount) {
            val selectBit = io.amount(stage)
            for(sw <- 0 until N / 2) {
              control(stage)(sw) := Cat(isBroadcast, selectBit)
            }
        }
        val generatedControl = Mux(
            isCompress,
            ButterFlyControlLUT.compress(N, io.amount),
            Mux(isRor, ButterFlyControlLUT.ror(N, io.amount), control.asUInt)
        )
        //butterfly
        val core = Module(new ButterflyNet(gen, params.laneWidth))
        core.io.inValid := io.inValid
        core.io.in := io.rs
        core.io.inControl := generatedControl
        //输出重排
        private def bitReverse(x: Int, width: Int): Int = {
            var v = x
            var r = 0
            for (_ <- 0 until width) {
              r = (r << 1) | (v & 1)
              v = v >> 1
            }
            r
        }
        for (i <- 0 until N) {
            io.out(i) := core.io.out(bitReverse(i, idxWidth))
        }
        io.outValid := core.io.outValid
    }
