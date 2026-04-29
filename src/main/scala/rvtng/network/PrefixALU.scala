package rvtng.network

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage

object PrefixAluStage {
    def apply(N: Int): Int = {
        2 * log2Ceil((N + 3) / 3) + 1
    }
}

class PrefixALU[T <: Data, O <: Data](N: Int, opGen: O, dataGen: T, op: (T/*L*/, T/*R*/, O/*OP*/) => T, var pipe: Seq[Boolean], Name: String = "PrefixALU") extends Module {
    override def desiredName: String = Name

    def doPipe(pipe: Seq[Boolean], in: (ValidIO[O], Vec[T])): (ValidIO[O], Vec[T]) = {
        if(pipe.isEmpty) {
            in
        } else if(pipe.head) {
            doPipe(pipe.slice(1, pipe.size), (Pipe(in._1, 1), RegEnable(in._2, in._1.valid)))
        } else {
            doPipe(pipe.slice(1, pipe.size), in)
        }
    }

    val io = IO(new Bundle {
        val opIn = Input(Valid(opGen))
        val in = Input(Vec(N, dataGen))
        val opOut = Output(Valid(opGen))
        val out = Output(Vec(N, dataGen))
    })
    if(N == 2) {
        val (nxtOp, nxtData) = doPipe(pipe.slice(0,1), (io.opIn, VecInit(Seq(io.in(0), op(io.in(0), io.in(1), io.opIn.bits)))))
        io.opOut := nxtOp
        io.out := nxtData
    } else {
        // Input -> Mid Wire
        val midOp = Wire(Valid(opGen))
        val midData = Wire(Vec(N, dataGen))
        // Mid -> Output Wire
        val outOp = Wire(Valid(opGen))
        val outData = Wire(Vec(N, dataGen))
        // Input Layer
        if(true) {
            val (nxtOp, nxtData) = doPipe(pipe.slice(0,1), (io.opIn, VecInit(io.in.zipWithIndex.map{case(in, idx) => {
                if(idx % 2 == 0) {
                    in
                } else {
                    op(io.in(idx - 1), in, io.opIn.bits)
                }
            }})))
            pipe = pipe.slice(1, pipe.size)
            print(s"${Name}: After input layer, pipe is ${pipe}\n")
            midOp := nxtOp
            midData := nxtData
        }
        // Mid Layer
        if(true) {
            val midLayerCount = PrefixAluStage(N / 2)
            val midPipe = pipe.slice(0, midLayerCount)
            print(s"${Name}: Mid pipe is ${midPipe}\n")
            val mid = Module(new PrefixALU(N / 2, opGen, dataGen, op, midPipe, Name + s"P${N/2}"))
            mid.suggestName(s"P${N/2}")
            val (bypassOp, bypassData) = doPipe(midPipe, (midOp, VecInit.tabulate((N + 1)/2)(idx => {
                midData(2 * idx)
            })))
            mid.io.opIn := midOp
            mid.io.in := VecInit.tabulate(N/2)(idx => {
                midData(2 * idx + 1)
            })
            chisel3.assert(mid.io.opOut.valid === bypassOp.valid)
            pipe = pipe.slice(midLayerCount, pipe.size)
            outOp := bypassOp
            outData := VecInit.tabulate(N)(idx => {
                if(idx % 2 == 0) {
                    bypassData(idx / 2)
                } else {
                    mid.io.out(idx / 2)
                }
            })
            print(s"${Name}: After mid layer, pipe is ${pipe}\n")
        }
        // Output Layer
        if(true) {
            require(pipe.size == 1, s"Pipe size should be 1 rather than ${pipe.size} at the output layer.")
            val (nxtOp, nxtData) = doPipe(pipe, (outOp, VecInit(outData.zipWithIndex.map{case(in, idx) => {
                if(idx == 0 || idx % 2 == 1) {
                    in
                } else {
                    op(outData(idx - 1), in, outOp.bits)
                }
            }})))
            io.opOut := nxtOp
            io.out := nxtData
        }
    }
}

object PrefixALU extends App {
  ChiselStage.emitSystemVerilog(
    new PrefixALU(33, UInt(2.W), UInt(32.W), (l: UInt, r: UInt, op: UInt) => l + r, Seq(true, false, false, true, false, false, true, false, true)),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/PrefixALU"
    )
  )
}


