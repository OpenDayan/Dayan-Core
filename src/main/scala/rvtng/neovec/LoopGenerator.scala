package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

// 该模块用于生成用于高维度遍历的状态机
object LoopGenerator {
    // 参数：
    //   inFire:       输入触发信号（开始/初始化状态机）
    //   outFire:      输出消费信号（移动到下一个地址）
    //   dims:         问题规模
    //   inits:        迭代器初始值
    //   strides:      迭代器偏移 [Dims, Strides]
    // Return:
    //   dims, iters, last, lasts
    def apply(
        inFire: Bool,
        outFire: Bool,
        dims: Seq[UInt],
        inits: Seq[UInt],
        strides: Seq[Seq[UInt]]
    ): (MixedVec[UInt], MixedVec[UInt], Bool, Vec[Bool]) = {

        val numDims = dims.length
        val numBases = inits.length

        require(strides.length == numDims)
        strides.foreach(i => require(i.length == numBases))

        // 状态寄存器：curDims(d)表示维度d的当前计数 (d=0是最内层，d=numDims-1是最外层)
        val curDims = Reg(MixedVec(dims.map(_.cloneType)))
        // 状态寄存器：curAddrs(b)(d)表示第b个base在维度d的当前地址
        val curIters = Reg(MixedVec(inits.map(i => Vec(numDims, i.cloneType))))
        val outIters = Wire(MixedVec(inits.map(_.cloneType)))
        outIters := curIters.map(_(0))
        // 每个维度的next地址
        val nxtIters = Wire(MixedVec(inits.map(i => Vec(numDims, i.cloneType))))

        for(b <- 0 until numBases) {
            for(d <- 0 until numDims) {
                nxtIters(b)(d) := curIters(b)(d) + strides(d)(b)
            }
        }

        // 维度边界条件 (dims输入已经是减1后的值)
        val lastDim = VecInit(curDims.zip(dims).map{case(cur, dim) => cur === dim})

        // 初始化
        when(inFire) {
            curDims.foreach(_ := 0.U)
            curIters.zip(inits).foreach{case (cur, init) => cur.foreach(_ := init)}
        }.elsewhen(outFire) {
            def updateLevel(d: Int): Unit = {
                if (d < numDims) {
                    when(lastDim(d)) {
                        curDims(d) := 0.U
                        updateLevel(d + 1)
                    }.otherwise {
                        curDims(d) := curDims(d) + 1.U
                        curIters.zip(nxtIters).foreach{ case (curs, nxts) =>
                            curs.slice(0, d+1).foreach{ cur => cur := nxts(d) }
                        }
                    }
                }
            }
            updateLevel(0)
        }

        (curDims, outIters, lastDim.reduceTree(_ && _), lastDim)
    }
}

// 测试用的四维循环生成器Wrapper
class LoopGeneratorHarness extends Module {
    val io = IO(new Bundle {
        val inFire = Input(Bool())
        val outFire = Input(Bool())
        val dims = Input(MixedVec(UInt(20.W), UInt(21.W), UInt(22.W), UInt(23.W)))
        val strides = Input(Vec(4, (Vec(2, UInt(32.W)))))
        val inits = Input(MixedVec(UInt(32.W), UInt(32.W)))
        val curDims = Output(MixedVec(UInt(20.W), UInt(21.W), UInt(22.W), UInt(23.W)))
        val iters = Output(MixedVec(UInt(32.W), UInt(32.W)))
        val last = Output(Bool())
    })

    val (dims, iters, last, lasts) = LoopGenerator(
        io.inFire,
        io.outFire,
        io.dims,
        io.inits,
        io.strides)

    io.curDims := dims
    io.iters := iters
    io.last := last
}

object LoopGeneratorHarness extends App {
  ChiselStage.emitSystemVerilog(
    new LoopGeneratorHarness,
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/LoopGeneratorHarness"
    )
  )
}
