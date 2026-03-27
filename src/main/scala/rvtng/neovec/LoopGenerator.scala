package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._

// 该模块用于生成用于高维度地址遍历的状态机

object LoopGenerator {
    // 控制信号Bundle，配置后保持不变
    class ControlBundle(val addrBits: Int, val dimBits: Int, val numDims: Int, val numBases: Int) extends Bundle {
        val dims    = Vec(numDims, UInt(dimBits.W))                   // 每个维度的大小 (Dim0是最内层, DimN-1是最外层)
        val strides = Vec(numBases, Vec(numDims, UInt(addrBits.W)))   // 每个base对应的strides
    }

    // 返回的Bundle
    class OutputBundle(val numBases: Int) extends Bundle {
        val addrs: Vec[UInt]
        val last: Bool
    }

    // apply函数：生成状态机逻辑
    // 参数：
    //   inFire:       输入触发信号（开始/初始化状态机）
    //   outFire:      输出消费信号（移动到下一个地址）
    //   dims:         问题规模
    //   stride:       输出地址偏移
    //   initBases:    初始化时的M个基地址
    //   control:      控制信号（dims, strides），保持不变
    def apply(
        inFire: Bool,
        outFire: Bool,
        dims: Seq[UInt],
        strides: Seq[Seq[UInt]],
        initBases: Seq[UInt],
        control: ControlBundle
    ): OutputBundle = {

        val numDims = dims.length
        val numBases = initBases.length

        // 状态寄存器：curDims(d)表示维度d的当前计数 (d=0是最内层，d=numDims-1是最外层)
        val curDims = Reg(Vec(numDims, UInt(dimBits.W)))
        // 状态寄存器：curAddrs(b)(d)表示第b个base在维度d的当前地址
        val curAddrs = Reg(Vec(numBases, Vec(numDims, UInt(addrBits.W))))

        // 每个维度的next地址
        val nxtAddrs = Wire(Vec(numBases, Vec(numDims, UInt(addrBits.W))))
        for (b <- 0 until numBases) {
            for (d <- 0 until numDims) {
                nxtAddrs(b)(d) := curAddrs(b)(d) + control.strides(b)(d)
            }
        }

        // 维度边界条件 (dims输入已经是减1后的值)
        val lastDim = Wire(Vec(numDims, Bool()))
        for (d <- 0 until numDims) {
            lastDim(d) := curDims(d) === control.dims(d)
        }

        // 初始化
        when(inFire) {
            for (d <- 0 until numDims) {
                curDims(d) := 0.U
            }
            for (b <- 0 until numBases) {
                for (d <- 0 until numDims) {
                    curAddrs(b)(d) := initBases(b)
                }
            }
        }.elsewhen(outFire && !output.last) {
            // 优雅的结构化实现：使用递归函数生成嵌套逻辑
            def updateLevel(d: Int): Unit = {
                if (d < numDims) {
                    when(lastDim(d)) {
                        curDims(d) := 0.U
                        updateLevel(d + 1)
                    }.otherwise {
                        curDims(d) := curDims(d) + 1.U
                        for (b <- 0 until numBases) {
                            val newAddr = nxtAddrs(b)(d)
                            for (dd <- 0 to d) {
                                curAddrs(b)(dd) := newAddr
                            }
                        }
                    }
                }
            }

            updateLevel(0)
        }

        // 输出地址是最内层(Dim0)的地址
        for (b <- 0 until numBases) {
            output.addrs(b) := curAddrs(b)(0)
        }

        // 检查是否所有维度都到达最后一个元素
        output.last := VecInit((0 until numDims).map(d => lastDim(d))).reduce(_ && _)

        output
    }
}

