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
    class OutputBundle(val addrBits: Int, val numBases: Int) extends Bundle {
        val addrs = Vec(numBases, UInt(addrBits.W))  // M个输出地址
        val last  = Bool()                             // 是否是最后一个地址
    }

    // apply函数：生成状态机逻辑
    // 参数：
    //   inFire:       输入触发信号（开始/初始化状态机）
    //   outFire:      输出消费信号（移动到下一个地址）
    //   initBases:    初始化时的M个基地址
    //   control:      控制信号（dims, strides），保持不变
    // 返回：
    //   OutputBundle: 包含当前地址和last信号
    def apply(
        inFire: Bool,
        outFire: Bool,
        initBases: Seq[UInt],
        control: ControlBundle
    ): OutputBundle = {
        val addrBits = control.addrBits
        val dimBits = control.dimBits
        val numDims = control.numDims
        val numBases = initBases.length

        val output = Wire(new OutputBundle(addrBits, numBases))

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

    // 简化版本的apply，直接传入各个参数而不是ControlBundle
    def apply(
        inFire: Bool,
        outFire: Bool,
        initBases: Seq[UInt],
        dims: Seq[UInt],
        strides: Seq[Seq[UInt]]
    ): OutputBundle = {
        require(dims.length >= 1, "must have at least 1 dimension")
        require(initBases.length >= 1, "must have at least 1 base address")
        require(strides.length == initBases.length, s"strides length ${strides.length} must match bases length ${initBases.length}")
        strides.foreach(s => require(s.length == dims.length, s"each stride seq must have same length as dims (${dims.length})"))

        val addrBits = initBases.head.getWidth
        val dimBits = dims.head.getWidth
        val numDims = dims.length
        val numBases = initBases.length

        val control = Wire(new ControlBundle(addrBits, dimBits, numDims, numBases))
        control.dims := VecInit(dims)
        for (b <- 0 until numBases) {
            control.strides(b) := VecInit(strides(b))
        }

        apply(inFire, outFire, initBases, control)
    }
}


// 测试用的四维循环生成器Wrapper
class LoopGeneratorTestTop extends Module {
    val io = IO(new Bundle {
        val inFire = Input(Bool())
        val outFire = Input(Bool())
        val initBases = Input(Vec(2, UInt(32.W)))
        val dims = Input(Vec(4, UInt(20.W)))
        val strides_0 = Input(Vec(4, UInt(32.W)))
        val strides_1 = Input(Vec(4, UInt(32.W)))
        val addrs = Output(Vec(2, UInt(32.W)))
        val last = Output(Bool())
    })

    val control = Wire(new LoopGenerator.ControlBundle(32, 20, 4, 2))
    control.dims := io.dims
    control.strides(0) := io.strides_0
    control.strides(1) := io.strides_1

    val loopOut = LoopGenerator(io.inFire, io.outFire, io.initBases, control)

    io.addrs := loopOut.addrs
    io.last := loopOut.last
}

object LoopGeneratorTestTop extends App {
  ChiselStage.emitSystemVerilog(
    new LoopGeneratorTestTop,
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "-preserve-aggregate=vec",
      "--split-verilog",
      "-o=generated/LoopGeneratorTestTop"
    )
  )
}

