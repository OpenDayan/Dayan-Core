package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.sfu.SpecialFunctionUnit

/*
* 注意：该模块定义了一种复杂的 FIFO，用于支持特殊 NeoVec 模块中的特殊访问模式。
* 具体来说，
*/
class AdvFIFO extends Module {
    val io = IO(new Bundle {

    })
}
