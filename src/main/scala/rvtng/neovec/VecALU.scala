package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._

/* 这个模块中，实际例化了多个运算器单元，并根据输入问题规模，自动执行：
    - LDA、LDB 队列弹出操作
    - LDB 队列压入操作（Reduce 操纵）
    - ST 队列压入操作
    - 数据 Padding 操作
    - ALU 周期控制操作
*/
class VecALU(params: VecParams) extends Module {
    
}

