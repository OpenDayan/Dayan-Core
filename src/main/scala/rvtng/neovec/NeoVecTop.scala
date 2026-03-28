package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._

case class VecParams(
    vecBytes: Int = 64,
    uramAddrBits: Int = 24,
    uramPortPerChannel: Int = 4,
    tcsrBanks: Int = 8,
    genCounts: Int = 4
) {
    val lane32Count = vecBytes / 4
    val log2Lane32Count = log2Ceil(vecBytes / 4)
    val log2GenCounts = log2Ceil(genCounts)
}

class VecALUCmd(params: VecParams) extends Bundle {
    val op = UInt(6.W)
    val dt = UInt(8.W)
    val is_elemwise = Bool()
    val is_convert = Bool()
    val is_sfu = Bool()
    val is_reduce = Bool()
    val is_pool = Bool()
    // 仅在 Reduce / Pool 操作中有效
    //    Reduce: 是否在计算前清零 B 输入最后一个 Lane (标量累加器寄存器)
    //    Pool:   是否在计算前清零 B 输入向量的所有车道
    val clear = Bool()

    // 当某一个请求的最后一个 ALU 命令进入写回队列后，VecCtrl 门控更新，开始接受下一条指令
    val last = Bool()

    // 输入 A 的有效车道数 - 1
    val readALane = UInt(params.log2Lane32Count.W)

    // 结果是否需要写回 B 寄存器
    val writeB = Bool()

    // 是否需要读取寄存器 A
    val readA = Bool()
    // 是否需要读取寄存器 B
    val readB = Bool()

    // 用于 Pool 和 Reduce 操作的额外控制信号，指示额外 A 输入的生成值
    val idxBase = UInt(32.W)
}

class VecLSUCmd(params: VecParams) extends Bundle {
    // 仅在 Reduce / Pool 操作中有效
    // - 表示该 Load 是否来自 ALU 的结果
    val is_alu = Bool()
    val addr = UInt(params.uramAddrBits.W)
    val swizzleMBS = UInt(24.W) // 负责配置执行 Swizzle 的参数
    // 注意，这里的 sz 是实际访存尺寸 - 1
    val sz = UInt(log2Ceil(params.vecBytes).W)

    // 当某一个请求的最后一个 STORE 命令完成后，Scoreboard 逻辑更新，标记着指令执行流程结束
    val last = Bool()
}

class VecCmd(params: VecParams) extends Bundle {
    val alu = new VecALUCmd(params)
    val ldA = Valid(new VecLSUCmd(params))
    val ldB = Valid(new VecLSUCmd(params))
    val stC = Valid(new VecLSUCmd(params))
}
