package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._

class VecStuCmd(params: VecParams) extends Bundle {
    // 起始地址
    val baseAddr = UInt(params.uramAddrBits.W)
    // Dim 数组及 Stride 数组，来自配置寄存器
    // 注意：dim0 经过变化，原始 dim0 为元素个数，这里变化为访存 Bytes 数
    val dim0 = UInt(20.W)
    val dim1 = UInt(20.W)
    val dim2 = UInt(20.W)
    val dim3 = UInt(20.W)
    val stride1 = UInt(params.uramAddrBits.W)
    val stride2 = UInt(params.uramAddrBits.W)
    val stride3 = UInt(params.uramAddrBits.W)
    val swizzleMBS = UInt(24.W) // 负责配置执行 Swizzle 的参数
}

// 负责存储一组输出数据
class VecSTU(params: VecParams) extends Module {
    private val uramPort = params.vecBytes / 8
    private val uramPortPerChannel = params.uramPortPerChannel
    private val uramChannel = uramPort / uramPortPerChannel
    val io = IO(new Bundle{
        // URAM 接口
        // ID(0) 用于标记最后一条提交
        // ID(1) 用于标记最后一个通道的提交
        val uramReq  = Vec(uramPort, Decoupled(new AdvURAMReq(params.uramAddrBits, 2, 64)))
        val uramWData = Output(Vec(uramPort, UInt(64.W)))
        val uramResp = Flipped(Vec(uramChannel, Decoupled(Vec(uramPortPerChannel,new AdvURAMWResp(params.uramAddrBits, 2, 64)))))
        // 指令接口
        val cmdIn = Flipped(Decoupled(new VecStuCmd(params)))
        // 数据输出接口 (偷偷转为 32b， 反正我们主要数据类型是 fp32，方便测试)
        val data = Flipped(Decoupled(Vec(params.vecBytes / 4, UInt(32.W))))
        // 指令完成接口
        val cmdFinish = Output(Bool())
    })

    /* Part.1: 地址计算状态机，负责产生 uramReq */
    // 当前正在处理任务的信号
    val valid = RegInit(0.B)
    // 下一拍开始可以接受新请求
    val finish = WireDefault(0.B)
    // Valid 维护
    when(io.cmdIn.fire) {
        valid := 1.B
    }.elsewhen(finish) {
        valid := 0.B
    }
    io.cmdIn.ready := finish | !valid
    val cmd = RegEnable(io.cmdIn.bits, io.cmdIn.fire)

    // 内部 URAM 请求发送信号
    val cmdOut = Wire(DecoupledIO(new Bundle {
        val addr = UInt(params.uramAddrBits.W)
        val swizzleMBS = UInt(24.W)
        // 注意，这里的 szMinus1 是实际访存尺寸 - 1
        val szMinus1 = UInt(log2Ceil(params.vecBytes).W)
    }))

    // 当前处理的状态记录
    val curDim3 = Reg(UInt(20.W))
    val curAddr3 = Reg(UInt(params.uramAddrBits.W))
    val nxtAddr3 = curAddr3 + cmd.stride3
    val curDim2 = Reg(UInt(20.W))
    val curAddr2 = Reg(UInt(params.uramAddrBits.W))
    val nxtAddr2 = curAddr2 + cmd.stride2
    val curDim1 = Reg(UInt(20.W))
    val curAddr1 = Reg(UInt(params.uramAddrBits.W))
    val nxtAddr1 = curAddr1 + cmd.stride1
    val curDim0 = Reg(UInt(20.W))
    val curAddr0 = Reg(UInt(params.uramAddrBits.W))
    val nxtAddr0 = curAddr0 + advance

    // 维度边界条件
    val lastDim3 = curDim3 === cmd.dim3
    val lastDim2 = curDim2 === cmd.dim2
    val lastDim1 = curDim1 === cmd.dim1
    val leftBytesMinus1 = (cmd.dim0 -& curDim0).asSInt
    val advance = Mux(leftBytesMinus1 > params.vecBytes.S,
    params.vecBytes.U,
    leftBytesMinus1(19, 0).asUInt + 1.U)
    val lastDim0 = leftBytesMinus1 === (-1).S
    // val lastDim0 = curDim0 <= cmd.dim0

    // 主要状态及逻辑
    when(io.cmdIn.fire) {
        curDim3 := 0.U
        curDim2 := 0.U
        curDim1 := 0.U
        curDim0 := 0.U
        curAddr0 := io.cmdIn.bits.baseAddr
        curAddr1 := io.cmdIn.bits.baseAddr
        curAddr2 := io.cmdIn.bits.baseAddr
        curAddr3 := io.cmdIn.bits.baseAddr
    }.elsewhen(cmdOut.fire) {
        when(lastDim0) {
            // Dim0 的一轮遍历结束
            curDim0 := 0.U
            when(lastDim1) {
                // Dim1 的一轮遍历结束
                curDim1 := 0.U
                when(lastDim2) {
                    // Dim2 的一轮遍历结束
                    curDim2 := 0.U
                    when(lastDim3) {
                        // Dim3 的一轮遍历结束
                        finish := 1.B
                    }.otherwise {
                        curDim3 := curDim3 + 1.U // 增加 dim3 计数器
                        curAddr3 := nxtAddr3     // 更新 dim3 及以下的基地址
                        curAddr2 := nxtAddr3
                        curAddr1 := nxtAddr3
                        curAddr0 := nxtAddr3
                    }
                }.otherwise {
                    curDim2 := curDim2 + 1.U // 增加 dim2 计数器
                    curAddr2 := nxtAddr2     // 更新 dim2 及以下的基地址
                    curAddr1 := nxtAddr2
                    curAddr0 := nxtAddr2
                }
            }.otherwise {
                curDim1 := curDim1 + 1.U // 增加 dim1 计数器
                curAddr1 := nxtAddr1     // 更新 dim1 及以下的基地址
                curAddr0 := nxtAddr1
            }
        }.otherwise {
            curDim0 := curDim0 + advance // 增加 dim0 计数器
            curAddr0 := nxtAddr0         // 更新 dim0 基地址
        }
    }

    // 生成总命令
    cmdOut.valid := valid
    cmdOut.bits.addr := curAddr0
    cmdOut.bits.swizzleMBS := cmd.swizzleMBS
    cmdOut.bits.szMinus1 := advance
    
    // 将 sz 映射到有效位图
    val cmdVld = VecInit.tabulate(uramPort + uramPortPerChannel)(idx => (cmdOut.bits.szMinus1 >= (idx * 8).U))
    val cmdByteEnable = VecInit.tabulate(uramPort * 8)(byteIdx => (cmdOut.bits.szMinus1 >= byteIdx.U)).asUInt

    /* Part.2: 请求多通道互锁机制 */
    io.uramWData := io.data.asTypeOf(io.uramWData)
    io.uramReq.zipWithIndex.foreach {
        case(p, idx) =>
            val sz = cmdOut.bits.szMinus1
            p.valid := cmdOut.fire & cmdVld(idx)
            p.bits.address := SwizzleAddr(cmdOut.bits.addr + (idx * 8).U, cmdOut.bits.swizzleMBS)
            p.bits.byteEnable := cmdByteEnable(8 * idx + 7, idx)
            // Note: Last Channel, Not Last Port!
            val channelFirstIdx = (idx / uramPortPerChannel) * uramPortPerChannel
            p.bits.id(1) := cmdVld(channelFirstIdx) & !cmdVld(channelFirstIdx + uramPortPerChannel)
            p.bits.id(0) := lastDim0 & lastDim1 & lastDim2 & lastDim3
    }
    cmdOut.ready := VecInit(io.uramReq.map(iter => iter.ready)).reduceTree(_ & _)

    /* Part.3: 跟踪指令完成情况 */
    /* 原理: 统计每个通道 OnTheFly 的请求数， */
    val respQ = VecInit.tabulate(uramChannel)(c => {
        val q = Module(new Queue(Bool(), 2)).io
        q.enq.bits := io.uramResp(c).bits(0).id(1)
        io.uramResp(c).ready := q.enq.ready
        q.enq.valid := io.uramResp(c).bits(0).id(0) && io.uramResp(c).fire
        q.deq
    })
    
    // 检查 finish 条件，并弹出
    val allVld = Wire(Vec(uramChannel, Bool()))
    allVld(0) := respQ(0).valid
    for(c <- 1 until uramChannel) {
        allVld(c) := allVld(c-1) & respQ(c).valid
    }
    val finishHit = Wire(Vec(uramChannel, Bool()))
    io.cmdFinish := finishHit.reduceTree(_ | _)
    for(c <- 0 until uramChannel) {
        val finishAlreadyHit = VecInit(finishHit.slice(0, c)).reduceTree(_ | _)
        finishHit(c) := allVld(c) & respQ(c).bits
        respQ(c).ready := finishHit(c) & !finishAlreadyHit
    }
}

