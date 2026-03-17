package rvtng.neovec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.uram._

class VecLduCmd(params: VecParams) extends Bundle {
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

// 负责加载一组输入数据
class VecLDU(params: VecParams) extends Module {
    private val uramPort = params.vecBytes / 8
    private val uramPortPerChannel = params.uramPortPerChannel
    private val uramChannel = uramPort / uramPortPerChannel
    val io = IO(new Bundle{
        // URAM 接口
        val uramReq  = Vec(uramPort, Decoupled(new AdvURAMReq(params.uramAddrBits, 0, 64)))
        val uramResp = Flipped(Vec(uramChannel, Decoupled(Vec(uramPortPerChannel,new AdvURAMResp(params.uramAddrBits, 0, 64)))))
        // 指令接口
        val cmdIn = Flipped(Decoupled(new VecLduCmd(params)))
        // 数据输出接口 (偷偷转为 32b， 反正我们主要数据类型是 fp32，方便测试)
        val data = Decoupled(Vec(params.vecBytes / 4, UInt(32.W)))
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
        // 注意，这里的 sz 是实际访存尺寸 - 1
        val sz = UInt(log2Ceil(params.vecBytes).W)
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
    cmdOut.bits.sz := advance
    
    /* Part.2: 请求多通道互锁机制 */
    io.uramReq.zipWithIndex.foreach {
        case(p, idx) =>
            p.valid := cmdOut.fire
            p.bits.address := SwizzleAddr(cmdOut.bits.addr + (idx * 8).U, cmdOut.bits.swizzleMBS)
            p.bits.id := DontCare
            p.bits.byteEnable := 255.U
    }
    cmdOut.ready := VecInit(io.uramReq.map(iter => iter.ready)).reduceTree(_ & _)

    /* Part.3: 响应多通道互锁机制 */
    val glbRespRdy = VecInit(io.uramResp.map(i => i.ready)).reduceTree(_ & _)
    io.data := VecInit(io.uramResp.map(i => VecInit(i.bits.map(j => j.data)))).asTypeOf(io.data)
    io.uramResp.foreach {
        iter =>
            iter.ready := glbRespRdy
    }
}

