package rvtng.flexvec

import chisel3._
import chisel3.util._
import xs.utils.sram._
import xs.utils.mbist.MbistPipeline

class SparseMemReq(params: VecParams) extends Bundle {
    val baseAddr = UInt(params.sparsememAddrBits.W)
    val offset = Vec(params.laneWidth, UInt(params.sparsememAddrBits.W))
    val op = UInt(6.W)
    val mask = UInt(params.laneWidth.W)
    val inData = Vec(params.laneWidth, UInt(32.W))
}
class SparseMemResp(params: VecParams) extends Bundle {
    val outData = Vec(params.laneWidth, UInt(32.W))
}

object SparseMemOp {
    val sm2v   = 0.U(6.W)
    val v2sm   = 1.U(6.W)
    val intAdd = 2.U(6.W)
    val intAnd = 3.U(6.W)
    val intOr  = 4.U(6.W)
    val intXor = 5.U(6.W)
  }
object SparseMemState extends ChiselEnum {
    val sIdle, sDispatch, sRead, sWrite, sResp = Value
}
import SparseMemState._
class SparseMem (params: VecParams) extends Module{
    val req = IO(Flipped(Decoupled(new SparseMemReq(params))))
    val resp = IO(Decoupled(new SparseMemResp(params)))


    private val bankCount = params.sparseBankCount
    private val entriesPerBank = params.sparseEntriesPerBank
    private val wordBytes = params.sparseWordBytes

    private val bankBits = log2Ceil(bankCount)
    private val rowBits = log2Ceil(entriesPerBank)
    private val wordAddrBits = bankBits + rowBits
    
    //构建bank组
    val banks = Seq.tabulate(bankCount) { b =>
        Module(new SRAMTemplate(
            gen = UInt((wordBytes * 8).W),
            set = entriesPerBank,
            way = 1,
            singlePort = true,
            holdRead = false,
            hasMbist = true,
            useBitmask = false
            ))
    }
    MbistPipeline.PlaceMbistPipeline(1, "VecSparseMem", true)
    //确定访问地址
    val fullAddr = Wire(Vec(params.laneWidth, UInt(params.sparsememAddrBits.W)))
    val wordAddr = Wire(Vec(params.laneWidth, UInt(wordAddrBits.W)))
    val bankIdx = Wire(Vec(params.laneWidth, UInt(bankBits.W)))
    val rowIdx = Wire(Vec(params.laneWidth, UInt(rowBits.W)))
    for (i <- 0 until params.laneWidth) {
        fullAddr(i) := req.bits.baseAddr + req.bits.offset(i)
        wordAddr(i) := fullAddr(i)(wordAddrBits - 1, 0)
        bankIdx(i) := wordAddr(i)(bankBits - 1, 0)
        rowIdx(i) := wordAddr(i)(wordAddrBits - 1, bankBits)
    }

    val state = RegInit(sIdle)
    // 保存当前正在处理的一条 vector sparse 请求
    val reqReg = Reg(new SparseMemReq(params))
    val bankIdxReg = Reg(Vec(params.laneWidth, UInt(bankBits.W)))
    val rowIdxReg = Reg(Vec(params.laneWidth, UInt(rowBits.W)))

    // pendingMask(i)=1 表示 lane i 的数据处理/输出还没完成；后面处理过程中，每完成一个 lane，就要清掉：pendingMask(lane) := false.B
    val pendingMask = RegInit(0.U(params.laneWidth.W))
    //保存输出信息
    val outReg = Reg(Vec(params.laneWidth, UInt(32.W)))
    

    // bankLaneMask(b)(i)=1 表示 lane i 当前 pending 且属于 bank b
    val bankLaneMask = Wire(Vec(bankCount, UInt(params.laneWidth.W)))
    for (b <- 0 until bankCount) {
        bankLaneMask(b) := VecInit.tabulate(params.laneWidth) { i =>
            pendingMask(i) && bankIdxReg(i) === b.U
        }.asUInt
    }
    //选择出 bank处理的lane请求是哪一个 处理完这个会在 bankLaneMask 中清空表项
    val bankHasReq = Wire(Vec(bankCount, Bool()))
    val bankSelLaneOH = Wire(Vec(bankCount, UInt(params.laneWidth.W)))
    val bankSelLane = Wire(Vec(bankCount, UInt(log2Ceil(params.laneWidth).W)))
    for (b <- 0 until bankCount) {
        bankHasReq(b) := bankLaneMask(b).orR
        bankSelLaneOH(b) := PriorityEncoderOH(bankLaneMask(b))
        bankSelLane(b) := OHToUInt(bankSelLaneOH(b))
    }
    // 找到 与当前bank 选择的lane的row 相同的lane的请求
    val bankSameRowMask = Wire(Vec(bankCount, UInt(params.laneWidth.W)))
    for (b <- 0 until bankCount) {
        val repRow = rowIdxReg(bankSelLane(b))

        bankSameRowMask(b) := VecInit.tabulate(params.laneWidth) { i =>
            pendingMask(i) &&
            bankIdxReg(i) === b.U &&
            rowIdxReg(i) === repRow
            }.asUInt
    }

    //保存 bank访问的数据
    val bankLaneReg = Reg(Vec(bankCount, UInt(log2Ceil(params.laneWidth).W)))
    val bankRowReg = Reg(Vec(bankCount, UInt(rowBits.W)))
    val bankDataReg = Reg(Vec(bankCount, UInt(32.W)))
    //  bankLaneGroupMaskReg(b)(i)=1 表示 lane i 属于 bank b 本轮处理的同 row group
    val bankLaneGroupMaskReg = Reg(Vec(bankCount, UInt(params.laneWidth.W)))

    // 保存哪些bank的请求还在等待握手
    val bankReadReqPending = RegInit(VecInit(Seq.fill(bankCount)(false.B)))
    //哪些 bank 的读请求已经 fire 了，但读数据还没回来
    val bankReadRespPending = RegInit(VecInit(Seq.fill(bankCount)(false.B)))
    //每个 bank 是否还有一个 write request 没有成功 fire
    val bankWriteReqPending = RegInit(VecInit(Seq.fill(bankCount)(false.B)))
    //原子计算中间结果 
    val atomicWriteDataReg = Reg(Vec(bankCount, UInt(32.W)))
    def atomicCalc(oldData: UInt, operand: UInt): UInt = {
        MuxLookup(reqReg.op, oldData)(Seq(
            SparseMemOp.intAdd -> (oldData + operand),
            SparseMemOp.intAnd -> (oldData & operand),
            SparseMemOp.intOr  -> (oldData | operand),
            SparseMemOp.intXor -> (oldData ^ operand)
        ))
    }
    def reduceGroupOperand(groupMask: UInt): UInt = {
        val addVal = VecInit.tabulate(params.laneWidth) { i =>
            Mux(groupMask(i), reqReg.inData(i), 0.U(32.W))
        }.reduce(_ + _)

        val andVal = VecInit.tabulate(params.laneWidth) { i =>
            Mux(groupMask(i), reqReg.inData(i), Fill(32, 1.U))
        }.reduce(_ & _)

        val orVal = VecInit.tabulate(params.laneWidth) { i =>
            Mux(groupMask(i), reqReg.inData(i), 0.U(32.W))
        }.reduce(_ | _)

        val xorVal = VecInit.tabulate(params.laneWidth) { i =>
            Mux(groupMask(i), reqReg.inData(i), 0.U(32.W))
        }.reduce(_ ^ _)

        MuxLookup(reqReg.op, 0.U)(Seq(
            SparseMemOp.intAdd -> addVal,
            SparseMemOp.intAnd -> andVal,
            SparseMemOp.intOr  -> orVal,
            SparseMemOp.intXor -> xorVal
        ))
  }
    // 这里先粗略判断请求类型，具体编码后面再替换
    val isLoad = reqReg.op === SparseMemOp.sm2v
    val isStore = reqReg.op === SparseMemOp.v2sm

    val isAtomicAdd = reqReg.op === SparseMemOp.intAdd
    val isAtomicAnd = reqReg.op === SparseMemOp.intAnd
    val isAtomicOr  = reqReg.op === SparseMemOp.intOr
    val isAtomicXor = reqReg.op === SparseMemOp.intXor

    val isAtomic = isAtomicAdd || isAtomicAnd || isAtomicOr || isAtomicXor
    //设置默认值
    for (b <- 0 until bankCount) {
        banks(b).io.r.req.valid := false.B
        banks(b).io.r.req.bits.setIdx := 0.U

        banks(b).io.w.req.valid := false.B
        banks(b).io.w.req.bits.setIdx := 0.U
        banks(b).io.w.req.bits.data := VecInit(Seq.fill(1)(0.U((wordBytes * 8).W)))
    }
    req.ready := state === sIdle
    resp.valid := state === sResp
    resp.bits.outData := outReg
   

    
    switch(state) {
        is(sIdle) {
            when(req.fire) {
                reqReg := req.bits
                pendingMask := req.bits.mask
                outReg := req.bits.inData
    
                for (i <- 0 until params.laneWidth) {
                    bankIdxReg(i) := bankIdx(i)
                    rowIdxReg(i) := rowIdx(i)
                }
    
                when(req.bits.mask === 0.U) {
                    state := sResp
                }.otherwise {
                    state := sDispatch
                }
            }
        }
    
        is(sDispatch) {
            for (b <- 0 until bankCount) {
                bankLaneReg(b) := bankSelLane(b)
                bankRowReg(b) := rowIdxReg(bankSelLane(b))
                bankDataReg(b) := reqReg.inData(bankSelLane(b))
                bankLaneGroupMaskReg(b) := bankSameRowMask(b)
                bankReadReqPending(b) := bankHasReq(b) && (isLoad || isAtomic)
                bankReadRespPending(b) := false.B
                bankWriteReqPending(b) := bankHasReq(b) && isStore
                
            }
          // 这里根据 op 决定下一步访问类型
            when(!bankHasReq.asUInt.orR) {
                    state := sResp
                }.elsewhen(isLoad || isAtomic) {
                    state := sRead
                }.elsewhen(isStore) {
                    state := sWrite
                }.otherwise {
                    state := sResp
                }
        }
    
        is(sRead) {
            //这四个适用于 跳转判断 必须在下一拍（nextxxx）没有 ReadReq 也没有ReadResp 才说明我的所有的读请求发送了 所有的读数据回来了 可以准备写回了
            val readReqFireMask = VecInit.tabulate(bankCount) { b =>
                banks(b).io.r.req.fire
            }.asUInt
            val nextReadReqPending = bankReadReqPending.asUInt & ~readReqFireMask

            val readRespFireMask = VecInit.tabulate(bankCount) { b =>
                bankReadRespPending(b) && banks(b).io.r.resp.valid
            }.asUInt
            val nextReadRespPending = (bankReadRespPending.asUInt | readReqFireMask) & ~readRespFireMask

            for (b <- 0 until bankCount) {
                banks(b).io.r.req.valid := bankReadReqPending(b)
                banks(b).io.r.req.bits.setIdx := bankRowReg(b)

                when(banks(b).io.r.req.fire) {
                    bankReadReqPending(b) := false.B
                    bankReadRespPending(b) := true.B
                }

                when(bankReadRespPending(b) & banks(b).io.r.resp.valid){
                    val oldData = banks(b).io.r.resp.data(0)
                    for (i <- 0 until params.laneWidth) {
                        when(bankLaneGroupMaskReg(b)(i)) {
                            outReg(i) := oldData
                        }
                    }
                    bankReadRespPending(b) := false.B
                    
                    when(isAtomic) {
                        val groupOperand = reduceGroupOperand(bankLaneGroupMaskReg(b))
                        atomicWriteDataReg(b) := atomicCalc(oldData, groupOperand)
                        bankWriteReqPending(b) := true.B
                    }
                }
            }
            val readRespGroupMask = VecInit.tabulate(bankCount) { b =>
                Mux(
                    bankReadRespPending(b) && banks(b).io.r.resp.valid,
                    bankLaneGroupMaskReg(b),
                    0.U(params.laneWidth.W)
                )
            }.reduce(_ | _)
            when(readRespGroupMask.orR) {
                pendingMask := pendingMask & ~readRespGroupMask
            }
            val nextPendingMask = pendingMask & ~readRespGroupMask
            when(nextReadReqPending === 0.U && nextReadRespPending === 0.U) {
                when(isAtomic) {
                    state := sWrite
                }.elsewhen(nextPendingMask === 0.U) {
                    state := sResp
                }.otherwise {
                    state := sDispatch
                }
            }

        }         

      
    
        is(sWrite) {
            val writeFireMask = VecInit.tabulate(bankCount) { b =>
                banks(b).io.w.req.fire
            }.asUInt

            val nextWriteReqPending = bankWriteReqPending.asUInt & ~writeFireMask

            val storeWriteDoneGroupMask = VecInit.tabulate(bankCount) { b =>
                Mux(
                    isStore && banks(b).io.w.req.fire,
                    bankLaneGroupMaskReg(b),
                    0.U(params.laneWidth.W)
                )
            }.reduce(_ | _)
            val nextPendingMask = Mux(
                isStore,
                pendingMask & ~storeWriteDoneGroupMask,
                pendingMask
            )
            for (b <- 0 until bankCount) {
                val writeData = Mux(isAtomic, atomicWriteDataReg(b), bankDataReg(b))

                banks(b).io.w.req.valid := bankWriteReqPending(b)
                banks(b).io.w.req.bits.setIdx := bankRowReg(b)
                banks(b).io.w.req.bits.data := VecInit(Seq.fill(1)(writeData))

                when(banks(b).io.w.req.fire) {
                    bankWriteReqPending(b) := false.B
                }
            }
            when(isStore && storeWriteDoneGroupMask.orR) {
                pendingMask := nextPendingMask
            }
            when(nextWriteReqPending === 0.U) {
                when(nextPendingMask === 0.U) {
                    state := sResp
                }.otherwise {
                    state := sDispatch
                }
            }
        }

        is(sResp) {
            when(resp.fire) {
                state := sIdle
                pendingMask := 0.U

                for (b <- 0 until bankCount) {
                    bankReadReqPending(b) := false.B
                    bankReadRespPending(b) := false.B
                    bankWriteReqPending(b) := false.B
                }
            }
        }
  }
}