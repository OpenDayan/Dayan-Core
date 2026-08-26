package rvtng.flexvec

import chisel3._
import chisel3.util._
import rvtng.utils.URAMRange
object VecLSUOp extends ChiselEnum {
    val uramLoad = Value
    val uramStore = Value
    val uramScalarLoad = Value
    val uramScalarStore = Value
    val uramBroadcast = Value
    val sparseLinearLoad = Value
    val sparseLinearStore = Value
    val sparseScalarLoad = Value
    val sparseScalarStore = Value
    val sparseBroadcast = Value
    val scalarBroadcast = Value
    val scalarMove = Value

    val sparseLoad = Value // sm2v
    val sparseStore = Value // v2sm
    val sparseIntAdd = Value
    val sparseIntAnd = Value
    val sparseIntOr = Value
    val sparseIntXor = Value
}

class VecLSUCmd(params: VecParams) extends Bundle {
    private val addrWidth = params.log2MaxThreadCount + params.log2VecRegCount
    val threadId = UInt(math.max(1, log2Ceil(params.maxThreadCount)).W)
    //依赖信息
    val variableId = UInt(math.max(1, log2Ceil(params.vecWriteQueueTrackDepth)).W)
    //sm相关指令
    val op = VecLSUOp()

    val rfWriteAddr = UInt(addrWidth.W)
    val scalarWriteAddr = UInt(3.W)
    val base = UInt(64.W)
    val scalar = UInt(64.W)
    val uramChannelStride = UInt(20.W)

    val mask = UInt(params.laneWidth.W)
    val uramRange = new URAMRange
}
class VecLSURFData(params: VecParams) extends Bundle {
      val vrs1Data = Vec(params.subRegLaneWidth, UInt(32.W))
      val vrs2Data = Vec(params.subRegLaneWidth, UInt(32.W))
  }
class VecLSUInput(params: VecParams) extends Bundle {
      val cmd = new VecLSUCmd(params)
      val rfData = Vec(params.maxVecSubCore, new VecLSURFData(params))
  }
class VecLSUUramReq(params: VecParams) extends Bundle {
    // def lsuIdWidth =log2MaxThreadCount +math.max(1, log2Ceil(vecWriteQueueTrackDepth)) +lsuBeatIdWidth
    val id = UInt(params.lsuIdWidth.W)//id 包含了 threadId + variableId + beatIdx
    val isWrite = Bool()
    val address = UInt(params.uramAddrBits.W)
    val channelStride = UInt(20.W)
    val mask = UInt(params.lsuBeatLaneWidth.W)
    val data = Vec(params.lsuBeatLaneWidth, UInt(32.W))
    val uramRange = new URAMRange
}

class VecLSUUramResp(params: VecParams) extends Bundle {
    val id = UInt(params.lsuIdWidth.W)
    val data = Vec(params.lsuBeatLaneWidth, UInt(32.W))
}

class VecLSUSparseReq(params: VecParams) extends Bundle {
    val id = UInt(params.lsuIdWidth.W)
    val req = new SparseMemReq(params)
}

class VecLSUSparseResp(params: VecParams) extends Bundle {
    val id = UInt(params.lsuIdWidth.W)
    val outData = Vec(params.sparseLaneWidth, UInt(32.W))
}


class VecLSU(params: VecParams) extends Module {
    private val cmdFifoDepth = 4
    val io = IO(new Bundle {
        //从 instquee 译码得到的指令
        val cmd = Flipped(Valid(new VecLSUInput(params)))
        val cmdCredit = Output(UInt(log2Ceil(cmdFifoDepth + 1).W))
        //rf写请求 连接subrf的阻塞写口
        val rfWriteReq = Vec(params.maxVecSubCore, Decoupled(new SubRegfileWriteReq(params)))
        val scalarWriteReq = Decoupled(new VecGroupScalarWriteReq(params))
        //告诉threadctrl 我这个lsu完成了 ，用于 依赖分析放置 有依赖的指令提前issue
        val issueResp = Valid(new VecGroupIssueResp(params))

        //向uram和sparsemem发送的 请求和返回的相应
        val uramReq = Decoupled(new VecLSUUramReq(params))
        val uramResp = Flipped(Decoupled(new VecLSUUramResp(params)))
        val sparseReq = Decoupled(new VecLSUSparseReq(params))
        val sparseResp = Flipped(Decoupled(new VecLSUSparseResp(params)))
    })
    private val cmdQ = Module(new Queue(new VecLSUInput(params), cmdFifoDepth))
    private val cmdCredit = RegInit(cmdFifoDepth.U(log2Ceil(cmdFifoDepth + 1).W))
    private val cmdPush = io.cmd.valid && cmdQ.io.enq.ready
    private val cmdPop = cmdQ.io.deq.fire
    cmdQ.io.enq.valid := io.cmd.valid
    cmdQ.io.enq.bits := io.cmd.bits
    io.cmdCredit := cmdCredit
    when(cmdPush && !cmdPop) {
      cmdCredit := cmdCredit - 1.U
    }.elsewhen(!cmdPush && cmdPop) {
      cmdCredit := cmdCredit + 1.U
    }
    when(io.cmd.valid) {
      assert(cmdQ.io.enq.ready, "VecLSU cmd valid without available credit")
    } 

    private val sIdle :: sSendUram :: sWaitUramResp :: sSendSparse :: sWaitSparseResp :: sWriteRf :: sIssueResp :: Nil = Enum(7)
    private val state = RegInit(sIdle)
    private val active = Reg(new VecLSUInput(params))
    // 当前正在发送的 URAM 或 SparseMem beat。
    private val sendBeat = RegInit(0.U(params.lsuBeatIdWidth.W))
    //每个 URAM beat 的 response 是否已经回来
    private val respDone = RegInit(VecInit(Seq.fill(params.lsuBeatCount)(false.B)))
    //load 返回的uram数据。
    private val respData = Reg(Vec(params.lsuBeatCount, Vec(params.lsuBeatLaneWidth, UInt(32.W))))
    // SparseMem 每拍返回半个向量。
    private val sparseRespData = Reg(Vec(params.sparseBeatCount,
      Vec(params.sparseLaneWidth, UInt(32.W))))
    private val scalarData = Reg(UInt(64.W))
    //rf写完成
    private val rfWriteDone = RegInit(VecInit(Seq.fill(params.maxVecSubCore)(false.B)))
    private val activeIsUramLoad = active.cmd.op === VecLSUOp.uramLoad
    private val activeIsUramStore = active.cmd.op === VecLSUOp.uramStore
    private val activeIsUramScalarLoad = active.cmd.op === VecLSUOp.uramScalarLoad
    private val activeIsUramScalarStore = active.cmd.op === VecLSUOp.uramScalarStore
    private val activeIsUramBroadcast = active.cmd.op === VecLSUOp.uramBroadcast
    private val activeIsSparseLinearLoad = active.cmd.op === VecLSUOp.sparseLinearLoad
    private val activeIsSparseLinearStore = active.cmd.op === VecLSUOp.sparseLinearStore
    private val activeIsSparseScalarLoad = active.cmd.op === VecLSUOp.sparseScalarLoad
    private val activeIsSparseScalarStore = active.cmd.op === VecLSUOp.sparseScalarStore
    private val activeIsSparseBroadcast = active.cmd.op === VecLSUOp.sparseBroadcast
    private val activeIsScalarBroadcast = active.cmd.op === VecLSUOp.scalarBroadcast
    private val activeIsScalarMove = active.cmd.op === VecLSUOp.scalarMove
    private val activeIsBroadcast =
        activeIsUramBroadcast || activeIsSparseBroadcast || activeIsScalarBroadcast
    private val activeIsSparseLoad = active.cmd.op === VecLSUOp.sparseLoad
    private val activeIsSparseStore = active.cmd.op === VecLSUOp.sparseStore

    private val activeIsSparseAtomic =
      active.cmd.op === VecLSUOp.sparseIntAdd ||
      active.cmd.op === VecLSUOp.sparseIntAnd ||
      active.cmd.op === VecLSUOp.sparseIntOr  ||
      active.cmd.op === VecLSUOp.sparseIntXor

    private val activeIsSparse =
        activeIsSparseLinearLoad || activeIsSparseLinearStore ||
            activeIsSparseScalarLoad || activeIsSparseScalarStore ||
            activeIsSparseBroadcast || activeIsSparseLoad || activeIsSparseStore || activeIsSparseAtomic

    private val activeSparseWritesRf =
        activeIsSparseLinearLoad || activeIsSparseLoad || activeIsSparseAtomic
    private val activeWritesScalar =
        activeIsUramScalarLoad || activeIsSparseScalarLoad || activeIsScalarMove
    private val activeIsStore =
        activeIsUramStore || activeIsUramScalarStore ||
            activeIsSparseLinearStore || activeIsSparseScalarStore || activeIsSparseStore
    private val activeUramSingleBeat =
        activeIsUramScalarLoad || activeIsUramScalarStore || activeIsUramBroadcast
    private val activeIsUramScalar = activeIsUramScalarLoad || activeIsUramScalarStore
    private val activeIsSparseScalar = activeIsSparseScalarLoad || activeIsSparseScalarStore
    private def beatMask(mask: UInt, beat: UInt): UInt =
        (mask >> (beat * params.lsuBeatLaneWidth.U))(params.lsuBeatLaneWidth - 1, 0)
    private def beatAddr(base: UInt, beat: UInt, channelStride: UInt): UInt =
        (base + beat * params.uramChannelsPerGroup.U * channelStride)(params.uramAddrBits - 1, 0)
    private def beatId(cmd: VecLSUCmd, beat: UInt): UInt =
        Cat(cmd.threadId, cmd.variableId, beat)
    private def respBeat(id: UInt): UInt =
        id(params.lsuBeatIdWidth - 1, 0)
    private def beatData(data: Vec[UInt], beat: UInt): Vec[UInt] = {
        val dataUInt = data.asUInt
        val beatBits = params.lsuBeatLaneWidth * 32
        val shifted = dataUInt >> (beat * beatBits.U)
        shifted(beatBits - 1, 0).asTypeOf(Vec(params.lsuBeatLaneWidth, UInt(32.W)))
    }
    private def sparseBeatMask(mask: UInt, beat: UInt): UInt =
        (mask >> (beat * params.sparseLaneWidth.U))(params.sparseLaneWidth - 1, 0)
    private def sparseBeatData(data: Vec[UInt], beat: UInt): Vec[UInt] = {
        val beatBits = params.sparseLaneWidth * 32
        val shifted = data.asUInt >> (beat * beatBits.U)
        shifted(beatBits - 1, 0).asTypeOf(Vec(params.sparseLaneWidth, UInt(32.W)))
    }
    private def sparseMemOp(op: VecLSUOp.Type): UInt = {
        val smOp = Wire(UInt(6.W))
        smOp := SparseMemOp.sm2v

        when(op === VecLSUOp.sparseLinearLoad ||
            op === VecLSUOp.sparseScalarLoad ||
            op === VecLSUOp.sparseBroadcast ||
            op === VecLSUOp.sparseLoad) {
            smOp := SparseMemOp.sm2v
        }.elsewhen(op === VecLSUOp.sparseLinearStore ||
            op === VecLSUOp.sparseScalarStore ||
            op === VecLSUOp.sparseStore) {
            smOp := SparseMemOp.v2sm
        }.elsewhen(op === VecLSUOp.sparseIntAdd) {
            smOp := SparseMemOp.intAdd
        }.elsewhen(op === VecLSUOp.sparseIntAnd) {
            smOp := SparseMemOp.intAnd
        }.elsewhen(op === VecLSUOp.sparseIntOr) {
            smOp := SparseMemOp.intOr
        }.elsewhen(op === VecLSUOp.sparseIntXor) {
            smOp := SparseMemOp.intXor
        }

        smOp
    }
    val vrs1Vec = Wire(Vec(params.laneWidth, UInt(32.W)))
    val vrs2Vec = Wire(Vec(params.laneWidth, UInt(32.W)))

    for (s <- 0 until params.maxVecSubCore) {
        for (l <- 0 until params.subRegLaneWidth) {
            val lane = s * params.subRegLaneWidth + l
            vrs1Vec(lane) := active.rfData(s).vrs1Data(l)
            vrs2Vec(lane) := active.rfData(s).vrs2Data(l)
        }
    }
    val loadVec = Wire(Vec(params.laneWidth, UInt(32.W)))
    for (b <- 0 until params.lsuBeatCount) {
        for (l <- 0 until params.lsuBeatLaneWidth) {
            loadVec(b * params.lsuBeatLaneWidth + l) := respData(b)(l)
        }
    }
    val sparseWritebackVec = Wire(Vec(params.laneWidth, UInt(32.W)))
    for (b <- 0 until params.sparseBeatCount) {
        for (l <- 0 until params.sparseLaneWidth) {
            sparseWritebackVec(b * params.sparseLaneWidth + l) := sparseRespData(b)(l)
        }
    }
    //默认值
    for (i <- 0 until params.maxVecSubCore) {
        io.rfWriteReq(i).valid := false.B
        io.rfWriteReq(i).bits := 0.U.asTypeOf(new SubRegfileWriteReq(params))
    }
    io.scalarWriteReq.valid := false.B
    io.scalarWriteReq.bits := 0.U.asTypeOf(new VecGroupScalarWriteReq(params))

    io.issueResp.valid := false.B
    io.issueResp.bits := 0.U.asTypeOf(new VecGroupIssueResp(params))

    io.uramReq.valid := false.B
    io.uramReq.bits := 0.U.asTypeOf(new VecLSUUramReq(params))
    io.uramResp.ready := false.B

    io.sparseReq.valid := false.B
    io.sparseReq.bits := 0.U.asTypeOf(new VecLSUSparseReq(params))
    io.sparseResp.ready := false.B
    
    cmdQ.io.deq.ready := state === sIdle
    switch(state) {
        is(sIdle) {
            when(cmdQ.io.deq.fire) {
                active := cmdQ.io.deq.bits
                sendBeat := 0.U
                respDone := VecInit(Seq.fill(params.lsuBeatCount)(false.B))
                rfWriteDone := VecInit(Seq.fill(params.maxVecSubCore)(false.B))

                when(cmdQ.io.deq.bits.cmd.op === VecLSUOp.uramLoad ||
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.uramStore ||
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.uramScalarLoad ||
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.uramScalarStore ||
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.uramBroadcast) {
                    state := sSendUram
                }.elsewhen(
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseLinearLoad ||
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseLinearStore ||
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseScalarLoad ||
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseScalarStore ||
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseBroadcast ||
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseLoad ||
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseStore ||
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseIntAdd ||
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseIntAnd ||
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseIntOr  ||
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.sparseIntXor
                ) {
                    state := sSendSparse
                }.elsewhen(cmdQ.io.deq.bits.cmd.op === VecLSUOp.scalarBroadcast ||
                    cmdQ.io.deq.bits.cmd.op === VecLSUOp.scalarMove) {
                    state := sWriteRf
                }.otherwise {
                    state := sIssueResp
                }
            }
        }   

        is(sSendUram) {
            io.uramReq.valid := activeIsUramLoad || activeIsUramStore ||
                activeIsUramScalarLoad || activeIsUramScalarStore || activeIsUramBroadcast
            io.uramReq.bits.id := beatId(active.cmd, sendBeat)
            io.uramReq.bits.isWrite := activeIsUramStore || activeIsUramScalarStore
            io.uramReq.bits.address := beatAddr(
                active.cmd.base, sendBeat, active.cmd.uramChannelStride)
            io.uramReq.bits.channelStride := active.cmd.uramChannelStride
            io.uramReq.bits.mask := Mux(activeIsUramScalar,
                3.U(params.lsuBeatLaneWidth.W),
                Mux(activeIsUramBroadcast,
                    1.U(params.lsuBeatLaneWidth.W), beatMask(active.cmd.mask, sendBeat)))
            io.uramReq.bits.data := beatData(vrs1Vec, sendBeat)
            when(activeIsUramScalarStore) {
                io.uramReq.bits.data := 0.U.asTypeOf(io.uramReq.bits.data)
                io.uramReq.bits.data(0) := active.cmd.scalar(31, 0)
                io.uramReq.bits.data(1) := active.cmd.scalar(63, 32)
            }
            io.uramReq.bits.uramRange := active.cmd.uramRange

            when(io.uramReq.fire) {
                when(activeUramSingleBeat || sendBeat === (params.lsuBeatCount - 1).U) {
                    state := sWaitUramResp
                }.otherwise {
                    sendBeat := sendBeat + 1.U
                }
            }
        }   

        is(sWaitUramResp) {
            io.uramResp.ready := true.B
            when(io.uramResp.fire) {
                val beat = respBeat(io.uramResp.bits.id)
                when(activeIsUramBroadcast) {
                    assert(beat === 0.U, "URAM broadcast response must use beat zero")
                    scalarData := io.uramResp.bits.data(0).pad(64)
                    state := sWriteRf
                }.elsewhen(activeIsUramScalarLoad) {
                    assert(beat === 0.U, "URAM scalar-load response must use beat zero")
                    scalarData := Cat(io.uramResp.bits.data(1), io.uramResp.bits.data(0))
                    state := sWriteRf
                }.elsewhen(activeIsUramScalarStore) {
                    assert(beat === 0.U, "URAM scalar-store response must use beat zero")
                    state := sIssueResp
                }.otherwise {
                    val beatOH = UIntToOH(beat, params.lsuBeatCount)
                    val nextRespDone = respDone.asUInt | beatOH

                    respDone(beat) := true.B

                    when(activeIsUramLoad) {
                        respData(beat) := io.uramResp.bits.data
                    }

                    when(nextRespDone.andR) {
                        when(activeIsUramLoad) {
                            state := sWriteRf
                        }.otherwise {
                            state := sIssueResp
                        }
                    }
                }
            }
    
        }   
        is(sSendSparse) {
            io.sparseReq.valid := activeIsSparse
            io.sparseReq.bits.id := beatId(active.cmd, sendBeat)

            io.sparseReq.bits.req.baseAddr := active.cmd.base(params.sparsememAddrBits - 1, 0)
            io.sparseReq.bits.req.op := sparseMemOp(active.cmd.op)
            io.sparseReq.bits.req.mask := Mux(activeIsSparseScalar,
                3.U(params.sparseLaneWidth.W),
                Mux(activeIsSparseBroadcast,
                    1.U(params.sparseLaneWidth.W), sparseBeatMask(active.cmd.mask, sendBeat)))
            io.sparseReq.bits.req.inData := sparseBeatData(vrs1Vec, sendBeat)
            when(activeIsSparseScalarStore) {
                io.sparseReq.bits.req.inData := 0.U.asTypeOf(io.sparseReq.bits.req.inData)
                io.sparseReq.bits.req.inData(0) := active.cmd.scalar(31, 0)
                io.sparseReq.bits.req.inData(1) := active.cmd.scalar(63, 32)
            }

            val offsetBeat = sparseBeatData(vrs2Vec, sendBeat)
            for (i <- 0 until params.sparseLaneWidth) {
                val linearLane = sendBeat * params.sparseLaneWidth.U + i.U
                val linearOffset = linearLane * params.sparseWordBytes.U
                io.sparseReq.bits.req.offset(i) := Mux(
                    activeIsSparseBroadcast,
                    0.U,
                    Mux(activeIsSparseScalar || activeIsSparseLinearLoad || activeIsSparseLinearStore,
                        linearOffset.pad(params.sparsememAddrBits),
                        offsetBeat(i)(params.sparsememAddrBits - 1, 0))
                )
            }

            when(io.sparseReq.fire) {
                state := sWaitSparseResp
            }
        }

        is(sWaitSparseResp) {
            io.sparseResp.ready := true.B

            when(io.sparseResp.fire) {
                assert(io.sparseResp.bits.id === beatId(active.cmd, sendBeat),
                  "SparseMem response ID does not match the outstanding beat")

                when(activeIsSparseBroadcast) {
                    scalarData := io.sparseResp.bits.outData(0).pad(64)
                    state := sWriteRf
                }.elsewhen(activeIsSparseScalarLoad) {
                    scalarData := Cat(io.sparseResp.bits.outData(1), io.sparseResp.bits.outData(0))
                    state := sWriteRf
                }.elsewhen(activeIsSparseScalarStore) {
                    state := sIssueResp
                }.otherwise {
                    val sparseBeat = sendBeat(params.sparseBeatIdWidth - 1, 0)
                    when(activeSparseWritesRf) {
                        sparseRespData(sparseBeat) := io.sparseResp.bits.outData
                    }
                    when(sendBeat === (params.sparseBeatCount - 1).U) {
                        state := Mux(activeSparseWritesRf, sWriteRf, sIssueResp)
                    }.otherwise {
                        sendBeat := sendBeat + 1.U
                        state := sSendSparse
                    }
                }
            }
        }

        is(sWriteRf) {
            when(activeWritesScalar) {
                io.scalarWriteReq.valid := true.B
                io.scalarWriteReq.bits.threadId := active.cmd.threadId
                io.scalarWriteReq.bits.addr := active.cmd.scalarWriteAddr
                io.scalarWriteReq.bits.data := Mux(activeIsScalarMove,
                    active.cmd.scalar, scalarData)
                when(io.scalarWriteReq.fire) {
                    state := sIssueResp
                }
            }.otherwise {
                for (s <- 0 until params.maxVecSubCore) {
                    io.rfWriteReq(s).valid := !rfWriteDone(s)
                    io.rfWriteReq(s).bits.addr := active.cmd.rfWriteAddr

                    for (l <- 0 until params.subRegLaneWidth) {
                        val lane = s * params.subRegLaneWidth + l
                        val maskedLoadData = Mux(active.cmd.mask(lane), loadVec(lane), vrs1Vec(lane))
                        val memoryLoadData = Mux(activeSparseWritesRf,
                            sparseWritebackVec(lane), maskedLoadData)
                        val scalar = Mux(activeIsScalarBroadcast,
                            active.cmd.scalar(31, 0), scalarData(31, 0))
                        io.rfWriteReq(s).bits.data(l) := Mux(activeIsBroadcast,
                            Mux(active.cmd.mask(lane), scalar, vrs1Vec(lane)),
                            memoryLoadData)
                    }

                    when(io.rfWriteReq(s).fire) {
                        rfWriteDone(s) := true.B
                    }
                }

                val rfFireMask = VecInit.tabulate(params.maxVecSubCore) { s =>
                    io.rfWriteReq(s).fire
                }.asUInt

                val nextRfDone = rfWriteDone.asUInt | rfFireMask

                when(nextRfDone.andR) {
                    state := sIssueResp
                }
            }
        }   

        is(sIssueResp) {
            // 下一步写
            io.issueResp.valid := true.B
            io.issueResp.bits.threadId := active.cmd.threadId
            io.issueResp.bits.variableId := active.cmd.variableId
            io.issueResp.bits.isStore := activeIsStore

            state := sIdle

        }
      }
}
