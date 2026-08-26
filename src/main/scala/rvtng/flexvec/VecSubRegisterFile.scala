package rvtng.flexvec

import chisel3._
import chisel3.util._
import xs.utils.sram._
import xs.utils.mbist.MbistPipeline

//读请求  一共有三个有效 分别是总体请求有效 与 vrs的独立有效位 
class SubRegfileReadReq(params: VecParams) extends Bundle {
    private val addrWidth = params.log2MaxThreadCount + params.log2VecRegCount

    val vrs1Addr  = UInt(addrWidth.W)
    val vrs1Valid = Bool()

    val vrs2Addr  = UInt(addrWidth.W)
    val vrs2Valid = Bool()
  }
//读响应 返回两个数据
class SubRegfileReadResp(params: VecParams) extends Bundle {
    val vrs1Data = Vec(params.subRegLaneWidth, UInt(32.W))
    val vrs2Data = Vec(params.subRegLaneWidth, UInt(32.W))
  }
class SubRegfileWriteReq(params: VecParams) extends Bundle {
    private val addrWidth = params.log2MaxThreadCount + params.log2VecRegCount
    val addr = UInt(addrWidth.W)
    val data = Vec(params.subRegLaneWidth, UInt(32.W))
  }

class SubRegisterFile(params:VecParams) extends Module{
    private val nbWritePortCount = params.aluGroupCount + 1
    //两个读口
    val readReq = IO(Flipped(Valid(new SubRegfileReadReq(params))))
    // val writeReq = IO(Flipped(Valid(new SubRegfileWriteReq(params))))
    //可配 数量无冲突 写口
    val nbWriteReq = IO(Input(Vec(nbWritePortCount,Valid(new SubRegfileWriteReq(params)))))
    // 一个 背压写口
    val blockWriteReq = IO(Flipped(Decoupled(new SubRegfileWriteReq(params))))
    //读数据
    val readResp = IO(Valid(new SubRegfileReadResp(params)))
    require(params.aluGroupCount > 0)
    require(params.subRegBankCount == 4)
    //构造 sram
    private val bankCount =  params.subRegBankCount
    private val entriesPerBank = params.maxThreadCount * params.vecRegCount / bankCount
    private val addrWidth = params.log2MaxThreadCount + params.log2VecRegCount


    val banks = Seq.tabulate(bankCount) { b =>
        Module(new SRAMTemplate(
            gen = Vec(params.subRegLaneWidth, UInt(32.W)),
            set = entriesPerBank,
            way = 1,
            singlePort = true,
            holdRead = false,
            hasMbist = true,
            useBitmask = false
            ))
    }
    // MbistPipeline.PlaceMbistPipeline(1, "VecRegFile", true)
    private val bankBits = log2Ceil(bankCount)
    // val writeBank = writeReq.bits.addr(bankBits - 1, 0)
    // val writeEntry = writeReq.bits.addr(addrWidth - 1, bankBits)
    //s1 s2 为流水级 
    //s1：请求进入后的第一级，负责读 vrs1
    //s2：同一请求延迟一拍后的第二级，负责读 vrs2
    
    val s1Req = Reg(new SubRegfileReadReq(params))
    val s1Valid = RegNext(readReq.valid, false.B)
    when(readReq.valid) {
        s1Req := readReq.bits
    }

    val s2Req = Reg(new SubRegfileReadReq(params))
    val s2Valid = RegNext(s1Valid, false.B)
    when(s1Valid) {
        s2Req := s1Req
    }
    // 构造读口 写口有效位 以及 地址位
    val s1Vrs1Valid = s1Valid && s1Req.vrs1Valid
    val s1Vrs1Bank = s1Req.vrs1Addr(bankBits - 1, 0)
    val s1Vrs1Entry = s1Req.vrs1Addr(addrWidth - 1, bankBits)
    
    // A same-address second source reuses the first read result instead of
    // consuming the same single-port bank again in s2.
    val s2SameSource =
        s2Req.vrs1Valid && s2Req.vrs2Valid && s2Req.vrs1Addr === s2Req.vrs2Addr
    val s2Vrs2Valid = s2Valid && s2Req.vrs2Valid && !s2SameSource
    val s2Vrs2Bank = s2Req.vrs2Addr(bankBits - 1, 0)
    val s2Vrs2Entry = s2Req.vrs2Addr(addrWidth - 1, bankBits)

    val nbWriteBank = VecInit.tabulate(nbWritePortCount) { i =>
        nbWriteReq(i).bits.addr(bankBits - 1, 0)
    }
    val nbWriteEntry = VecInit.tabulate(nbWritePortCount) { i =>
        nbWriteReq(i).bits.addr(addrWidth - 1, bankBits)
    }
    val blockWriteBank = blockWriteReq.bits.addr(bankBits - 1, 0)

    val blockWriteEntry = blockWriteReq.bits.addr(addrWidth - 1, bankBits)
    val bankOccupied = Wire(Vec(bankCount, Bool()))
    //无阻塞读写不能出现读写冲突
     for (b <- 0 until bankCount) {
        val fixedAccesses = Seq(
            s1Vrs1Valid && s1Vrs1Bank === b.U,
            s2Vrs2Valid && s2Vrs2Bank === b.U
        ) ++ Seq.tabulate(nbWritePortCount) { i =>
            nbWriteReq(i).valid && nbWriteBank(i) === b.U
        }
        bankOccupied(b) := VecInit(fixedAccesses).asUInt.orR
        val nbConflictMask = VecInit(Seq.tabulate(nbWritePortCount) { i =>
            nbWriteReq(i).valid && nbWriteBank(i) === b.U
        }).asUInt
        assert(
            PopCount(VecInit(fixedAccesses)) <= 1.U,
            cf"SubRegisterFile non-blocking bank conflict bank=$b " +
                cf"s1=$s1Vrs1Valid s2=$s2Vrs2Valid nb=$nbConflictMask"
        )
    }
    
    val blockBankOccupied =
        MuxLookup(blockWriteBank, true.B)(
        Seq.tabulate(bankCount)(b => b.U -> bankOccupied(b))
    )
    // blockWriteReq.ready := !blockBankOccupied



    for (b <- 0 until bankCount) {
        val readVrs1 = s1Vrs1Valid && s1Vrs1Bank === b.U
        val readVrs2 = s2Vrs2Valid && s2Vrs2Bank === b.U
        val doRead = readVrs1 || readVrs2
        val nbWriteOH = VecInit.tabulate(nbWritePortCount) { i =>
            nbWriteReq(i).valid && nbWriteBank(i) === b.U
        }
        val doNbWrite = nbWriteOH.asUInt.orR
        val doBlockWrite = blockWriteReq.valid &&blockWriteBank === b.U && !bankOccupied(b)
        //读请求
        banks(b).io.r.req.valid := doRead
        banks(b).io.r.req.bits.setIdx := Mux(readVrs1, s1Vrs1Entry, s2Vrs2Entry)
        // 写请求
        banks(b).io.w.req.valid := doNbWrite || doBlockWrite
        banks(b).io.w.req.bits.setIdx := Mux(
            doNbWrite,
            Mux1H(nbWriteOH, nbWriteEntry),
            blockWriteEntry
        )
        banks(b).io.w.req.bits.data := VecInit(Seq(
            Mux(
                doNbWrite,
                Mux1H(nbWriteOH, nbWriteReq.map(_.bits.data)),
                blockWriteReq.bits.data
            )
        ))

        when(doRead) {
            assert(banks(b).io.r.req.ready)
            }

        when(doNbWrite) {
            assert(banks(b).io.w.req.ready)
        }
    }
    val blockBankSramReady = MuxLookup(blockWriteBank, false.B)(
        Seq.tabulate(bankCount) { b =>
            b.U -> banks(b).io.w.req.ready
        }
    )
    blockWriteReq.ready := !blockBankOccupied && blockBankSramReady



    // Expected代表上一排 s1/s2 有读请求
    val vrs1Expected = RegNext(s1Vrs1Valid, false.B)
    val vrs1RespBank = RegEnable(s1Vrs1Bank, s1Vrs1Valid)

    val vrs2Expected = RegNext(s2Vrs2Valid, false.B)
    val vrs2RespBank = RegEnable(s2Vrs2Bank, s2Vrs2Valid)
    // 取出 vrs1 和vrs2 返回的数据
    val bankRespValid = VecInit(banks.map(_.io.r.resp.valid))
    val bankRespData = VecInit(banks.map(_.io.r.resp.data(0)))

    val vrs1BankRespValid = bankRespValid(vrs1RespBank)
    val vrs1BankRespData = bankRespData(vrs1RespBank)

    val vrs2BankRespValid = bankRespValid(vrs2RespBank)
    val vrs2BankRespData = bankRespData(vrs2RespBank)
    when(vrs1Expected) {
        assert(vrs1BankRespValid)
    }

    when(vrs2Expected) {
        assert(vrs2BankRespValid)
    }
    val vrs1DataReg = Reg(Vec(params.subRegLaneWidth, UInt(32.W)))
    when(vrs1Expected && vrs1BankRespValid) {
        vrs1DataReg := vrs1BankRespData
    }
    val s3Valid = RegNext(s2Valid, false.B)
    val s3Vrs1Valid = RegNext(s2Valid && s2Req.vrs1Valid, false.B)
    val s3Vrs2Valid = RegNext(s2Valid && s2Req.vrs2Valid, false.B)
    val s3Vrs2FromVrs1 = RegNext(s2Valid && s2SameSource, false.B)
    val readRespReg = Reg(new SubRegfileReadResp(params))
    val readRespValidReg = RegNext(s3Valid, false.B)
    when(s3Valid) {
        readRespReg.vrs1Data := Mux(
            s3Vrs1Valid,
            vrs1DataReg,
            0.U.asTypeOf(readRespReg.vrs1Data)
        )

        readRespReg.vrs2Data := Mux(s3Vrs2FromVrs1,
            vrs1DataReg,
            Mux(
                s3Vrs2Valid,
                vrs2BankRespData,
                0.U.asTypeOf(readRespReg.vrs2Data)
            ))
    }
    readResp.valid := readRespValidReg
    readResp.bits := readRespReg
}
