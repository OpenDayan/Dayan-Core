package rvtng.flexvec

import chisel3._
import chisel3.util._
import xs.utils.sram._

class VecInstFetchReq(params: VecParams) extends Bundle {
    val ptr = UInt(params.log2MaxInstCount.W)
    val src = Vec(params.totalThreadCount, Bool())
}

class VecInst extends Bundle {
    val inst = UInt(32.W)
    val data = UInt(64.W)
}

class VecInstFetchResp(params: VecParams) extends Bundle {
    val dst = Vec(params.totalThreadCount, Bool())
    val inst = new VecInst
}

class VecInstQueueBank(params: VecParams, entries: Int) extends Module {
    val io = IO(new Bundle {
        val instReq = Flipped(Decoupled(new Bundle {
            val row = UInt(log2Ceil(entries).W)
            val inst = new VecInst
        }))
        val req = Vec(params.totalThreadCount, Flipped(Decoupled(new VecInstFetchReq(params))))
        val resp = Output(new VecInstFetchResp(params))
    })

    private val instMem = Module(new SRAMTemplate(
        gen = new VecInst,
        set = entries,
        way = 1,
        singlePort = false,
        holdRead = false,
        hasMbist = true,
        useBitmask = false
    ))

    instMem.io.w.req.valid := io.instReq.valid
    instMem.io.w.req.bits(io.instReq.bits.inst, io.instReq.bits.row, 1.U)
    io.instReq.ready := instMem.io.w.req.ready

    private val arb = Module(new VecInstMergeArbiter(params, params.totalThreadCount))
    for (i <- 0 until params.totalThreadCount) {
        arb.io.in(i) <> io.req(i)
    }

    private val readReq = arb.io.out
    instMem.io.r.req.valid := readReq.valid
    instMem.io.r.req.bits(readReq.bits.ptr(log2Ceil(entries) - 1, 0))

    private val readSrc = Reg(Vec(params.totalThreadCount, Bool()))
    when(instMem.io.r.req.fire) {
        readSrc := readReq.bits.src
    }

    io.resp.inst := instMem.io.r.resp.data(0)
    io.resp.dst := VecInit((0 until params.totalThreadCount).map(i => instMem.io.r.resp.valid && readSrc(i)))
}

class VecInstQueue(params: VecParams) extends Module {
    require(params.instQueueBank > 0, "VecInstQueue needs at least one bank")
    require(isPow2(params.instQueueBank), "VecInstQueue bank count must be a power of two")
    require(params.maxInstCount % params.instQueueBank == 0, "VecInstQueue entries must divide evenly across banks")

    val io = IO(new Bundle {
        val instReq = Flipped(Decoupled(new VecInst))
        val req = Vec(params.totalThreadCount, Flipped(Decoupled(new VecInstFetchReq(params))))
        val resp = Output(Vec(params.instQueueBank, new VecInstFetchResp(params)))
    })

    private val bankCount = params.instQueueBank
    private val bankBits = log2Ceil(bankCount)
    private val entriesPerBank = params.maxInstCount / bankCount
    private val rowBits = log2Ceil(entriesPerBank)
    private val banks = Seq.fill(bankCount)(Module(new VecInstQueueBank(params, entriesPerBank)))

    private def bankOf(ptr: UInt): UInt =
        if (bankBits == 0) 0.U else ptr(bankBits - 1, 0)

    private def rowOf(ptr: UInt): UInt =
        if (bankBits == 0) ptr(rowBits - 1, 0) else ptr(params.log2MaxInstCount - 1, bankBits)

    private val writePtr = RegInit(0.U(params.log2MaxInstCount.W))
    private val writeCount = RegInit(0.U((params.log2MaxInstCount + 1).W))
    private val isFull = writeCount === params.maxInstCount.U
    private val writeBank = bankOf(writePtr)
    private val writeRow = rowOf(writePtr)

    for (b <- 0 until bankCount) {
        banks(b).io.instReq.valid := io.instReq.valid && !isFull && writeBank === b.U
        banks(b).io.instReq.bits.row := writeRow
        banks(b).io.instReq.bits.inst := io.instReq.bits
    }
    io.instReq.ready := VecInit((0 until bankCount).map(b => banks(b).io.instReq.ready))(writeBank) && !isFull

    when(io.instReq.fire) {
        writePtr := writePtr + 1.U
        writeCount := writeCount + 1.U
    }

    for (i <- 0 until params.totalThreadCount) {
        val reqBank = bankOf(io.req(i).bits.ptr)
        val reqRow = rowOf(io.req(i).bits.ptr)

        for (b <- 0 until bankCount) {
            banks(b).io.req(i).valid := io.req(i).valid && reqBank === b.U
            banks(b).io.req(i).bits.ptr := reqRow
            banks(b).io.req(i).bits.src := io.req(i).bits.src
        }
        io.req(i).ready := VecInit((0 until bankCount).map(b => banks(b).io.req(i).ready))(reqBank)
    }

    private val respReg = Reg(Vec(bankCount, new VecInstFetchResp(params)))
    respReg := VecInit(banks.map(_.io.resp))
    io.resp := respReg
}
