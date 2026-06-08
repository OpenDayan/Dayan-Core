package rvtng.flexvec

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._
import rvtng.vec

class VecInstFetchReq(params: VecParams) extends Bundle {
    val ptr = UInt(params.log2MaxInstCount.W)
    val src = Vec(params.totalThreadCount, Bool())
}

class VecInstFetchResp(params: VecParams) extends Bundle {
    val inst = UInt(32.W)
}

class VecInstQueueBank(params: vec.VecParams) extends Module {
    val io = IO(new Bundle {})
}

class VecInstQueue(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val req = Vec(params.totalThreadCount, Flipped(Decoupled(new VecInstFetchReq(params))))
        val resp = Output(Vec(params.totalThreadCount, ValidIO(new VecInstFetchResp(params))))
    })



}
