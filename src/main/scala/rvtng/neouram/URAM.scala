package rvtng.neouram

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.util._

case class URAMParms(
    val uramWord: Int = 32,             // Bytes
    val uramBank: Int = 32,
    val uramBankSize: Int = 1536 * 32,  // Bytes
    val implTarget: String = "ASIC"     // ASIC / FPGA / EMU / FASTSIM
) {
    val uramSize = uramBank * uramBankSize
    val addrWidth = log2Ceil(uramSize) // 字节寻址
    val log2Bank = log2Ceil(uramBank)
    val log2Word = log2Ceil(uramWord)
}

case class URAMChannelParms(
    val portCount: Int = 1,  // 这个 Channel 有几个 Ports
    val portBytes: Int = 32, // 每个 Ports 的访问粒度，所有请求要对齐到该粒度
    val uramParams: URAMParms = URAMParms(),
    val readable: Boolean = true,
    val writeable: Boolean = true,
    val idWidth: Int = 4,
    val fifoSize: Int = 8, // 返回 Queue 的尺寸，对于基本不暂停的模块可以改小，频繁暂停的模块可以改大
    val earlyDeallocate: Boolean = false // 在响应到达 SyncBar 模块的同时就释放对应 Queue 中的表项以提高 FIFO 利用率，适用非阻塞模块。
) {
    // 接口对齐到 Port 尺寸
    require(portBytes % uramParams.uramWord == 0)
    // 接口非空
    require(readable || writeable)
    // 每个 Port 对应连续的几个 Bank
    val portBank = portBytes / uramParams.uramWord
    val log2PortBytes = log2Ceil(portBytes)
    val log2PortBank = log2Ceil(portBank)
}

class URAMPortReq(val params: URAMChannelParms) extends Bundle {
    val address = UInt(params.uramParams.addrWidth.W)
    val byteEnable = UInt(params.portBytes.W)
    val writeEnable = if (params.writeable && params.readable) Some(Bool()) else None
    val data = if (params.writeable) Some(UInt((params.portBytes * 8).W)) else None
}

// URAM Read or Write Response
class URAMReq(val params: URAMChannelParms) extends Bundle {
    val id = UInt(params.idWidth.W)
    val port = Vec(params.portCount, Valid(new URAMPortReq(params)))
}

class URAMResp(val params: URAMChannelParms) extends Bundle {
    val id   = UInt(params.idWidth.W)
    val data = if (params.readable) Some(Vec(params.portCount, UInt((params.portBytes * 8).W))) else None
}

// URAM 接口
class URAMIf(val params: URAMChannelParms) extends Bundle {
    val a = Decoupled(new URAMReq(params))
    val d = Flipped(Decoupled(new URAMResp(params)))
}

// URAM 内部请求及响应
class URAMInternReq(params: URAMParms, srcIdWidth: Int) extends Bundle {
    val address = UInt(params.addrWidth.W)
    val writeEnable = Bool()
    val byteEnable = UInt(params.uramWord.W)
    val data = UInt((params.uramWord * 8).W)
    val src = UInt(srcIdWidth.W)
}
class URAMInternResp(params: URAMParms, srcIdWidth: Int) extends Bundle {
    val data = UInt((params.uramWord * 8).W)
    val src = UInt(srcIdWidth.W)
}
