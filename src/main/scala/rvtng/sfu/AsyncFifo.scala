package rvtng.sfu

import chisel3._
import chisel3.util._

/** 异步FIFO：支持跨时钟域数据传输
 *  
 *  使用灰码指针同步技术，支持不同时钟域的读写操作
 *  使用寄存器数组而非SyncReadMem以确保跨时钟域安全
 *  
 *  @param gen 数据类型
 *  @param depth FIFO深度（必须是2的幂）
 */
class AsyncFifo[T <: Data](gen: T, depth: Int) extends Module {
  require(isPow2(depth), "AsyncFifo depth must be power of 2")
  
  val io = IO(new Bundle {
    // 写端口（写时钟域）
    val enq_clock = Input(Clock())
    val enq_reset = Input(Bool())
    val enq = Flipped(DecoupledIO(gen))
    
    // 读端口（读时钟域）
    val deq_clock = Input(Clock())
    val deq_reset = Input(Bool())
    val deq = DecoupledIO(gen)
  })
  
  val addrWidth = log2Ceil(depth)
  val ptrWidth = addrWidth + 1 // 额外一位用于区分满/空
  
  // 存储器：使用Reg数组（跨时钟域安全）
  val mem = Reg(Vec(depth, gen))
  
  // ========== 写时钟域 ==========
  val wptr = withClockAndReset(io.enq_clock, io.enq_reset) {
    RegInit(0.U(ptrWidth.W))
  }
  val wptr_gray = withClockAndReset(io.enq_clock, io.enq_reset) {
    RegInit(0.U(ptrWidth.W))
  }
  
  // 读指针同步到写时钟域（两级同步器）
  val rptr_gray_sync1 = withClockAndReset(io.enq_clock, io.enq_reset) {
    RegInit(0.U(ptrWidth.W))
  }
  val rptr_gray_sync2 = withClockAndReset(io.enq_clock, io.enq_reset) {
    RegInit(0.U(ptrWidth.W))
  }
  
  // ========== 读时钟域 ==========
  val rptr = withClockAndReset(io.deq_clock, io.deq_reset) {
    RegInit(0.U(ptrWidth.W))
  }
  val rptr_gray = withClockAndReset(io.deq_clock, io.deq_reset) {
    RegInit(0.U(ptrWidth.W))
  }
  
  // 写指针同步到读时钟域（两级同步器）
  val wptr_gray_sync1 = withClockAndReset(io.deq_clock, io.deq_reset) {
    RegInit(0.U(ptrWidth.W))
  }
  val wptr_gray_sync2 = withClockAndReset(io.deq_clock, io.deq_reset) {
    RegInit(0.U(ptrWidth.W))
  }
  
  // 二进制转灰码
  def bin2gray(bin: UInt): UInt = bin ^ (bin >> 1)
  
  // 灰码转二进制
  def gray2bin(gray: UInt): UInt = {
    val w = gray.getWidth
    val bin = Wire(Vec(w, Bool()))
    bin(w-1) := gray(w-1)
    for (i <- (w-2) to 0 by -1) {
      bin(i) := bin(i+1) ^ gray(i)
    }
    bin.asUInt
  }
  
  // ========== 写时钟域逻辑 ==========
  withClockAndReset(io.enq_clock, io.enq_reset) {
    // 同步读指针
    rptr_gray_sync1 := rptr_gray
    rptr_gray_sync2 := rptr_gray_sync1
    
    val rptr_sync = gray2bin(rptr_gray_sync2)
    
    // 传统的AsyncFIFO满判断：比较wptr和rptr_sync
    // 满条件：MSB不同，其余位相同
    val traditional_full = (wptr(ptrWidth-1) =/= rptr_sync(ptrWidth-1)) && 
                          (wptr(ptrWidth-2, 0) === rptr_sync(ptrWidth-2, 0))
    
    // 计算已使用空间用于almost-full判断
    val used_entries = Mux(wptr >= rptr_sync,
                           wptr - rptr_sync,
                           (depth.U << 1) - rptr_sync + wptr)
    
    // 由于CDC延迟（Gray码需要2个时钟周期同步）加上反馈延迟，需要非常保守的阈值
    // 实际延迟: Gray码同步(2) + ready反馈(1-2) + 测试响应(1) + 在途数据(2-3) = 6-8个周期
    // 使用depth-8确保在最坏情况下也不会溢出
    val almost_full = used_entries >= (depth - 8).U
    
    io.enq.ready := !almost_full && !traditional_full
    
    when(io.enq.fire) {
      mem(wptr(addrWidth-1, 0)) := io.enq.bits
      wptr := wptr + 1.U
      wptr_gray := bin2gray(wptr + 1.U)
    }
  }
  
  // ========== 读时钟域逻辑 ==========
  withClockAndReset(io.deq_clock, io.deq_reset) {
    // 同步写指针
    wptr_gray_sync1 := wptr_gray
    wptr_gray_sync2 := wptr_gray_sync1
    
    val wptr_sync = gray2bin(wptr_gray_sync2)
    val empty = rptr === wptr_sync
    
    io.deq.valid := !empty
    io.deq.bits := mem(rptr(addrWidth-1, 0))  // 组合逻辑读取
    
    when(io.deq.fire) {
      rptr := rptr + 1.U
      rptr_gray := bin2gray(rptr + 1.U)
    }
  }
}

/** 异步FIFO包装器：兼容DecoupledIO接口 */
class AsyncQueue[T <: Data](gen: T, depth: Int) extends Module {
  val io = IO(new Bundle {
    // 写端口
    val enq_clock = Input(Clock())
    val enq_reset = Input(Bool())
    val enq = Flipped(DecoupledIO(gen))
    
    // 读端口
    val deq_clock = Input(Clock())
    val deq_reset = Input(Bool())
    val deq = DecoupledIO(gen)
  })
  
  val fifo = Module(new AsyncFifo(gen, depth))
  
  fifo.io.enq_clock := io.enq_clock
  fifo.io.enq_reset := io.enq_reset
  fifo.io.enq <> io.enq
  
  fifo.io.deq_clock := io.deq_clock
  fifo.io.deq_reset := io.deq_reset
  fifo.io.deq <> io.deq
}
