package rvtng.neodma

import chisel3._
import chisel3.util._

class NeoDMAWriteController(params: NeoDMAParams) extends Module {
  val writeIn = IO(Flipped(Decoupled(new NeoDMAWriteData(params))))
  val writeOut = IO(Decoupled(new NeoDMAWriteRequest(params)))
  val completion = IO(Flipped(Decoupled(UInt(params.log2MaxOutStanding.W))))
  val taskDone = IO(Valid(UInt(1.W)))

  private val allocateHead = RegInit(0.U(params.log2MaxOutStanding.W))
  private val releaseHead = RegInit(0.U(params.log2MaxOutStanding.W))
  private val freeIds = RegInit(params.maxOutStanding.U(params.rowCountBits.W))
  private val tailLeft = RegInit(0.U(params.burstCountBits.W))
  private val activeId = Reg(UInt(params.log2MaxOutStanding.W))
  private val completed = Reg(Vec(params.maxOutStanding, Bool()))
  private val marksTaskEnd = Reg(Vec(params.maxOutStanding, Bool()))

  // 同一突发请求的所有数据拍共用一个写标识符。
  private val isHead = tailLeft === 0.U
  private val selectedId = Mux(isHead, allocateHead, activeId)
  private val hasId = !isHead || freeIds =/= 0.U

  writeOut.valid := writeIn.valid && hasId
  writeIn.ready := writeOut.ready && hasId
  writeOut.bits.addr := writeIn.bits.addr
  writeOut.bits.data := writeIn.bits.data
  writeOut.bits.mask := writeIn.bits.mask
  writeOut.bits.burstBeats := Mux(isHead, writeIn.bits.burstBeats, 1.U)
  writeOut.bits.id := selectedId
  writeOut.bits.isDram := writeIn.bits.isDram
  writeOut.bits.swizzle := writeIn.bits.swizzle
  writeOut.bits.uramRange := writeIn.bits.uramRange

  when(writeOut.fire) {
    when(isHead) {
      activeId := allocateHead
      allocateHead := allocateHead + 1.U
      tailLeft := writeIn.bits.burstBeats - 1.U
      completed(allocateHead) := false.B
      marksTaskEnd(allocateHead) := writeIn.bits.last
      assert(writeIn.bits.burstBeats =/= 0.U)
    }.otherwise {
      tailLeft := tailLeft - 1.U
      when(writeIn.bits.last) {
        marksTaskEnd(activeId) := true.B
      }
    }
  }

  completion.ready := true.B
  when(completion.fire) {
    completed(completion.bits) := true.B
  }

  private val completionAtHead = completion.fire && completion.bits === releaseHead
  private val hasOutstanding = freeIds =/= params.maxOutStanding.U
  private val releaseValid = hasOutstanding && (completed(releaseHead) || completionAtHead)
  // 总线响应允许乱序到达，但任务完成事件严格按请求顺序退休。
  taskDone.valid := releaseValid && marksTaskEnd(releaseHead)
  taskDone.bits := 0.U

  when(releaseValid) {
    completed(releaseHead) := false.B
    marksTaskEnd(releaseHead) := false.B
    releaseHead := releaseHead + 1.U
  }

  freeIds := freeIds + releaseValid - (writeOut.fire && isHead)
}
