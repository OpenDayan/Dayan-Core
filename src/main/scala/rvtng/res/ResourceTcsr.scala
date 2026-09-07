package rvtng.res

import chisel3._

/** Resource TCSR 地址及 Produce 分类，供指令记分牌记录完成事件的目标。 */
object ResourceTcsr {
  val context = 0x011
  val produce = 0x020
  val waitFree = 0x030
  val waitReady = 0x031
  val waitQos = 0x032
  val waitToken = 0x033
  val consumeReady = 0x034
  val localClear = 0x035 // 体系结构名称为 LOCAL_RESOURCE_INIT，RTL 清理控制统一称为 clear。
  val tokenExt = 0x036
  val waitPhase = 0x037
  val defaultContext = (32 << 5) | (32 << 16)

  private def isBaseTcsr(inst: UInt): Bool = inst(31, 23) === 0.U && inst(6, 0) === "h0b".U

  // 使用完整地址分类，避免 0x020/0x030 等地址别名到旧 Produce/Bar 寄存器。
  def isProduce(inst: UInt): Bool =
    isBaseTcsr(inst) && inst(22, 17) === (produce >> 4).U

  def handles(inst: UInt): Bool = isBaseTcsr(inst) && (
    inst(22, 13) === context.U || isProduce(inst) ||
      inst(22, 13) >= waitFree.U && inst(22, 13) <= waitPhase.U)

  // Resource Produce 读由 LocalScheduler 直接返回零，只有写操作进入单元完成记分牌。
  def isUnitScoreboard(inst: UInt, unit: Int): Bool = isBaseTcsr(inst) && (
    inst(22, 13) === unit.U || inst(22, 13) === (produce + unit).U && !inst(12))
}
